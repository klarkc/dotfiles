#!/usr/bin/env python3
"""Read-only Git evidence for the rolling activity report.

Outputs JSON with: the window, first-parent merges on the main ref inside the
window (attributed to the author or to a colleague by the merged commits), the
author's published commits per day and per ISO week, and the Git identity used.
Standard library only; never writes to the repository.
"""
import argparse
import datetime as dt
import json
import os
import re
import subprocess
import sys

PR_RE = re.compile(r"pull request #(\d+)", re.IGNORECASE)
BRANCH_RE = re.compile(r"^(?:Merged in|Mesclado em)\s+(\S+)", re.IGNORECASE)


def git(repo, *args):
    proc = subprocess.run(
        ["git", "-C", repo, *args],
        check=True,
        capture_output=True,
        text=True,
    )
    return proc.stdout


def parse_args(argv):
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument("--repo", default=os.environ.get("WORK_REPORT_REPO_DIR"))
    p.add_argument("--author", default=os.environ.get("WORK_REPORT_AUTHOR"))
    p.add_argument("--days", type=int, default=30)
    p.add_argument("--end", help="inclusive end date YYYY-MM-DD (default today)")
    p.add_argument("--main-ref", default="origin/main")
    p.add_argument(
        "--scope",
        choices=["remotes", "all"],
        default="remotes",
        help="which refs count as published commits",
    )
    p.add_argument("--fetch", action="store_true", help="git fetch origin first")
    return p.parse_args(argv)


def window(args):
    end = dt.date.fromisoformat(args.end) if args.end else dt.date.today()
    start = end - dt.timedelta(days=args.days)
    return start, end


def author_name(repo, override):
    if override:
        return override
    name = git(repo, "config", "user.name").strip()
    if not name:
        sys.exit("collect_git: author unknown; set WORK_REPORT_AUTHOR or git user.name")
    return name


def merges(repo, main_ref, start, end, author):
    since = start.isoformat()
    until = (end + dt.timedelta(days=1)).isoformat()
    out = git(
        repo,
        "log",
        "--first-parent",
        main_ref,
        "--merges",
        f"--since={since}",
        f"--until={until}",
        "--format=%H%x1f%ad%x1f%cn%x1f%s",
        "--date=short",
    )
    rows = []
    for line in out.splitlines():
        sha, date, merger, subject = line.split("\x1f")
        pr = PR_RE.search(subject)
        branch = BRANCH_RE.search(subject)
        authors = {}
        names = git(repo, "log", "--format=%an", f"{sha}^1..{sha}^2").split("\n")
        for name in names:
            if name:
                authors[name] = authors.get(name, 0) + 1
        total = sum(authors.values())
        own = authors.get(author, 0)
        top = max(authors, key=authors.get) if authors else None
        role = "autoria" if total and top == author else "colega"
        rows.append(
            {
                "merge_sha": sha,
                "date": date,
                "merged_by": merger,
                "pr": int(pr.group(1)) if pr else None,
                "branch": branch.group(1) if branch else None,
                "subject": subject,
                "commits": total,
                "author_commits": own,
                "authors": authors,
                "role": role,
            }
        )
    return rows


def unique_patches(repo, ref_scope, author, since, until):
    """Count distinct patches, so a commit rebased or cherry-picked onto several
    branches is counted once. Uses git patch-id over one streamed log."""
    log = subprocess.Popen(
        [
            "git", "-C", repo, "log", ref_scope, "--no-merges",
            f"--author={re.escape(author)}", f"--since={since}", f"--until={until}",
            "-p", "--format=%H",
        ],
        stdout=subprocess.PIPE,
    )
    ids = subprocess.run(
        ["git", "-C", repo, "patch-id", "--stable"],
        stdin=log.stdout, check=True, capture_output=True, text=True,
    ).stdout
    log.stdout.close()
    log.wait()
    return len({line.split()[0] for line in ids.splitlines() if line.strip()})


def author_commits(repo, scope, main_ref, start, end, author):
    """Commits by the author, bucketed by committer date (the date used by
    --since/--until, so rebased commits do not leak days outside the window)."""
    since = start.isoformat()
    until = (end + dt.timedelta(days=1)).isoformat()
    ref_scope = "--remotes" if scope == "remotes" else "--all"
    out = git(
        repo,
        "log",
        ref_scope,
        f"--author={re.escape(author)}",
        f"--since={since}",
        f"--until={until}",
        "--format=%H%x1f%cd%x1f%P",
        "--date=short",
    )
    by_day, by_week = {}, {}
    total = merge_count = 0
    for line in out.splitlines():
        _sha, date, parents = line.split("\x1f")
        total += 1
        if len(parents.split()) > 1:
            merge_count += 1
        by_day[date] = by_day.get(date, 0) + 1
        iso = dt.date.fromisoformat(date).isocalendar()
        week = f"{iso[0]}-W{iso[1]:02d}"
        by_week[week] = by_week.get(week, 0) + 1
    on_main = len(
        git(
            repo, "rev-list", main_ref, f"--author={re.escape(author)}",
            f"--since={since}", f"--until={until}",
        ).split()
    )
    return {
        "total": total,
        "unique_patches": unique_patches(repo, ref_scope, author, since, until),
        "merge_commits": merge_count,
        "on_main_ref": on_main,
        "days_active": len(by_day),
        "by_day": dict(sorted(by_day.items())),
        "by_week": dict(sorted(by_week.items())),
    }


def main(argv=None):
    args = parse_args(argv)
    if not args.repo:
        sys.exit("collect_git: set WORK_REPORT_REPO_DIR or pass --repo")
    if not os.path.isdir(os.path.join(args.repo, ".git")) and not os.path.isfile(
        os.path.join(args.repo, ".git")
    ):
        sys.exit(f"collect_git: not a git checkout: {args.repo}")
    if args.fetch:
        subprocess.run(["git", "-C", args.repo, "fetch", "--quiet", "origin"], check=True)
    start, end = window(args)
    author = author_name(args.repo, args.author)
    rows = merges(args.repo, args.main_ref, start, end, author)
    result = {
        "window": {"start": start.isoformat(), "end": end.isoformat(), "days": args.days},
        "author": author,
        "main_ref": args.main_ref,
        "merges": rows,
        "merge_summary": {
            "total": len(rows),
            "autoria": sum(1 for r in rows if r["role"] == "autoria"),
            "colega": sum(1 for r in rows if r["role"] == "colega"),
        },
        "author_commits": author_commits(
            args.repo, args.scope, args.main_ref, start, end, author
        ),
    }
    json.dump(result, sys.stdout, ensure_ascii=False, indent=2)
    sys.stdout.write("\n")


if __name__ == "__main__":
    main()
