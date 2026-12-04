#!/usr/bin/env python3
"""Read-only Git repository discovery and cleanup inventory."""
import argparse
import json
import os
from pathlib import Path
import socket
import subprocess
import sys

# Never recursively inventory generated trees. A skipped nested repository
# found by Git is reported separately instead of being silently cleaned.
PRUNE = {
    ".git", "node_modules", ".android-home", ".android", ".devenv",
    ".venv", ".cache", "pgdata", "thinclient_drives",
}


def git(path, *args, timeout=60):
    env = dict(os.environ)
    for key in list(env):
        if key.startswith("GIT_"):
            env.pop(key)
    env.update(LC_ALL="C", GIT_OPTIONAL_LOCKS="0", GIT_TERMINAL_PROMPT="0")
    try:
        result = subprocess.run(
            ["git", "-c", "core.fsmonitor=false", "-c", "core.quotePath=true",
             "-C", str(path), *args],
            capture_output=True, env=env, timeout=timeout, check=False,
        )
        return {
            "rc": result.returncode,
            "stdout": os.fsdecode(result.stdout),
            "stderr": os.fsdecode(result.stderr),
        }
    except (OSError, subprocess.TimeoutExpired) as exc:
        return {"rc": None, "stdout": "", "stderr": type(exc).__name__}


def within(path, roots, home):
    return (
        path != home
        and path.resolve() == path
        and any(path == root or root in path.parents for root in roots)
    )


def exact_repo(path):
    result = git(path, "rev-parse", "--show-toplevel")
    return result["rc"] == 0 and result["stdout"].rstrip("\n") == str(path)


def discover(roots, home):
    repos = set()
    excluded = []
    errors = []

    def onerror(exc):
        errors.append({"path": exc.filename, "error": type(exc).__name__})

    for root in roots:
        device = root.stat().st_dev
        for dirname, dirs, files in os.walk(root, followlinks=False, onerror=onerror):
            path = Path(dirname)
            if ".git" in dirs or ".git" in files:
                if within(path, roots, home) and exact_repo(path):
                    repos.add(path)
            for name in list(dirs):
                child = path / name
                try:
                    skip = (
                        name in PRUNE
                        or child.is_symlink()
                        or child.stat().st_dev != device
                        or child.is_mount()
                    )
                except OSError as exc:
                    onerror(exc)
                    skip = True
                if skip:
                    dirs.remove(name)
                    if name != ".git":
                        excluded.append(str(child))
    # Worktrees can be registered outside the default roots. List them for
    # explicit review but never implicitly expand the approved scope.
    outside = set()
    sources = sorted(repos | ({home} if (home / ".git").exists() else set()))
    for path in sources:
        result = git(path, "worktree", "list", "--porcelain", "-z")
        if result["rc"] != 0:
            errors.append({"path": str(path), "error": "worktree list failed"})
            continue
        for field in result["stdout"].split("\0"):
            if field.startswith("worktree "):
                candidate = Path(field[len("worktree "):])
                if candidate == home:
                    continue
                if within(candidate, roots, home) and exact_repo(candidate):
                    repos.add(candidate)
                else:
                    outside.add(str(candidate))
    return sorted(repos), sorted(set(excluded)), sorted(outside), errors


def inventory(roots, home):
    repos, excluded, outside, errors = discover(roots, home)
    results = []
    for repo in repos:
        if not within(repo, roots, home) or not exact_repo(repo):
            errors.append({"path": str(repo), "error": "root changed"})
            continue
        results.append({
            "repo": str(repo),
            "head": git(repo, "rev-parse", "--verify", "HEAD"),
            "status": git(repo, "status", "--porcelain=v1", "--untracked-files=normal"),
            "dry_run": git(repo, "clean", "-ndx"),
        })
    stat = os.statvfs("/")
    return {
        "hostname": socket.gethostname(),
        "home_excluded": all(row["repo"] != str(home) for row in results),
        "roots": [str(root) for root in roots],
        "filesystem": {
            "path": "/",
            "capacity_bytes": stat.f_blocks * stat.f_frsize,
            "available_bytes": stat.f_bavail * stat.f_frsize,
        },
        "pruned_directories": excluded,
        "worktrees_outside_scope": outside,
        "discovery_errors": errors,
        "repositories": results,
    }


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument(
        "--root", action="append", type=Path,
        help="explicit search root under HOME; repeat as needed",
    )
    args = parser.parse_args()
    home = Path.home().resolve()
    roots = args.root or [
        path for path in (home / "Sources", home / "Documents") if path.is_dir()
    ]
    checked = []
    for root in roots:
        path = root.expanduser().absolute()
        if (
            not path.is_dir() or path.resolve() != path or path == home
            or home not in path.parents or path.is_mount()
        ):
            parser.error("root must be a real, non-mounted directory below HOME")
        checked.append(path)
    if not checked:
        parser.error("no search roots; specify --root")
    json.dump(inventory(sorted(set(checked)), home), sys.stdout, indent=2)
    print()


if __name__ == "__main__":
    main()
