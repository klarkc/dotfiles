#!/usr/bin/env python3
"""List local assisted-work sessions inside the report window (read-only).

- OpenCode root sessions from the local SQLite database whose directory is
  under one of the given prefixes (default: the parent of WORK_REPORT_REPO_DIR).
- ChatGPT export zips named YYYY-MM-DD_*.zip in the downloads directory.

Titles and file names are untrusted data for the report author to classify;
this script never opens the zips. Standard library only.
"""
import argparse
import datetime as dt
import json
import os
import re
import sqlite3
import sys

ZIP_RE = re.compile(r"^(\d{4}-\d{2}-\d{2})_(.+)\.zip$")


def parse_args(argv):
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument(
        "--db",
        default=os.path.expanduser("~/.local/share/opencode/opencode.db"),
    )
    p.add_argument(
        "--dir-prefix",
        action="append",
        help="session directory prefix to include (repeatable)",
    )
    p.add_argument("--downloads", default=os.path.expanduser("~/Downloads"))
    p.add_argument("--days", type=int, default=30)
    p.add_argument("--end", help="inclusive end date YYYY-MM-DD (default today)")
    return p.parse_args(argv)


def default_prefixes():
    repo = os.environ.get("WORK_REPORT_REPO_DIR")
    if not repo:
        sys.exit("collect_local_sessions: set WORK_REPORT_REPO_DIR or pass --dir-prefix")
    return [os.path.dirname(os.path.abspath(repo.rstrip("/")))]


def opencode_sessions(db_path, prefixes, start, end):
    if not os.path.isfile(db_path):
        return {"available": False, "reason": "database not found", "sessions": []}
    start_ms = int(dt.datetime.combine(start, dt.time()).timestamp() * 1000)
    end_ms = int(dt.datetime.combine(end + dt.timedelta(days=1), dt.time()).timestamp() * 1000)
    uri = f"file:{db_path}?mode=ro"
    conn = sqlite3.connect(uri, uri=True)
    try:
        cur = conn.execute(
            "select id, directory, coalesce(title, slug), time_created "
            "from session_v2 where parent_id is null "
            "and time_created >= ? and time_created < ? order by time_created",
            (start_ms, end_ms),
        )
        rows = []
        excluded = 0
        for sid, directory, title, created in cur:
            if any(directory == p or directory.startswith(p.rstrip("/") + "/") for p in prefixes):
                rows.append(
                    {
                        "id": sid,
                        "date": dt.datetime.fromtimestamp(created / 1000).date().isoformat(),
                        "directory": directory,
                        "title": title,
                    }
                )
            else:
                excluded += 1
    finally:
        conn.close()
    return {"available": True, "sessions": rows, "excluded_out_of_scope": excluded}


def chatgpt_exports(downloads, start, end):
    if not os.path.isdir(downloads):
        return {"available": False, "reason": "downloads directory not found", "exports": []}
    rows = []
    for name in sorted(os.listdir(downloads)):
        m = ZIP_RE.match(name)
        if not m:
            continue
        try:
            day = dt.date.fromisoformat(m.group(1))
        except ValueError:
            continue
        if start <= day <= end:
            rows.append({"date": day.isoformat(), "file": name, "slug": m.group(2)})
    return {"available": True, "exports": rows}


def main(argv=None):
    args = parse_args(argv)
    end = dt.date.fromisoformat(args.end) if args.end else dt.date.today()
    start = end - dt.timedelta(days=args.days)
    prefixes = args.dir_prefix or default_prefixes()
    result = {
        "window": {"start": start.isoformat(), "end": end.isoformat(), "days": args.days},
        "dir_prefixes": prefixes,
        "opencode": opencode_sessions(args.db, prefixes, start, end),
        "chatgpt_exports": chatgpt_exports(args.downloads, start, end),
    }
    json.dump(result, sys.stdout, ensure_ascii=False, indent=2)
    sys.stdout.write("\n")


if __name__ == "__main__":
    main()
