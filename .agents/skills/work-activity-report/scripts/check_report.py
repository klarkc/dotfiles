#!/usr/bin/env python3
"""Lint the activity report Markdown before rendering.

Fails on first-person wording, preview markers, secret-looking strings and,
with --strict, on PR numbers or issue keys that are not links. Standard
library only.
"""
import argparse
import re
import sys

FIRST_PERSON = [
    r"\beu\b",
    r"\bmim\b",
    r"\bminhas?\b",
    r"\bmeus?\b",
    r"este computador",
    r"neste computador",
]
MARKERS = [r"PRÉ-VISUALIZAÇÃO", r"\bTODO\b", r"\bTBD\b", r"\[a confirmar"]
SECRETS = [
    r"(?i)\b(password|senha|passwd|secret|token)\s*[:=]\s*\S{6,}",
    r"(?i)bearer\s+[a-z0-9._-]{16,}",
    r"\bAKIA[0-9A-Z]{16}\b",
    r"\b(?:\d{1,3}\.){3}\d{1,3}\b",
]


def parse_args(argv):
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument("report")
    p.add_argument("--issue-prefix", action="append", default=[])
    p.add_argument("--strict", action="store_true", help="unlinked refs are errors")
    p.add_argument("--pages", type=int, help="rendered page count, if known")
    p.add_argument("--max-pages", type=int, default=4)
    return p.parse_args(argv)


def strip_code(text):
    text = re.sub(r"```.*?```", "", text, flags=re.S)
    return re.sub(r"`[^`\n]*`", "", text)


def link_targets(text):
    inline = set(re.findall(r"\[([^\]]+)\]\((?:https?://)[^)]+\)", text))
    refs = {}
    for label, url in re.findall(r"^\[([^\]]+)\]:\s*(\S+)", text, flags=re.M):
        refs[label] = url
    labelled = set(re.findall(r"\[([^\]]+)\]\[([^\]]+)\]", text))
    linked = set(inline)
    for label in re.findall(r"\[([^\]\n]+)\](?!\(|\[|:)", text):
        if label in refs:
            linked.add(label)
    for _text, label in labelled:
        if label in refs:
            linked.add(_text)
    return linked, refs


def unlinked_refs(text, prefixes):
    body = strip_code(text)
    # drop the reference definitions so their labels do not count as mentions
    body = re.sub(r"^\[[^\]]+\]:.*$", "", body, flags=re.M)
    linked, _ = link_targets(text)
    missing = set()
    for pr in re.findall(r"(?<![\w/])#(\d{1,6})\b", body):
        if f"#{pr}" not in linked:
            missing.add(f"#{pr}")
    for prefix in prefixes:
        for key in re.findall(rf"\b({re.escape(prefix)}-\d+)\b", body):
            if key not in linked:
                missing.add(key)
    return sorted(missing)


def find_patterns(text, patterns):
    hits = []
    for i, line in enumerate(strip_code(text).splitlines(), 1):
        for pat in patterns:
            if re.search(pat, line):
                hits.append((i, pat))
    return hits


def main(argv=None):
    args = parse_args(argv)
    with open(args.report, encoding="utf-8") as fh:
        text = fh.read()
    errors = []
    for line, pat in find_patterns(text, FIRST_PERSON):
        errors.append(f"first-person wording at line {line}: /{pat}/")
    for line, pat in find_patterns(text, MARKERS):
        errors.append(f"draft marker at line {line}: /{pat}/")
    for line, pat in find_patterns(text, SECRETS):
        errors.append(f"secret-looking string at line {line} (pattern {pat[:24]}...)")
    missing = unlinked_refs(text, args.issue_prefix)
    if missing:
        msg = "unlinked references: " + ", ".join(missing)
        if args.strict:
            errors.append(msg)
        else:
            print(f"check_report: warning: {msg}", file=sys.stderr)
    if args.pages is not None and args.pages > args.max_pages:
        errors.append(f"{args.pages} pages rendered; limit is {args.max_pages}")
    if errors:
        for err in errors:
            print(f"check_report: {err}", file=sys.stderr)
        return 1
    print("check_report: ok")
    return 0


if __name__ == "__main__":
    sys.exit(main())
