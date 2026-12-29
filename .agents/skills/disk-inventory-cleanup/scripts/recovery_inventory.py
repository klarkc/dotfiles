#!/usr/bin/env python3
"""Inventory journaled recovery entries without changing or following them."""

import argparse
import hashlib
import json
import pathlib
import stat
import sys


def inventory(journals, recovery_root):
    if recovery_root.is_symlink():
        raise ValueError("invalid recovery root")
    root = recovery_root.resolve(strict=True)
    if not root.is_dir():
        raise ValueError("invalid recovery root")
    result = []
    for journal in journals:
        with journal.open(encoding="utf-8") as source:
            for line_number, line in enumerate(source, 1):
                row = json.loads(line)
                if row.get("event") != "relocated":
                    continue
                path = pathlib.Path(row["backup"])
                if not path.is_absolute() or ".." in path.parts or not path.is_relative_to(root):
                    raise ValueError("journal path outside recovery root")
                current = root
                parent_ok = True
                for part in path.relative_to(root).parts[:-1]:
                    current = current / part
                    try:
                        mode = current.lstat().st_mode
                    except FileNotFoundError:
                        parent_ok = False
                        break
                    if stat.S_ISLNK(mode) or not stat.S_ISDIR(mode):
                        parent_ok = False
                        break
                try:
                    mode = path.lstat().st_mode if parent_ok else None
                except FileNotFoundError:
                    mode = None
                kind = ("missing" if mode is None else "symlink" if stat.S_ISLNK(mode)
                        else "directory" if stat.S_ISDIR(mode) else "file" if stat.S_ISREG(mode)
                        else "other")
                result.append({
                    "journal": str(journal),
                    "line": line_number,
                    "repo": row.get("repo"),
                    "path": str(path),
                    "relative_path": row.get("path"),
                    "kind": kind,
                    "decision": "preserve_pending_verification",
                })
    return result


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--recovery-root", required=True, type=pathlib.Path)
    parser.add_argument("--journal", required=True, action="append", type=pathlib.Path)
    parser.add_argument("--manifest", type=pathlib.Path)
    parser.add_argument("--manifest-sha256")
    args = parser.parse_args()
    try:
        if bool(args.manifest) != bool(args.manifest_sha256):
            raise ValueError("manifest and its SHA-256 must be supplied together")
        owners = None
        if args.manifest:
            contents = args.manifest.read_bytes()
            if hashlib.sha256(contents).hexdigest() != args.manifest_sha256:
                raise ValueError("manifest SHA-256 mismatch")
            owners = {row["repo"] for row in json.loads(contents)["repositories"]}
        entries = inventory(args.journal, args.recovery_root)
        if owners is not None:
            for entry in entries:
                entry["owner_status"] = ("in_manifest_activity_unverified"
                                         if entry["repo"] in owners else "not_in_manifest")
        payload = json.dumps({"entries": entries}, ensure_ascii=False, sort_keys=True).encode()
        print(json.dumps({"sha256": hashlib.sha256(payload).hexdigest(),
                          "entries": entries}, ensure_ascii=False))
    except (OSError, ValueError, KeyError, json.JSONDecodeError) as exc:
        print("recovery inventory failed: " + str(exc), file=sys.stderr)
        return 1
    return 0


if __name__ == "__main__":
    sys.exit(main())
