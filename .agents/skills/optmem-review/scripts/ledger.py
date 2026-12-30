#!/usr/bin/env python3
"""Private, atomic per-item review ledger; does not collect or interpret data."""
import argparse
import fcntl
import hashlib
import json
import os
from pathlib import Path
import tempfile


def identity(item):
    if not isinstance(item, dict):
        raise ValueError("item must be an object")
    values = []
    for key in ("source", "item", "revision"):
        value = item.get(key)
        if not isinstance(value, str) or not value or len(value) > 4096:
            raise ValueError("source, item and revision must be nonempty strings")
        values.append(value)
    return values


def key(item):
    data = json.dumps(identity(item), ensure_ascii=False, separators=(",", ":"))
    return hashlib.sha256(data.encode()).hexdigest()


def private_root():
    base = Path(os.environ.get("XDG_STATE_HOME") or Path.home() / ".local/state")
    root = base / "optmem-review"
    root.mkdir(mode=0o700, parents=True, exist_ok=True)
    if root.is_symlink() or not root.is_dir() or root.stat().st_uid != os.getuid():
        raise ValueError("unsafe state directory")
    os.chmod(root, 0o700)
    return root


def atomic_json(path, data):
    fd, name = tempfile.mkstemp(prefix=".ledger-", dir=path.parent)
    try:
        with os.fdopen(fd, "w", encoding="utf-8") as out:
            json.dump(data, out, ensure_ascii=False, sort_keys=True)
            out.write("\n")
            out.flush()
            os.fsync(out.fileno())
        os.replace(name, path)
        directory = os.open(path.parent, os.O_RDONLY | os.O_DIRECTORY)
        try:
            os.fsync(directory)
        finally:
            os.close(directory)
    finally:
        if os.path.exists(name):
            os.unlink(name)


def load(path, default):
    if not path.exists():
        return default
    with path.open(encoding="utf-8") as source:
        return json.load(source)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    sub = parser.add_subparsers(dest="command", required=True)
    pending = sub.add_parser("pending")
    pending.add_argument("--inventory", type=Path, required=True)
    record = sub.add_parser("record")
    record.add_argument("--result", type=Path, required=True)
    sub.add_parser("results")
    args = parser.parse_args()
    root = private_root()
    lockfd = os.open(root / "lock", os.O_CREAT | os.O_RDWR | os.O_NOFOLLOW, 0o600)
    with os.fdopen(lockfd, "r+") as lock:
        fcntl.flock(lock, fcntl.LOCK_EX)
        path = root / "ledger.json"
        ledger = load(path, {})
        if not isinstance(ledger, dict):
            raise ValueError("invalid ledger")
        if args.command == "pending":
            inventory = load(args.inventory, None)
            if not isinstance(inventory, list):
                raise ValueError("inventory must be an array")
            seen = set()
            remaining = []
            for item in inventory:
                digest = key(item)
                if digest in seen:
                    continue
                seen.add(digest)
                if digest not in ledger:
                    remaining.append(dict(zip(("source", "item", "revision"), identity(item))))
            print(json.dumps(remaining, ensure_ascii=False))
        elif args.command == "record":
            result = load(args.result, None)
            digest = key(result)
            if (result.get("coverage") != "complete"
                    or not isinstance(result.get("reviewed_at"), str)
                    or not result["reviewed_at"]
                    or not isinstance(result.get("findings"), list)):
                raise ValueError("only complete, dated review results may be recorded")
            if digest in ledger and ledger[digest] != result:
                raise ValueError("item revision already recorded with different result")
            ledger[digest] = result
            atomic_json(path, ledger)
            print("recorded")
        else:
            print(json.dumps(list(ledger.values()), ensure_ascii=False))


if __name__ == "__main__":
    main()
