#!/usr/bin/env python3
"""Validate and regenerate the upstream standalone runtime's file manifest."""
import hashlib
import json
from pathlib import Path
import sys


def file_record(root, name):
    path = root / name
    if not path.resolve().is_relative_to(root) or not path.is_file():
        raise ValueError("Invalid or escaping runtime file")
    with path.open("rb") as stream:
        digest = hashlib.file_digest(stream, "sha256").hexdigest()
    return {"path": name, "size": path.stat().st_size, "sha256": digest}


def bundle_id(files):
    digest = hashlib.sha256()
    for item in files:
        for field in ("path", "size", "sha256"):
            digest.update(str(item[field]).encode("utf-8") + b"\0")
    return digest.hexdigest()


def main():
    action, directory, package = sys.argv[1:]
    root = Path(directory).resolve()
    path = root / "manifest.json"
    manifest = json.loads(path.read_text())
    source = json.loads(Path(package).read_text())
    runtime = json.loads((root / "app/package.json").read_text())
    if (
        manifest["schemaVersion"] != 2
        or manifest["appVersion"] != source["version"]
        or runtime["version"] != source["version"]
        or source["dependencies"] != runtime["dependencies"]
        or manifest["bunVersion"] != "1.4.0"
        or source["packageManager"] != "bun@1.4.0"
        or manifest["platform"] != "linux"
        or manifest["arch"] != "x64"
    ):
        raise ValueError("Upstream source/runtime contract mismatch")
    names = [record["path"] for record in manifest["files"]]
    actual_names = sorted(
        str(p.relative_to(root))
        for p in root.rglob("*")
        if p.is_file() and p != path
    )
    if names != sorted(set(names)) or names != actual_names:
        raise ValueError("Runtime inventory differs from manifest")
    records = [file_record(root, name) for name in names]
    if action == "verify":
        if records != manifest["files"] or bundle_id(records) != manifest["bundleId"]:
            raise ValueError("Runtime manifest hash mismatch")
    elif action == "refresh":
        # Only these files may change during packaging. Preserve all other
        # dependency files and upstream license/notices byte for byte.
        changed = {a["path"] for a, b in zip(records, manifest["files"]) if a != b}
        allowed = {
            "app/cli.js",
            "app/browser-helper.cjs",
            "app/opencode-identity-plugin.js",
            "runtime/bun",
            "bin/codex-chatgpt-web",
        }
        if not changed <= allowed:
            raise ValueError("Unexpected runtime file changed during rebuild")
        manifest["files"] = records
        manifest["bundleId"] = bundle_id(records)
        path.write_text(json.dumps(manifest, indent=2) + "\n")
    else:
        raise ValueError("Expected verify or refresh")
    print(f"Runtime manifest {action}: {len(records)} files")


if __name__ == "__main__":
    main()
