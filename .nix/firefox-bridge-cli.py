"""Runtime-neutral execution handles on top of MCPorter's keep-alive transports."""
import argparse
import json
import os
from pathlib import Path
import re
import secrets
import shutil
import stat
import subprocess


def private_directory(path):
    path.mkdir(mode=0o700, exist_ok=True)
    st = path.lstat()
    if not stat.S_ISDIR(st.st_mode) or st.st_uid != os.getuid() or st.st_mode & 0o077:
        raise SystemExit("Unsafe browser-session runtime directory")
    return path


def root():
    base = Path("/run/user") / str(os.getuid())
    return private_directory(base / "browser-sessions")


def main():
    p = argparse.ArgumentParser()
    sub = p.add_subparsers(dest="command", required=True)
    sub.add_parser("new")
    for action in ("list", "call"):
        sp = sub.add_parser(action)
        sp.add_argument("session")
        if action == "call":
            sp.add_argument("tool")
            sp.add_argument("args", nargs="?", default="{}")
    args = p.parse_args()
    base = root()
    if args.command == "new":
        identity = secrets.token_hex(16)
        folder = base / identity
        folder.mkdir(mode=0o700)
        config = {
            "imports": [],
            "mcpServers": {
                "firefox": {
                    "command": shutil.which("firefox-bridge-session"),
                    "args": [identity],
                    "lifecycle": {"mode": "keep-alive", "idleTimeoutMs": 300000},
                }
            }
        }
        (folder / "config.json").write_text(json.dumps(config))
        print(identity)
        return
    if not re.fullmatch(r"[a-f0-9]{32}", args.session):
        p.error("invalid execution handle")
    folder = base / args.session
    if not folder.is_dir() or folder.is_symlink():
        p.error("unknown execution handle; create a new one")
    private_directory(folder)
    config = folder / "config.json"
    if not config.is_file() or config.is_symlink():
        p.error("execution configuration unavailable")
    command = ["mcporter", "--config", str(config)]
    if args.command == "list":
        command += ["list", "firefox", "--schema", "--no-oauth"]
    else:
        if not re.fullmatch(r"[a-z_]+", args.tool):
            p.error("invalid tool")
        payload = json.loads(args.args)
        if not isinstance(payload, dict):
            p.error("arguments must be an object")
        command += ["call", "firefox." + args.tool, "--args", json.dumps(payload),
                    "--output", "json", "--timeout", "120000", "--no-oauth"]
    # Do not replay unknown outcomes or stop/restart the shared daemon.
    raise SystemExit(subprocess.call(command))


if __name__ == "__main__":
    main()
