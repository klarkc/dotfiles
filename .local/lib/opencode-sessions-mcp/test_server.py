#!/usr/bin/env python3
"""Offline test of the opencode-sessions MCP server with a fake `opencode` CLI."""
from __future__ import annotations

import json
import os
from pathlib import Path
import subprocess
import sys
import tempfile

HERE = Path(__file__).resolve().parent
FAKE = r'''
import json, os, sys
args = sys.argv[1:]
open(os.environ["FAKE_LOG"], "a").write(json.dumps({"args": args, "cwd": os.getcwd()}) + "\n")
if args[:2] == ["session", "list"]:
    print(json.dumps([{"id": "ses_aaaaaaaaaaaa", "title": "Fix build", "directory": os.getcwd(),
                       "created": 1700000000000, "updated": 1700000100000, "projectId": "p"}]))
elif args[:2] == ["session", "export"] and args[2] == "ses_aaaaaaaaaaaa":
    print(json.dumps({"info": {"id": "ses_aaaaaaaaaaaa", "title": "Fix build", "agent": "build",
                               "outcome": "succeeded",
                               "time": {"updated": 1700000100000, "busy": 1700000090000, "idle": 1700000050000}},
                      "messages": [
                          {"type": "agent-switched", "time": {"created": 1}},
                          {"type": "user", "text": "make it pass", "time": {"created": 1700000000000}},
                          {"type": "assistant", "agent": "build", "time": {"created": 1700000001000},
                           "content": [{"type": "reasoning", "text": "hidden"},
                                       {"type": "text", "text": "Running the tests."},
                                       {"type": "tool", "name": "shell", "state": {"status": "running"}}]},
                          {"type": "idle", "outcome": "succeeded", "time": {"created": 1700000002000}}]}))
else:
    sys.exit(3)
'''


def main() -> int:
    with tempfile.TemporaryDirectory(prefix="opencode-sessions-mcp-") as temporary:
        base = Path(temporary)
        bindir = base / "bin"
        bindir.mkdir()
        fake = bindir / "opencode"
        # No /usr/bin/env in the Nix build sandbox: pin this interpreter.
        fake.write_text(f"#!{sys.executable}" + FAKE)
        fake.chmod(0o700)
        project = base / "project"
        project.mkdir()
        log = base / "calls.jsonl"
        env = {**os.environ, "PATH": f"{bindir}:{os.environ.get('PATH', '')}", "HOME": str(base), "FAKE_LOG": str(log)}
        calls = [
            {"jsonrpc": "2.0", "id": 1, "method": "initialize", "params": {}},
            {"jsonrpc": "2.0", "method": "notifications/initialized"},
            {"jsonrpc": "2.0", "id": 2, "method": "tools/list"},
            {"jsonrpc": "2.0", "id": 3, "method": "tools/call", "params": {"name": "opencode_sessions_list", "arguments": {"directory": str(project), "limit": 5}}},
            {"jsonrpc": "2.0", "id": 4, "method": "tools/call", "params": {"name": "opencode_session_read", "arguments": {"sessionID": "ses_aaaaaaaaaaaa", "last": 2}}},
            {"jsonrpc": "2.0", "id": 5, "method": "tools/call", "params": {"name": "opencode_session_read", "arguments": {"sessionID": "ses_x; rm -rf /"}}},
            {"jsonrpc": "2.0", "id": 6, "method": "tools/call", "params": {"name": "opencode_sessions_list", "arguments": {"directory": "relative"}}},
            {"jsonrpc": "2.0", "id": 7, "method": "tools/call", "params": {"name": "opencode_session_read", "arguments": {"sessionID": "ses_bbbbbbbbbbbb"}}},
            {"jsonrpc": "2.0", "id": 8, "method": "tools/call", "params": {"name": "nope", "arguments": {}}},
        ]
        result = subprocess.run(
            [sys.executable, "-I", str(HERE / "server.py")],
            input="\n".join(json.dumps(c) for c in calls) + "\n",
            capture_output=True, text=True, env=env, timeout=60, check=True,
        )
        responses = {r["id"]: r for r in map(json.loads, result.stdout.splitlines())}
        assert 1 in responses and responses[1]["result"]["serverInfo"]["name"] == "opencode-sessions"
        assert None not in responses, "notifications get no response"
        assert [t["name"] for t in responses[2]["result"]["tools"]] == ["opencode_sessions_list", "opencode_session_read"]

        assert responses[3]["result"]["isError"] is False, responses[3]
        listed = json.loads(responses[3]["result"]["content"][0]["text"])
        assert listed == [{"id": "ses_aaaaaaaaaaaa", "title": "Fix build", "directory": str(project),
                           "created": "2023-11-14T22:13:20+00:00", "updated": "2023-11-14T22:15:00+00:00"}], listed

        session = json.loads(responses[4]["result"]["content"][0]["text"])
        assert session["state"] == "busy" and session["outcome"] == "succeeded", session
        assert [m["type"] for m in session["messages"]] == ["assistant", "idle"], session
        assert session["messages"][0]["text"] == "Running the tests."
        assert session["messages"][0]["tools"] == [{"tool": "shell", "status": "running"}]
        assert "hidden" not in responses[4]["result"]["content"][0]["text"], "reasoning is never returned"

        for ident in (5, 6, 7, 8):
            assert responses[ident]["result"]["isError"] is True, responses[ident]

        invoked = [json.loads(line) for line in log.read_text().splitlines()]
        assert invoked[0] == {"args": ["session", "list", "--format", "json", "-n", "5"], "cwd": str(project)}
        assert invoked[1]["args"] == ["session", "export", "ses_aaaaaaaaaaaa"]
        assert all("ses_x; rm -rf /" not in call["args"] for call in invoked), "invalid IDs never reach the CLI"
        assert len(invoked) == 3, "only valid requests reach the CLI"
    print("opencode-sessions-mcp: passed")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
