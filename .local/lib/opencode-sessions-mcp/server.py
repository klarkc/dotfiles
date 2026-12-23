#!/usr/bin/env python3
"""Read-only MCP server: list and read the user's OpenCode sessions.

ZeroClaw's brain runs inside OpenCode over ACP, where ZeroClaw's native
`opencode_sessions` tool is unreachable; ZeroClaw forwards its `[mcp.servers]`
to OpenCode instead, so this server gives the assistant the same view in both
modes (native ZeroClaw brain or OpenCode over ACP).

Data comes from the OpenCode CLI (`opencode session list --format json` and
`opencode session export`), never from OpenCode's internal database. Nothing
is written. Bump note: on an OpenCode upgrade recheck both commands' JSON
(list: id/title/directory/created/updated; export: info.time.busy/idle,
info.outcome, messages[].type/text/content) and rerun test_server.py.
"""
from __future__ import annotations

import json
import os
from pathlib import Path
import re
import shutil
import subprocess
import sys
from datetime import datetime, timezone

TIMEOUT_SECS = 60
MAX_TEXT = 1200
SESSION_RE = re.compile(r"ses_[A-Za-z0-9]{8,64}")

LIST_SCHEMA = {
    "name": "opencode_sessions_list",
    "description": (
        "List the user's top-level OpenCode sessions in one project directory, "
        "newest first: id, title, directory, created and updated times. "
        "Defaults to the home directory; pass another absolute project "
        "directory to see that project's sessions."
    ),
    "inputSchema": {
        "type": "object",
        "properties": {
            "directory": {"type": "string", "description": "Absolute project directory (default: home)."},
            "limit": {"type": "integer", "minimum": 1, "maximum": 50, "description": "How many sessions (default 15)."},
        },
        "additionalProperties": False,
    },
}
READ_SCHEMA = {
    "name": "opencode_session_read",
    "description": (
        "Read one OpenCode session: title, agent, whether it is busy or idle, "
        "its last outcome, and its last messages (user and assistant text, "
        "tool names with status). Use it to report what a session is doing."
    ),
    "inputSchema": {
        "type": "object",
        "properties": {
            "sessionID": {"type": "string", "description": "Session ID (ses_…)."},
            "last": {"type": "integer", "minimum": 1, "maximum": 50, "description": "How many recent messages (default 10)."},
        },
        "required": ["sessionID"],
        "additionalProperties": False,
    },
}


def iso(millis: object) -> str | None:
    if not isinstance(millis, (int, float)):
        return None
    return datetime.fromtimestamp(millis / 1000, tz=timezone.utc).isoformat(timespec="seconds")


def clip(text: str, limit: int = MAX_TEXT) -> str:
    text = text.strip()
    return text if len(text) <= limit else text[: limit - 1] + "…"


def opencode(args: list[str], cwd: Path) -> object:
    binary = shutil.which("opencode")
    if not binary:
        raise RuntimeError("opencode CLI not found on PATH")
    result = subprocess.run(
        [binary, *args], cwd=cwd, capture_output=True, text=True, timeout=TIMEOUT_SECS, check=False
    )
    if result.returncode != 0:
        raise RuntimeError(f"opencode {args[0]} {args[1]} failed (exit {result.returncode})")
    return json.loads(result.stdout)


def list_sessions(args: dict) -> object:
    if set(args) - {"directory", "limit"}:
        raise ValueError("unknown argument")
    directory = Path(args.get("directory") or Path.home())
    limit = args.get("limit", 15)
    if not directory.is_absolute() or not directory.is_dir():
        raise ValueError("directory must be an existing absolute path")
    if not isinstance(limit, int) or isinstance(limit, bool) or not 1 <= limit <= 50:
        raise ValueError("limit must be 1-50")
    rows = opencode(["session", "list", "--format", "json", "-n", str(limit)], directory)
    if not isinstance(rows, list):
        raise RuntimeError("unexpected session list output")
    return [
        {
            "id": row.get("id"),
            "title": row.get("title"),
            "directory": row.get("directory"),
            "created": iso(row.get("created")),
            "updated": iso(row.get("updated")),
        }
        for row in rows
        if isinstance(row, dict)
    ]


def summarize(message: dict) -> dict | None:
    kind = message.get("type")
    when = iso((message.get("time") or {}).get("created"))
    if kind == "user":
        return {"type": "user", "at": when, "text": clip(str(message.get("text", "")))}
    if kind == "assistant":
        texts, tools = [], []
        for part in message.get("content") or []:
            if not isinstance(part, dict):
                continue
            if part.get("type") == "text" and isinstance(part.get("text"), str):
                texts.append(part["text"])
            elif part.get("type") == "tool":
                tools.append({"tool": part.get("name"), "status": (part.get("state") or {}).get("status")})
        item = {"type": "assistant", "at": when, "agent": message.get("agent")}
        if texts:
            item["text"] = clip(" ".join(texts))
        if tools:
            item["tools"] = tools
        return item if texts or tools else None
    if kind == "idle":
        return {"type": "idle", "at": when, "outcome": message.get("outcome")}
    return None


def read_session(args: dict) -> object:
    if set(args) - {"sessionID", "last"}:
        raise ValueError("unknown argument")
    session_id = args.get("sessionID")
    last = args.get("last", 10)
    if not isinstance(session_id, str) or not SESSION_RE.fullmatch(session_id):
        raise ValueError("sessionID must look like ses_…")
    if not isinstance(last, int) or isinstance(last, bool) or not 1 <= last <= 50:
        raise ValueError("last must be 1-50")
    data = opencode(["session", "export", session_id], Path.home())
    info = data.get("info") or {}
    times = info.get("time") or {}
    busy, idle = times.get("busy"), times.get("idle")
    state = "busy" if isinstance(busy, (int, float)) and (not isinstance(idle, (int, float)) or busy > idle) else "idle"
    messages = [m for m in (summarize(m) for m in data.get("messages") or [] if isinstance(m, dict)) if m]
    return {
        "id": info.get("id"),
        "title": info.get("title"),
        "agent": info.get("agent"),
        "state": state,
        "outcome": info.get("outcome"),
        "updated": iso(times.get("updated")),
        "messages": messages[-last:],
    }


TOOLS = {"opencode_sessions_list": list_sessions, "opencode_session_read": read_session}


def dispatch(request: object) -> dict | None:
    if not isinstance(request, dict) or request.get("jsonrpc") != "2.0":
        return {"jsonrpc": "2.0", "id": None, "error": {"code": -32600, "message": "Invalid JSON-RPC request"}}
    ident = request.get("id")
    if ident is None:
        return None
    method = request.get("method")
    if method == "initialize":
        return {"jsonrpc": "2.0", "id": ident, "result": {
            "protocolVersion": "2025-03-26",
            "capabilities": {"tools": {"listChanged": False}},
            "serverInfo": {"name": "opencode-sessions", "version": "0.1.0"}}}
    if method == "ping":
        return {"jsonrpc": "2.0", "id": ident, "result": {}}
    if method == "tools/list":
        return {"jsonrpc": "2.0", "id": ident, "result": {"tools": [LIST_SCHEMA, READ_SCHEMA]}}
    if method == "tools/call":
        params = request.get("params")
        try:
            if not isinstance(params, dict) or params.get("name") not in TOOLS:
                raise ValueError("unknown tool")
            args = params.get("arguments") or {}
            if not isinstance(args, dict):
                raise ValueError("arguments must be an object")
            outcome = TOOLS[params["name"]](args)
            return {"jsonrpc": "2.0", "id": ident, "result": {
                "content": [{"type": "text", "text": json.dumps(outcome, ensure_ascii=False)}], "isError": False}}
        except (ValueError, RuntimeError, OSError, subprocess.TimeoutExpired, json.JSONDecodeError) as error:
            return {"jsonrpc": "2.0", "id": ident, "result": {
                "content": [{"type": "text", "text": f"opencode-sessions: {error}"}], "isError": True}}
    return {"jsonrpc": "2.0", "id": ident, "error": {"code": -32601, "message": "Method not found"}}


def main() -> int:
    for line in sys.stdin:
        line = line.strip()
        if not line:
            continue
        try:
            request = json.loads(line)
        except json.JSONDecodeError:
            response = {"jsonrpc": "2.0", "id": None, "error": {"code": -32700, "message": "Parse error"}}
        else:
            response = dispatch(request)
        if response is not None:
            sys.stdout.write(json.dumps(response, ensure_ascii=False) + "\n")
            sys.stdout.flush()
    return 0


if __name__ == "__main__":
    os.umask(0o077)
    raise SystemExit(main())
