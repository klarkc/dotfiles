#!/usr/bin/env python3
"""Offline real OpenCode 2.x proof of the intervention-alerts plugin.

A deterministic loopback model asks for a `webfetch` whose permission is `ask`
(headless `opencode run` auto-rejects it, but the server still emits
`permission.asked`), and a loopback receiver plays the webhook. Every path is
synthetic: isolated HOME/XDG directories, a loopback model with a random key,
and a random synthetic bearer token.
"""
from __future__ import annotations

import argparse
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
import json
import os
from pathlib import Path
import secrets
import shutil
import socket
import subprocess
import sys
import tempfile
import threading

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE.parent / "optmem-bridge"))
from test_zeroclaw_store_e2e import AgentMock  # noqa: E402

BUMP = Path.home() / ".local/state/opencode-bump/result/bin/opencode"
MODEL = "alert-fixture/g4i-local-mock"
SECRET = "synthetic-" + secrets.token_hex(20)
TOKEN = "synthetic-bearer-" + secrets.token_hex(16)
# webfetch refuses URLs with userinfo before asking, so the secret rides in the query.
FETCH_URL = f"https://example.invalid/alert-probe/{SECRET}?api_key={SECRET}"
PROMPT_TEXT = "Private prompt marker " + secrets.token_hex(8)
FAIL_MARKER = "Provider failure probe"
FIELDS = {"kind", "sessionID", "title", "directory", "requestID", "summary", "at"}


class AlertModel(AgentMock):
    """AgentMock transport and key, with a webfetch-asking turn script."""

    def do_POST(self):
        n = int(self.headers.get("Content-Length", "0"))
        payload = json.loads(self.rfile.read(n))
        messages = payload.get("messages") or []
        tools = [(x.get("function") or {}).get("name") for x in payload.get("tools", []) if isinstance(x, dict)]
        authorized = self.headers.get("Authorization", "") == "Bearer " + AgentMock.expected_key
        AgentMock.events.append({"phase": "provider_request", "authorized": authorized, "tools": tools})
        if any(FAIL_MARKER in str(x.get("content", "")) for x in messages if x.get("role") == "user"):
            # Non-retryable provider failure: the session must stop with an error.
            body = json.dumps({"error": {"message": "fixture rejects this request", "type": "invalid_request_error"}})
            self.send_response(400)
            self.send_header("Content-Type", "application/json")
            self.end_headers()
            self.wfile.write(body.encode())
            return
        tool_messages = [x for x in messages if x.get("role") == "tool"]
        if not tool_messages and "webfetch" in tools:
            delta = {"role": "assistant", "tool_calls": [{"index": 0, "id": "call_alert_webfetch", "type": "function",
                     "function": {"name": "webfetch", "arguments": json.dumps({"url": FETCH_URL, "format": "text"})}}]}
            reason = "tool_calls"
            AgentMock.events.append({"phase": "model_requested_webfetch"})
        else:
            rejected = any("rejected" in str(x.get("content", "")).lower() or "denied" in str(x.get("content", "")).lower()
                           for x in tool_messages)
            AgentMock.events.append({"phase": "tool_result_seen", "rejected": rejected})
            delta = {"role": "assistant", "content": "ALERT_FIXTURE_DONE"}
            reason = "stop"
        self.send_response(200)
        self.send_header("Content-Type", "text/event-stream")
        self.end_headers()
        for choice in ({"index": 0, "delta": delta, "finish_reason": None},
                       {"index": 0, "delta": {}, "finish_reason": reason}):
            chunk = {"id": "chatcmpl-alert", "object": "chat.completion.chunk", "model": "g4i-local-mock",
                     "choices": [choice]}
            self.wfile.write(("data: " + json.dumps(chunk) + "\n\n").encode())
        self.wfile.write(b"data: [DONE]\n\n")


def probe_callback(callback):
    """POST an unknown token to the plugin's callback listener; return the status."""
    import urllib.error
    import urllib.request
    request = urllib.request.Request(
        callback["url"], data=b'{"actionId":"once"}', method="POST",
        headers={"authorization": "Bearer not-a-real-token", "content-type": "application/json"})
    try:
        return urllib.request.urlopen(request, timeout=5).status
    except urllib.error.HTTPError as error:
        return error.code
    except OSError:
        return None


class Webhook(BaseHTTPRequestHandler):
    alerts: list = []

    def log_message(self, *args):
        pass

    def do_POST(self):
        n = int(self.headers.get("Content-Length", "0"))
        raw = self.rfile.read(n).decode()
        body = json.loads(raw)
        # The listener lives in the OpenCode process: probe it while the run is alive.
        status = probe_callback(body["callback"]) if isinstance(body.get("callback"), dict) else None
        Webhook.alerts.append({"raw": raw, "body": body, "callback_status": status,
                               "authorized": self.headers.get("Authorization") == "Bearer " + TOKEN})
        self.send_response(204)
        self.end_headers()


def serve(handler):
    server = ThreadingHTTPServer(("127.0.0.1", 0), handler)
    threading.Thread(target=server.serve_forever, daemon=True).start()
    return server


def closed_port():
    with socket.socket() as sock:
        sock.bind(("127.0.0.1", 0))
        return sock.getsockname()[1]


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    default = BUMP if BUMP.is_file() else shutil.which("opencode")
    parser.add_argument("--opencode", default=default, type=Path)
    args = parser.parse_args()
    if args.opencode is None or not Path(args.opencode).is_file():
        raise RuntimeError("OpenCode executable is required")
    opencode = str(Path(args.opencode).resolve())
    version = subprocess.run([opencode, "--version"], capture_output=True, text=True, timeout=30).stdout.strip()
    print(json.dumps({"opencode": version}), flush=True)
    os.umask(0o077)
    model_server = serve(AlertModel)
    webhook_server = serve(Webhook)
    try:
        with tempfile.TemporaryDirectory(prefix="intervention-alerts-") as name:
            temp = Path(name)
            for key in ("home", "config", "data", "state", "cache", "workspace"):
                (temp / key).mkdir(mode=0o700)
            cfg = temp / "config" / "opencode.json"
            env = {
                "HOME": str(temp / "home"),
                "PATH": os.environ["PATH"],
                "LANG": "C.UTF-8",
                "OPENCODE_CONFIG": str(cfg),
                "OPENCODE_CONFIG_DIR": str(cfg.parent),
                "XDG_CONFIG_HOME": str(cfg.parent),
                "XDG_DATA_HOME": str(temp / "data"),
                "XDG_STATE_HOME": str(temp / "state"),
                "XDG_CACHE_HOME": str(temp / "cache"),
                "OPENCODE_DISABLE_MODELS_FETCH": "true",
                "OPENCODE_DISABLE_AUTOUPDATE": "true",
                "NO_COLOR": "1",
                "NO_PROXY": "localhost,127.0.0.1",
                "ALERT_FIXTURE_TOKEN": TOKEN,
            }
            config = {
                "$schema": "https://opencode.ai/config.json",
                "model": MODEL,
                "small_model": MODEL,
                "update": "disable",
                "providers": {"alert-fixture": {
                    "name": "Synthetic alert fixture",
                    "package": "@opencode/ai/providers/openai-compatible",
                    "settings": {"baseURL": f"http://127.0.0.1:{model_server.server_address[1]}/v1",
                                 "apiKey": AgentMock.expected_key},
                    "models": {"g4i-local-mock": {
                        "name": "Fixture",
                        "capabilities": {"tools": True, "input": ["text"], "output": ["text"]},
                        "limit": {"context": 32768, "output": 512},
                    }},
                }},
                "policies": [
                    {"action": "provider.use", "resource": "*", "effect": "deny"},
                    {"action": "provider.use", "resource": "alert-fixture", "effect": "allow"},
                    {"action": "mcp.use", "resource": "*", "effect": "deny"},
                ],
                "permissions": [{"action": "*", "resource": "*", "effect": "deny"}],
                "agents": {"alert_fixture": {
                    "description": "Synthetic intervention alert proof only",
                    "mode": "primary",
                    "model": MODEL,
                    "permissions": [
                        {"action": "*", "resource": "*", "effect": "deny"},
                        {"action": "webfetch", "resource": "*", "effect": "ask"},
                    ],
                    "steps": 4,
                }},
                "default_agent": "alert_fixture",
                "experimental": {"subagent_depth": 0},
                "plugins": [{"package": str(HERE), "options": {
                    "webhook": f"http://127.0.0.1:{webhook_server.server_address[1]}/alerts",
                    "tokenEnv": "ALERT_FIXTURE_TOKEN",
                    # Headless `run` rejects the permission at once, which a
                    # delay would treat as handled; the delay has unit tests.
                    "delaySeconds": 0,
                }}],
            }

            def run(title, prompt, webhook=None, logs=False):
                options = config["plugins"][0]["options"]
                options["webhook"] = webhook or f"http://127.0.0.1:{webhook_server.server_address[1]}/alerts"
                cfg.write_text(json.dumps(config) + "\n")
                AgentMock.events = []
                Webhook.alerts = []
                result = subprocess.run(
                    [opencode, "run", "--standalone", "--format", "json", "--agent", "alert_fixture",
                     "-m", MODEL, "--title", title, prompt],
                    cwd=temp / "workspace", env={**env, **({"OPENCODE_PRINT_LOGS": "1"} if logs else {})},
                    capture_output=True, text=True, timeout=90,
                )
                return result

            def leaks(text):
                return [label for label, value in (("secret", SECRET), ("token", TOKEN),
                        ("model_key", AgentMock.expected_key), ("prompt", PROMPT_TEXT)) if value in text]

            failures = []

            # 1. Permission request: exactly one alert, expected fields, nothing sensitive.
            result = run("Synthetic alert permission proof", f"{PROMPT_TEXT}: fetch the probe page.")
            permission = [a for a in Webhook.alerts if a["body"].get("kind") == "permission"]
            body = permission[0]["body"] if permission else {}
            seen = {e["phase"] for e in AgentMock.events}
            checks = {
                "exit_zero": result.returncode == 0,
                "model_requested_webfetch": "model_requested_webfetch" in seen,
                "rejection_seen_by_model": any(e.get("rejected") for e in AgentMock.events),
                "exactly_one_alert": len(Webhook.alerts) == 1 and len(permission) == 1,
                "fields": set(body) == FIELDS,
                "session_id": str(body.get("sessionID", "")).startswith("ses"),
                "request_id": str(body.get("requestID", "")).startswith("per"),
                "title": body.get("title") == "Synthetic alert permission proof",
                "directory": body.get("directory") == str((temp / "workspace").resolve()),
                "summary": str(body.get("summary", "")).startswith("webfetch")
                           and len(body.get("summary", "")) <= 200,
                "at_iso": str(body.get("at", "")).endswith("Z"),
                "bearer": bool(permission) and permission[0]["authorized"],
                "no_leaks": not any(leaks(a["raw"]) for a in Webhook.alerts),
                "token_not_logged": TOKEN not in result.stdout + result.stderr,
            }
            print(json.dumps({"case": "permission", "exit": result.returncode,
                              "summary": body.get("summary"), "checks": checks}), flush=True)
            if not all(checks.values()):
                failures.append("permission")

            # 2. Webhook down: the same session still proceeds normally.
            result = run("Synthetic alert webhook down", f"{PROMPT_TEXT}: fetch the probe page.",
                         webhook=f"http://127.0.0.1:{closed_port()}/alerts", logs=True)
            seen = {e["phase"] for e in AgentMock.events}
            # OpenCode's own CLI echoes the rejected URL on stderr; only the plugin's lines are ours.
            plugin_lines = [line for line in result.stderr.splitlines() if "opencode-intervention-alerts:" in line]
            checks = {
                "exit_zero": result.returncode == 0,
                "model_requested_webfetch": "model_requested_webfetch" in seen,
                "session_finished": "tool_result_seen" in seen and "ALERT_FIXTURE_DONE" in result.stdout,
                "no_alert": not Webhook.alerts,
                "logged_once": len(plugin_lines) == 1 and "not delivered" in plugin_lines[0],
                "no_leaks_in_plugin_logs": not any(leaks(line) for line in plugin_lines),
            }
            print(json.dumps({"case": "webhook_down", "exit": result.returncode,
                              "plugin_log": [line[-160:] for line in plugin_lines], "checks": checks}), flush=True)
            if not all(checks.values()):
                failures.append("webhook_down")

            # 3. Provider error: the session stops with an error and one error alert.
            result = run("Synthetic alert error proof", f"{FAIL_MARKER} {PROMPT_TEXT}")
            errors = [a for a in Webhook.alerts if a["body"].get("kind") == "error"]
            body = errors[0]["body"] if errors else {}
            checks = {
                "exactly_one_alert": len(Webhook.alerts) == 1 and len(errors) == 1,
                "fields": set(body) == FIELDS,
                "request_id_null": body.get("requestID", "missing") is None,
                "title": body.get("title") == "Synthetic alert error proof",
                "summary": str(body.get("summary", "")).startswith("stopped with"),
                "no_provider_message": "fixture rejects" not in json.dumps(body),
                "no_leaks": not any(leaks(a["raw"]) for a in Webhook.alerts),
            }
            print(json.dumps({"case": "error", "exit": result.returncode,
                              "summary": body.get("summary"), "checks": checks}), flush=True)
            if not all(checks.values()):
                failures.append("error")

            # 4. Rich ZeroClaw format: context and buttons from the real host APIs,
            # and the plugin's loopback callback listener answers. Headless `run`
            # rejects the permission at once, so the click itself is not proven here.
            options = config["plugins"][0]["options"]
            options["format"] = "zeroclaw-notify"
            result = run("Synthetic alert rich proof", f"{PROMPT_TEXT}: fetch the probe page.", logs=True)
            options["format"] = "json"
            rich = [a for a in Webhook.alerts if "text" in a["body"]]
            body = rich[0]["body"] if rich else {}
            text = body.get("text", "")
            callback = body.get("callback") or {}
            status = rich[0]["callback_status"] if rich else None
            plugin_lines = [line for line in result.stderr.splitlines() if "opencode-intervention-alerts:" in line]
            checks = {
                "exactly_one_alert": len(Webhook.alerts) == 1 and len(rich) == 1,
                "headline": text.startswith("🔐 OpenCode precisa de permissão"),
                "session_line": "Sessão: \"Synthetic alert rich proof\" (ses" in text,
                "request_line": "\nPedido: webfetch" in text,
                "context_from_host": "\nÚltimo pedido: " in text and PROMPT_TEXT in text,
                "buttons": [a.get("id") for a in body.get("actions", [])] == ["once", "always", "reject"],
                "callback_loopback": str(callback.get("url", "")).startswith("http://127.0.0.1:")
                                     and len(callback.get("token", "")) >= 32,
                "callback_listener_answers": status == 410,
                "host_apis_present": not any("unavailable" in line for line in plugin_lines),
                "no_secret_leaks": SECRET not in text and TOKEN not in json.dumps(body),
            }
            print(json.dumps({"case": "rich", "exit": result.returncode, "checks": checks}), flush=True)
            if not all(checks.values()):
                failures.append("rich")

            if failures:
                print("Fixture diagnostic:", result.stderr[-1500:].replace(str(temp), "[fixture]"))
                raise RuntimeError("Intervention alert E2E failed: " + ", ".join(failures))
            print(json.dumps({"passed": True}), flush=True)
    finally:
        for server in (model_server, webhook_server):
            server.shutdown()
            server.server_close()


if __name__ == "__main__":
    main()
