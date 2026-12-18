#!/usr/bin/env python3
"""Offline real OpenCode 2.x CLI/MCP/OptMem round-trip.

The only model is a deterministic loopback fixture. The test initializes a
new synthetic store, uses two independent sessions, and never opens a live
memory root, authenticated provider, or operator desktop.
"""
from __future__ import annotations

import argparse
import hashlib
from http.server import ThreadingHTTPServer
import json
import os
from pathlib import Path
import shutil
import subprocess
import sys
import tempfile
import threading
import uuid

import agent_mcp as m
from test_zeroclaw_store_e2e import AgentMock


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--opencode", default=shutil.which("opencode"), type=Path)
    args = parser.parse_args()
    if args.opencode is None or not args.opencode.is_file():
        raise RuntimeError("OpenCode executable is required")
    w = m.w
    if hashlib.sha256(w.MEMO.read_bytes()).hexdigest() != w.MEMO_SHA256:
        raise RuntimeError("Pinned upstream memo differs")
    root = w.HERE / "synthetic-cases"
    root.mkdir(mode=0o700, exist_ok=True)
    os.umask(0o077)
    fixture = root / ("g4k-agent-v2-" + uuid.uuid4().hex)
    fixture.mkdir(mode=0o700)
    memory, sidecar = fixture / "memory", fixture / "sidecar"
    memory.mkdir(mode=0o700)
    try:
        with tempfile.TemporaryDirectory(prefix="optmem-v2-") as name:
            temp = Path(name)
            home = temp / "home"
            home.mkdir(mode=0o700)
            memo = home / w.MEMO.relative_to(Path.home())
            memo.parent.mkdir(mode=0o700, parents=True)
            shutil.copyfile(w.MEMO, memo)
            memo.chmod(0o600)
            for key in ("config", "data", "state", "cache", "workspace"):
                (temp / key).mkdir(mode=0o700)
            cfg = temp / "config" / "opencode.json"
            env = {
                "HOME": str(home),
                "PATH": os.environ["PATH"],
                "LANG": "C.UTF-8",
                "PYTHONDONTWRITEBYTECODE": "1",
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
            }
            subprocess.run(
                [sys.executable, "-B", str(memo), "init"],
                env={**env, "MEMORY_DIR": str(memory)},
                capture_output=True, check=True, timeout=15,
            )
            AgentMock.events = []
            AgentMock.search_first = True
            AgentMock.memory_key = "fixture.optmem.native"
            AgentMock.memory_text = "Synthetic OptMem integration uses one shared ledger"
            AgentMock.search_term = "Synthetic OptMem integration"
            server = ThreadingHTTPServer(("127.0.0.1", 0), AgentMock)
            thread = threading.Thread(target=server.serve_forever, daemon=True)
            thread.start()
            try:
                model = "optmem-fixture/g4i-local-mock"
                config = {
                    "$schema": "https://opencode.ai/config.json",
                    "model": model,
                    "small_model": model,
                    "update": "disable",
                    "providers": {
                        "optmem-fixture": {
                            "name": "Synthetic OptMem fixture",
                            "package": "@opencode/ai/providers/openai-compatible",
                            "settings": {
                                "baseURL": f"http://127.0.0.1:{server.server_address[1]}/v1",
                                "apiKey": AgentMock.expected_key,
                            },
                            "models": {
                                "g4i-local-mock": {
                                    "name": "Fixture",
                                    "capabilities": {
                                        "tools": True, "input": ["text"], "output": ["text"],
                                    },
                                    "limit": {"context": 32768, "output": 512},
                                },
                            },
                        },
                    },
                    "policies": [
                        {"action": "provider.use", "resource": "*", "effect": "deny"},
                        {"action": "provider.use", "resource": "optmem-fixture", "effect": "allow"},
                        {"action": "mcp.use", "resource": "*", "effect": "deny"},
                        {"action": "mcp.use", "resource": "optmem", "effect": "allow"},
                    ],
                    "mcp": {"servers": {"optmem": {
                        "type": "local", "codemode": False, "timeout": 30000,
                        "command": [
                            sys.executable, "-B", str(Path(m.__file__).resolve()),
                            "--harness", "opencode", "--memory-dir", str(memory),
                            "--sidecar", str(sidecar),
                        ],
                    }}},
                    "permissions": [{"action": "*", "resource": "*", "effect": "deny"}],
                    "agents": {"optmem_fixture": {
                        "description": "Synthetic memory proof only",
                        "mode": "primary",
                        "model": model,
                        "permissions": [
                            {"action": "*", "resource": "*", "effect": "deny"},
                            {"action": "optmem_optmem_search", "resource": "*", "effect": "allow"},
                            {"action": "optmem_optmem_store", "resource": "*", "effect": "allow"},
                        ],
                        "steps": 6,
                    }},
                    "default_agent": "optmem_fixture",
                    "experimental": {"subagent_depth": 0},
                }
                cfg.write_text(json.dumps(config) + "\n")
                for expected in ("STORED #0", "ALREADY_PRESENT #0"):
                    AgentMock.events.clear()
                    result = subprocess.run(
                        [str(args.opencode.resolve()), "run", "--standalone",
                         "--format", "json", "--agent", "optmem_fixture",
                         "-m", model, "--title", "Synthetic OptMem v2 E2E",
                         "Search for the synthetic memory, then store it using its existing key."],
                        cwd=temp / "workspace", env=env, capture_output=True, text=True,
                        timeout=60,
                    )
                    parts = []
                    for line in result.stdout.splitlines():
                        try:
                            event = json.loads(line)
                            if isinstance(event.get("part"), dict):
                                parts.append(event["part"])
                        except (ValueError, AttributeError):
                            continue
                    tool_parts = [p for p in parts if p.get("type") == "tool"]
                    output = json.dumps(tool_parts)
                    seen = {e["phase"] for e in AgentMock.events}
                    correct = (result.returncode == 0 and expected in output
                               and "model_requested_search" in seen
                               and "model_requested_tool" in seen
                               and any(e.get("matched_STORE") is True for e in AgentMock.events)
                               and all(e.get("expected_bearer_value") is True for e in AgentMock.events
                                       if e["phase"] == "authorization")
                               and "STORE_VERIFIED" in result.stdout
                               and w.log_count(memory) == 1)
                    print(json.dumps({"expected": expected, "exit": result.returncode,
                                      "model_phases": sorted(seen), "tool_events": len(tool_parts),
                                      "records": w.log_count(memory), "passed": correct}),
                          flush=True)
                    if not correct:
                        # The process has no real configuration or credentials.
                        # Keep diagnostics structural and never emit tool payloads.
                        print("Fixture diagnostic:", result.stderr[-1200:].replace(str(temp), "[fixture]"))
                        raise RuntimeError("Native OpenCode OptMem round-trip failed")

                # Upstream nap contract: a second fact makes block 0-1 due; the
                # store result hands the compression to the same session, which
                # settles it through optmem_nap before answering.
                log_before = (memory / "LOG.txt").read_bytes()
                AgentMock.nap_flow = {
                    "store": {"memory_key": "fixture.optmem.nap",
                              "text": "Synthetic sessions settle their own compressions"},
                    "block": "0-1",
                    "line": "Synthetic OptMem fixture: one shared ledger; sessions settle compressions",
                }
                config["agents"]["optmem_fixture"]["permissions"].append(
                    {"action": "optmem_optmem_nap", "resource": "*", "effect": "allow"})
                cfg.write_text(json.dumps(config) + "\n")
                AgentMock.events.clear()
                result = subprocess.run(
                    [str(args.opencode.resolve()), "run", "--standalone",
                     "--format", "json", "--agent", "optmem_fixture",
                     "-m", model, "--title", "Synthetic OptMem nap proof",
                     "Store the synthetic fact and settle any compression it asks for."],
                    cwd=temp / "workspace", env=env, capture_output=True, text=True, timeout=90,
                )
                AgentMock.nap_flow = None
                seen = {e["phase"] for e in AgentMock.events}
                pending = subprocess.run(
                    [sys.executable, "-B", str(memo), "nap"], env={**env, "MEMORY_DIR": str(memory)},
                    capture_output=True, text=True, timeout=15).stdout.strip()
                correct = (result.returncode == 0 and "NAP_VERIFIED" in result.stdout
                           and {"model_requested_tool", "model_requested_nap"} <= seen
                           and w.log_count(memory) == 2
                           and (memory / "LOG.txt").read_bytes().startswith(log_before)
                           and pending == "Nothing left to compress.")
                print(json.dumps({"nap_flow": True, "exit": result.returncode, "model_phases": sorted(seen),
                                  "records": w.log_count(memory), "pending": pending == "Nothing left to compress.",
                                  "passed": correct}), flush=True)
                if not correct:
                    print("Fixture diagnostic:", result.stderr[-1200:].replace(str(temp), "[fixture]"))
                    raise RuntimeError("Native OpenCode OptMem nap round-trip failed")

                # Test the actual v2 plugin hook and the real MCP adapter, without
                # any model tool choice. The existing fixture contains two facts.
                config["agents"]["optmem_fixture"]["permissions"] = [
                    {"action": "*", "resource": "*", "effect": "deny"},
                ]
                plugin = Path(__file__).resolve().parent / "opencode-wake-plugin"
                command = config["mcp"]["servers"]["optmem"]["command"]
                config["plugins"] = [{"package": str(plugin), "options": {"command": command}}]
                probe = "Primary wake proof marker: respond without using tools."
                for fail in (False, True):
                    # Fail open: a broken wake still dispatches, with an explicit UNAVAILABLE
                    # marker in the system context instead of the memory.
                    AgentMock.wake_probe = (probe, "OptMem historical context UNAVAILABLE" if fail
                                            else AgentMock.memory_text)
                    if fail:
                        config["plugins"][0]["options"]["command"] = ["/bin/false"]
                    cfg.write_text(json.dumps(config) + "\n")
                    AgentMock.events.clear()
                    result = subprocess.run(
                        [str(args.opencode.resolve()), "run", "--standalone",
                         "--format", "json", "--agent", "optmem_fixture",
                         "-m", model, "--title", "Synthetic wake hook proof", probe],
                        cwd=temp / "workspace", env=env, capture_output=True,
                        text=True, timeout=60,
                    )
                    probes = [e for e in AgentMock.events if e["phase"] == "wake_probe"]
                    seen = {e["phase"] for e in AgentMock.events}
                    correct = (result.returncode == 0 and bool(probes)
                               and all(e["system_has_memory"] and not e["history_has_memory"] for e in probes)
                               and "model_requested_search" not in seen
                               and "model_requested_tool" not in seen
                               and w.log_count(memory) == 2)
                    if fail:
                        correct = correct and AgentMock.memory_text not in result.stdout
                    print(json.dumps({"wake_failure_fixture": fail, "exit": result.returncode,
                                      "primary_requests": len(probes), "probe_results": probes,
                                      "passed": correct}), flush=True)
                    if not correct:
                        print("Fixture diagnostic:", result.stderr[-1500:].replace(str(temp), "[fixture]"))
                        raise RuntimeError("Native OpenCode wake hook proof failed")
                AgentMock.wake_probe = None
            finally:
                server.shutdown()
                server.server_close()
                thread.join(timeout=3)
    finally:
        shutil.rmtree(fixture)


if __name__ == "__main__":
    main()
