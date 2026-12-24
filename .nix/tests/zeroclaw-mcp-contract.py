#!/usr/bin/env python3
"""ZeroClaw MCP contract: every MCP tool the template auto-approves exists, and
every tool of the configured servers is auto-approved (no stale names, no
missing ones such as a new OptMem tool asking on every call)."""
from __future__ import annotations

from pathlib import Path
import sys
import tomllib

ROOT = Path(__file__).resolve().parents[2]
TEMPLATE = ROOT / ".zeroclaw" / "config.toml"
sys.path.insert(0, str(ROOT / ".local/lib/optmem-bridge"))
sys.path.insert(0, str(ROOT / ".local/lib/opencode-sessions-mcp"))

import agent_mcp  # noqa: E402
import readonly_mcp  # noqa: E402
import server as sessions_mcp  # noqa: E402

TOOLS = {
    "optmem": [s["name"] for s in [*readonly_mcp.SCHEMAS, agent_mcp.SEARCH_SCHEMA, agent_mcp.LOOKUP_SCHEMA,
                                    agent_mcp.STORE_SCHEMA, agent_mcp.NAP_SCHEMA]],
    "opencode-sessions": [sessions_mcp.LIST_SCHEMA["name"], sessions_mcp.READ_SCHEMA["name"]],
}

config = tomllib.loads(TEMPLATE.read_text(encoding="utf-8"))
servers = {server["name"]: server for server in config["mcp"]["servers"]}
assert set(servers) == set(TOOLS), f"configured MCP servers changed: {sorted(servers)}"
assert config["mcp"]["enabled"] is True

bundled = {name for bundle in config["agents"]["default"]["mcp_bundles"]
           for name in config["mcp_bundles"][bundle]["servers"]}
assert bundled == set(servers), f"default agent must load every server, got {sorted(bundled)}"

approved = set()
for risk in config["risk_profiles"].values():
    approved |= {name for name in risk.get("auto_approve", []) if "__" in name}
expected = {f"{server}__{tool}" for server, tools in TOOLS.items() for tool in tools}
assert approved == expected, (
    f"stale auto_approve: {sorted(approved - expected)}; missing auto_approve: {sorted(expected - approved)}")
assert "optmem__optmem_nap" in approved

wake = config["mcp"]["session_context"]
assert wake["enabled"] is True and wake["required"] is True
assert (wake["server"], wake["tool"]) == ("optmem", "optmem_wake") and wake["tool"] in TOOLS["optmem"]
assert wake["max_bytes"] >= 20000, "the wake is ~15 kB and must arrive whole"

for server in servers.values():
    assert server["transport"] == "stdio"
    assert all(str(Path.home()) not in arg for arg in server["args"]), "template stays home-independent"
print("zeroclaw-mcp-contract: passed")
