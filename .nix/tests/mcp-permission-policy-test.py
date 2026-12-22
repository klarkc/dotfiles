#!/usr/bin/env python3
"""Compliance tests for the MCP permission table of OpenCode agents.

The table below is the contract: reads and reversible writes run without a
prompt; operations that cannot be undone, and the Atlassian `executeWrite`
dispatcher (which mixes reversible and irreversible deferred tools), require
an `ask`. Any configuration drift from this table fails.
"""

import importlib.machinery
import importlib.util
import io
import json
import sys
import unittest
from contextlib import redirect_stdout
from pathlib import Path


ROOT = Path(__file__).resolve().parents[2]
CONFIG = Path(sys.argv[1]) if len(sys.argv) == 4 else ROOT / ".config/opencode/opencode.json"
SKILL = Path(sys.argv[2]) if len(sys.argv) == 4 else ROOT / ".agents/skills/atlassian-write-human-guidance/SKILL.md"
PROBE = Path(sys.argv[3]) if len(sys.argv) == 4 else ROOT / ".local/bin/atlassian-confluence-preflight"
loader = importlib.machinery.SourceFileLoader("atlassian_preflight", str(PROBE))
spec = importlib.util.spec_from_loader(loader.name, loader)
module = importlib.util.module_from_spec(spec)
loader.exec_module(module)

# The permission table (OpenCode). Reads are never listed: they inherit allow.
OPENCODE_ASK = {
    # Deferred Atlassian tools: merges, declines, permission replacement and
    # other irreversible operations share this dispatcher with reversible ones.
    "atlassian_executeWrite",
    "atlassian_executeDestructive",
    # Bitbucket MCP: a merged or declined PR cannot be reopened; a stopped
    # pipeline cannot be resumed.
    "bitbucket_mergePullRequest",
    "bitbucket_declinePullRequest",
    "bitbucket_stopPipeline",
}
OPENCODE_ALLOW = {
    # Reversible primary writes: edits keep history; issues can be edited back.
    "atlassian_createJiraIssue",
    "atlassian_editJiraIssue",
    "atlassian_transitionJiraIssue",
    "atlassian_addOrEditJiraIssueComment",
    "atlassian_addGraphContext",
    "atlassian_createConfluenceContent",
    "atlassian_updateConfluenceContent",
    # Bitbucket MCP reversible writes: each has an undo (edit, withdraw,
    # reopen, unresolve, overwrite the status by key).
    "bitbucket_createPullRequest",
    "bitbucket_updatePullRequest",
    "bitbucket_addPullRequestComment",
    "bitbucket_updatePullRequestComment",
    "bitbucket_resolvePullRequestComment",
    "bitbucket_reopenPullRequestComment",
    "bitbucket_approvePullRequest",
    "bitbucket_unapprovePullRequest",
    "bitbucket_requestPullRequestChanges",
    "bitbucket_withdrawPullRequestChangeRequest",
    "bitbucket_createPullRequestTask",
    "bitbucket_resolvePullRequestTask",
    "bitbucket_setCommitBuildStatus",
}

# The autonomous assistant (ZeroClaw drives OpenCode over ACP with this agent):
# every MCP write asks, so each one becomes an approval button for the human.
ASSISTANT_AGENT = "zeroclaw"
ASSISTANT_ASK = OPENCODE_ASK | OPENCODE_ALLOW


def effective(policy, tool):
    """The rule OpenCode applies to a tool: exact key first, then wildcards."""
    if tool in policy:
        return policy[tool]
    matches = [k for k in policy if k.endswith("*") and tool.startswith(k[:-1])]
    return policy[max(matches, key=len)] if matches else "allow"


def check_config(data):
    mcp = data["mcp"]
    assert "atlassian_token" not in mcp, "duplicate MCP integration"
    assert mcp["atlassian"] == {
        "type": "remote",
        "url": "https://mcp.atlassian.com/v2/mcp",
        "oauth": False,
        "headers": {"Authorization": "Basic {env:ATLASSIAN_MCP_BASIC_AUTH}"},
        "enabled": True,
    }, "unexpected auth integration or committed secret"
    scopes = [("global", data.get("permission") or {})]
    scopes += [(name, agent.get("permission") or {}) for name, agent in (data.get("agent") or {}).items()]
    assistant = (data.get("agent") or {}).get(ASSISTANT_AGENT)
    assert isinstance(assistant, dict), f"{ASSISTANT_AGENT} agent missing"
    assert "model" not in assistant, f"{ASSISTANT_AGENT} must follow the default model (llm-config)"
    for tool in ASSISTANT_ASK:
        assert (assistant.get("permission") or {}).get(tool) == "ask", f"{ASSISTANT_AGENT}: {tool} must be ask"
    for where, policy in scopes:
        assert isinstance(policy, dict), f"{where}: permission must be an object"
        if where == ASSISTANT_AGENT:
            continue
        for tool in OPENCODE_ASK:
            rule = effective(policy, tool) if where == "global" else policy.get(tool)
            assert rule in (("ask",) if where == "global" else (None, "ask", "deny")), f"{where}: {tool} must be ask"
        for tool in OPENCODE_ALLOW:
            rule = effective(policy, tool) if where == "global" else policy.get(tool, "allow")
            assert rule == "allow" or (where != "global" and rule == "deny"), f"{where}: {tool} must not prompt"
    assert effective(dict(scopes[0][1]), "atlassian_getConfluenceContent") == "allow", "reads must stay available"


class MockMcp:
    def __init__(self, read_authorized):
        self.read_authorized = read_authorized
        self.calls = []

    def initialize(self):
        self.calls.append("initialize")

    def rpc(self, method, params):
        assert method == "tools/list"
        return {"result": {"tools": [{"name": n} for n in [
            "atlassianUserInfo", "getAccessibleAtlassianResources",
            "getConfluenceContent", "createConfluenceContent", "updateConfluenceContent",
        ]]}}

    def tool(self, name, arguments):
        self.calls.append(name)
        if name == "atlassianUserInfo":
            return {"data": {"accountId": "fake-account"}}, False, 0
        if name == "getAccessibleAtlassianResources":
            return {"data": {"resources": [
                {"url": "https://example.atlassian.net", "cloudId": "synthetic-cloud"}
            ]}}, False, 0
        if name == "getConfluenceContent":
            assert arguments["cloudId"] == "synthetic-cloud"
            if self.read_authorized:
                return {"data": {"id": arguments["content_id"]}}, False, 0
            return {"error": True, "statusCode": 403,
                    "message": "Required scope not granted"}, True, 403
        raise AssertionError("unexpected tool")


class PolicyTests(unittest.TestCase):
    def test_permission_table(self):
        check_config(json.loads(CONFIG.read_text()))

    def test_drift_from_the_table_fails(self):
        data = json.loads(CONFIG.read_text())
        for tool in OPENCODE_ASK:
            for value in ("allow", None):
                copy = json.loads(json.dumps(data))
                if value is None:
                    del copy["permission"][tool]
                else:
                    copy["permission"][tool] = value
                with self.subTest(tool=tool, value=value), self.assertRaises(AssertionError):
                    check_config(copy)
        for tool in OPENCODE_ALLOW:
            copy = json.loads(json.dumps(data))
            copy["permission"][tool] = "ask"
            with self.subTest(tool=tool), self.assertRaises(AssertionError):
                check_config(copy)
        copy = json.loads(json.dumps(data))
        copy["permission"]["atlassian_*"] = "deny"
        with self.assertRaises(AssertionError):
            check_config(copy)
        copy = json.loads(json.dumps(data))
        copy["agent"]["build"]["permission"] = {"atlassian_executeDestructive": "allow"}
        with self.assertRaises(AssertionError):
            check_config(copy)
        for tool in ASSISTANT_ASK:
            copy = json.loads(json.dumps(data))
            copy["agent"][ASSISTANT_AGENT]["permission"][tool] = "allow"
            with self.subTest(assistant=tool), self.assertRaises(AssertionError):
                check_config(copy)
        copy = json.loads(json.dumps(data))
        copy["agent"][ASSISTANT_AGENT]["model"] = "claude-agent/opus"
        with self.assertRaises(AssertionError):
            check_config(copy)
        copy = json.loads(json.dumps(data))
        copy["mcp"]["atlassian_token"] = copy["mcp"]["atlassian"]
        with self.assertRaises(AssertionError):
            check_config(copy)

    def test_skill_documents_the_table(self):
        text = SKILL.read_text()
        self.assertTrue(text.startswith("---\nname: atlassian-write-human-guidance\n"))
        for phrase in (
            "atlassian_executeWrite", "atlassian_executeDestructive", "ask",
            "write:confluence:agent-interface", "snapshotToken", "HTTP 401/403",
            "getContentFormatGuide", "manual",
        ):
            self.assertIn(phrase, text)

    def test_tools_list_never_grants_write_or_bypasses_403(self):
        client = MockMcp(read_authorized=False)
        output = io.StringIO()
        with redirect_stdout(output):
            code = module.preflight("https://example.atlassian.net", "123", client)
        self.assertEqual(code, 3)
        self.assertIn("write_tools_advertised=true", output.getvalue())
        self.assertIn("scope_or_token_rejected_status_403", output.getvalue())
        self.assertTrue(set(client.calls) <= {
            "initialize", "atlassianUserInfo",
            "getAccessibleAtlassianResources", "getConfluenceContent",
        })

    def test_authorized_read_still_does_not_grant_write(self):
        client = MockMcp(read_authorized=True)
        output = io.StringIO()
        with redirect_stdout(output):
            code = module.preflight("https://example.atlassian.net", "123", client)
        self.assertEqual(code, 0)
        self.assertIn("write_permission=not_proven", output.getvalue())

    def test_probe_rejects_mutating_tool_calls(self):
        with self.assertRaises(module.PreflightError):
            module.OfficialMcp("dummy").tool("updateConfluenceContent", {})
        with self.assertRaises(module.PreflightError):
            module.OfficialMcp("dummy").tool("executeWrite", {})
        self.assertEqual(module.classify(409, {}), "version_conflict")
        self.assertEqual(module.classify(403, {"message": "Missing scope"}), "scope_or_token_rejected")


if __name__ == "__main__":
    unittest.main(argv=[sys.argv[0]], verbosity=2)
