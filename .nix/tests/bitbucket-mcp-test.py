#!/usr/bin/env python3
"""Offline unit tests for .local/bin/bitbucket-mcp with a mocked HTTP layer.

Usage: python3 -B bitbucket-mcp-test.py PATH/TO/bitbucket-mcp
Covers every tool: argument validation, request method/path/body and the
read-back of mutations. No network, no real credentials.
"""

from __future__ import annotations

import base64
import importlib.machinery
import importlib.util
import json
import os
import sys
import urllib.parse
from pathlib import Path

SCRIPT = Path(sys.argv[1] if len(sys.argv) > 1 else
              Path(__file__).resolve().parents[2] / ".local/bin/bitbucket-mcp")
loader = importlib.machinery.SourceFileLoader("bitbucket_mcp", str(SCRIPT))
spec = importlib.util.spec_from_loader("bitbucket_mcp", loader)
bb = importlib.util.module_from_spec(spec)
loader.exec_module(bb)

FAKE_TOKEN = "fake-token-for-tests"
os.environ.update({
    "ATLASSIAN_USER_EMAIL": "user@example.com",
    "BITBUCKET_MCP_TOKEN": FAKE_TOKEN,
    "BITBUCKET_WORKSPACE": "workspace-example",
    "BITBUCKET_REPOSITORY": "repo-example",
})
os.environ.pop("BITBUCKET_READ_TOKEN", None)

REPO = "/2.0/repositories/workspace-example/repo-example"
HEAD = "abcdef123456"
UUID = "{12345678-1234-1234-1234-1234567890ab}"
UUID_Q = urllib.parse.quote(UUID, safe="")
PR = {"id": 7, "title": "t", "state": "OPEN", "draft": False,
      "source": {"branch": {"name": "feature/x"}, "commit": {"hash": HEAD}},
      "destination": {"branch": {"name": "main"}, "commit": {"hash": "0123456789ab"}},
      "participants": [{"user": {"display_name": "Example"}, "role": "REVIEWER",
                        "approved": True, "state": "approved"}],
      "links": {"html": {"href": "https://bitbucket.example.com/pr/7"}},
      "description": "secret-ish long text"}


class Mock:
    def __init__(self, routes):
        self.routes = routes  # {(METHOD, path): (status, body)}
        self.calls = []

    def __call__(self, method, url, body, headers):
        parts = urllib.parse.urlsplit(url)
        assert parts.scheme == "https" and parts.netloc == "api.bitbucket.org", url
        expected = base64.b64encode(f"user@example.com:{FAKE_TOKEN}".encode()).decode()
        assert headers["Authorization"] == f"Basic {expected}"
        if body is not None:
            assert headers["Content-Type"] == "application/json"
        self.calls.append((method, parts.path, dict(urllib.parse.parse_qsl(parts.query)),
                           json.loads(body) if body is not None else None))
        key = (method, parts.path)
        if key not in self.routes:
            return 404, json.dumps({"error": {"message": f"no mock for {key}"}})
        status, payload = self.routes[key]
        return status, payload if isinstance(payload, str) else json.dumps(payload)


def run(tool, args, routes):
    mock = Mock(routes)
    bb.TRANSPORT = mock
    result = bb.handle_tool(tool, args)
    text = result["content"][0]["text"]
    try:
        data = json.loads(text)
    except ValueError:
        data = text
    return result, data, mock.calls


def ok(tool, args, routes, expected_calls):
    result, data, calls = run(tool, args, routes)
    assert result["isError"] is False, (tool, data)
    got = [(m, p, b) for m, p, _, b in calls]
    assert got == expected_calls, (tool, got)
    assert FAKE_TOKEN not in json.dumps(result)
    return data, calls


def rejected(tool, args, routes=None):
    result, data, calls = run(tool, args, routes or {})
    assert result["isError"] is True, (tool, args, data)
    return data, calls


TESTED = set()


def covers(name):
    TESTED.add(name)


# --- reads ---------------------------------------------------------------
covers("listPullRequests")
data, calls = ok("listPullRequests", {"state": "MERGED", "pagelen": 2},
                 {("GET", f"{REPO}/pullrequests"): (200, {"values": [PR]})},
                 [("GET", f"{REPO}/pullrequests", None)])
assert calls[0][2]["state"] == "MERGED" and calls[0][2]["pagelen"] == "2"
assert calls[0][2]["fields"] == bb.PR_LIST_FIELDS and "description" not in calls[0][2]["fields"]
assert data["values"][0]["source"] == {"branch": "feature/x", "commit": HEAD}
assert "description" not in data["values"][0] and "links" not in data["values"][0]
assert data["values"][0]["url"] == "https://bitbucket.example.com/pr/7"

# Multi-page list: nextPage comes from Bitbucket's next URL and page is forwarded.
LONG = "d" * 300_000
pages = {
    1: {"page": 1, "pagelen": 2, "size": 5, "values": [{**PR, "id": 1, "description": LONG,
        "summary": {"raw": LONG, "html": LONG}}, {**PR, "id": 2}],
        "next": f"https://api.bitbucket.org{REPO}/pullrequests?pagelen=2&page=2"},
    2: {"page": 2, "pagelen": 2, "size": 5, "values": [{**PR, "id": 3}, {**PR, "id": 4}],
        "next": f"https://api.bitbucket.org{REPO}/pullrequests?pagelen=2&page=3"},
    3: {"page": 3, "pagelen": 2, "size": 5, "values": [{**PR, "id": 5}]},
}
seen, page = [], 1
while page:
    result, data, calls = run("listPullRequests", {"pagelen": 2, "page": page, "includeDescription": True},
                              {("GET", f"{REPO}/pullrequests"): (200, pages[page])})
    assert result["isError"] is False and isinstance(data, dict), data
    assert calls[0][2]["page"] == str(page) and calls[0][2]["fields"].endswith(",values.description")
    assert len(result["content"][0]["text"]) <= bb.MAX_TEXT
    assert all("summary" not in v for v in data["values"])
    seen += [v["id"] for v in data["values"]]
    page = data["nextPage"]
assert seen == [1, 2, 3, 4, 5], seen
_, data, _ = run("listPullRequests", {"page": 1, "includeDescription": True},
                 {("GET", f"{REPO}/pullrequests"): (200, pages[1])})
assert data["values"][0]["description"].startswith("d" * bb.DESCRIPTION_LIMIT)
assert len(data["values"][0]["description"]) < bb.DESCRIPTION_LIMIT + 100

# A page whose clipped values still exceed the budget drops trailing values, stays valid JSON.
big = {"page": 1, "pagelen": 50, "values": [{**PR, "id": i, "title": "t" * 5000, "description": LONG}
                                            for i in range(1, 51)],
       "next": f"https://api.bitbucket.org{REPO}/pullrequests?page=2"}
result, data, _ = run("listPullRequests", {"pagelen": 50, "includeDescription": True},
                      {("GET", f"{REPO}/pullrequests"): (200, big)})
assert result["isError"] is False and isinstance(data, dict)
assert data["truncated"] is True and data["omittedValues"] > 0 and data["nextPage"] == 2
assert len(data["values"]) + data["omittedValues"] == 50
assert len(result["content"][0]["text"]) <= bb.MAX_TEXT
rejected("listPullRequests", {}, {("GET", f"{REPO}/pullrequests"): (200, {"values": [{"id": True}]})})
rejected("listPullRequests", {}, {("GET", f"{REPO}/pullrequests"): (200, '{"values": [')})
rejected("listPullRequests", {"includeDescription": "yes"})
rejected("listPullRequests", {"state": "open"})
rejected("listPullRequests", {"pagelen": 51})
rejected("listPullRequests", {"page": True})
rejected("listPullRequests", {"workspaceId": "../evil"})
rejected("listPullRequests", {"repoId": "a/b"})
rejected("listPullRequests", {"url": "https://evil.example.com"})
data, calls = ok("listPullRequests", {"workspaceId": "other-ws", "repoId": "other.repo"},
                 {("GET", "/2.0/repositories/other-ws/other.repo/pullrequests"): (200, {"values": []})},
                 [("GET", "/2.0/repositories/other-ws/other.repo/pullrequests", None)])

covers("getPullRequest")
data, _ = ok("getPullRequest", {"prId": 7},
             {("GET", f"{REPO}/pullrequests/7"): (200, {**PR, "description": LONG,
                                                        "summary": {"raw": LONG, "html": LONG}})},
             [("GET", f"{REPO}/pullrequests/7", None)])
assert data["participants"][0]["name"] == "Example" and data["source"]["commit"] == HEAD
assert data["description"].startswith("d" * 100) and "summary" not in data
data, _ = ok("getPullRequest", {"prId": 7, "includeDescription": False},
             {("GET", f"{REPO}/pullrequests/7"): (200, PR)}, [("GET", f"{REPO}/pullrequests/7", None)])
assert "description" not in data
for bad in (0, -1, "7", True, 1.5):
    rejected("getPullRequest", {"prId": bad})
rejected("getPullRequest", {})

covers("getPullRequestDiff")
data, _ = ok("getPullRequestDiff", {"prId": 7},
             {("GET", f"{REPO}/pullrequests/7/diff"): (200, "diff --git a/x b/x\n")},
             [("GET", f"{REPO}/pullrequests/7/diff", None)])
assert data.startswith("diff --git")
data, _ = ok("getPullRequestDiff", {"prId": 7},
             {("GET", f"{REPO}/pullrequests/7/diff"): (200, "+" * (bb.MAX_TEXT + 10))},
             [("GET", f"{REPO}/pullrequests/7/diff", None)])
assert data["truncated"] is True and data["totalCharacters"] == bb.MAX_TEXT + 10

covers("listPullRequestComments")
data, _ = ok("listPullRequestComments", {"prId": 7, "page": 2},
             {("GET", f"{REPO}/pullrequests/7/comments"): (200, {"values": [{
                 "id": 3, "type": "pullrequest_comment", "content": {"raw": "c" * 9000, "html": "<p>", "markup": "md"},
                 "user": {"display_name": "Example", "uuid": UUID, "links": {}},
                 "links": {"html": {"href": "https://bitbucket.example.com/c/3"}}}],
                 "next": "https://api.bitbucket.org/x?page=3"})},
             [("GET", f"{REPO}/pullrequests/7/comments", None)])
c = data["values"][0]
assert data["nextPage"] == 3 and c["user"] == "Example" and c["url"].endswith("/c/3")
assert c["content"].startswith("c" * bb.FIELD_LIMIT) and len(c["content"]) < bb.FIELD_LIMIT + 100
assert "type" not in c and "links" not in c

covers("listPullRequestTasks")
ok("listPullRequestTasks", {"prId": 7},
   {("GET", f"{REPO}/pullrequests/7/tasks"): (200, {"values": []})},
   [("GET", f"{REPO}/pullrequests/7/tasks", None)])

covers("listCommitStatuses")
ok("listCommitStatuses", {"commit": HEAD},
   {("GET", f"{REPO}/commit/{HEAD}/statuses"): (200, {"values": []})},
   [("GET", f"{REPO}/commit/{HEAD}/statuses", None)])
for bad in ("HEAD", "main", "ABCDEF123456", "abc", "a" * 41, "../" + HEAD):
    rejected("listCommitStatuses", {"commit": bad})

covers("listPipelines")
_, calls = ok("listPipelines", {"pagelen": 5}, {("GET", f"{REPO}/pipelines"): (200, {"values": []})},
              [("GET", f"{REPO}/pipelines", None)])
assert calls[0][2] == {"pagelen": "5", "sort": "-created_on"}

covers("getPipeline")
ok("getPipeline", {"pipelineUuid": UUID[1:-1].upper()},
   {("GET", f"{REPO}/pipelines/{UUID_Q}"): (200, {"uuid": UUID})},
   [("GET", f"{REPO}/pipelines/{UUID_Q}", None)])
rejected("getPipeline", {"pipelineUuid": "123"})

# --- reversible writes ----------------------------------------------------
covers("createPullRequest")
data, _ = ok("createPullRequest", {
    "title": "Add x", "sourceBranch": "feature/x", "destinationBranch": "main",
    "description": "body\nlines", "closeSourceBranch": True, "draft": True, "reviewers": [UUID],
}, {("POST", f"{REPO}/pullrequests"): (201, {"id": 8}),
    ("GET", f"{REPO}/pullrequests/8"): (200, {**PR, "id": 8})},
    [("POST", f"{REPO}/pullrequests", {
        "title": "Add x", "source": {"branch": {"name": "feature/x"}},
        "destination": {"branch": {"name": "main"}}, "description": "body\nlines",
        "close_source_branch": True, "draft": True, "reviewers": [{"uuid": UUID}]}),
     ("GET", f"{REPO}/pullrequests/8", None)])
assert data["created"] and data["pullRequest"]["id"] == 8 and "description" not in data["pullRequest"]
for bad in ({"title": "x"}, {"title": "", "sourceBranch": "a"}, {"title": "a\nb", "sourceBranch": "a"},
            {"title": "x", "sourceBranch": "../x"}, {"title": "x", "sourceBranch": "-x"},
            {"title": "x", "sourceBranch": "a b"}, {"title": "x", "sourceBranch": "a", "reviewers": ["bob"]},
            {"title": "x", "sourceBranch": "a", "draft": "yes"}):
    rejected("createPullRequest", bad)
data, calls = rejected("createPullRequest", {"title": "x", "sourceBranch": "a"},
                       {("POST", f"{REPO}/pullrequests"): (400, {"error": {"message": "branch not found"}})})
assert "HTTP 400: branch not found" in data and len(calls) == 1

covers("updatePullRequest")
data, _ = ok("updatePullRequest", {"prId": 7, "title": "New", "description": "", "draft": False},
             {("PUT", f"{REPO}/pullrequests/7"): (200, PR),
              ("GET", f"{REPO}/pullrequests/7"): (200, {**PR, "title": "New"})},
             [("PUT", f"{REPO}/pullrequests/7", {"title": "New", "description": "", "draft": False}),
              ("GET", f"{REPO}/pullrequests/7", None)])
assert data["pullRequest"]["title"] == "New"
rejected("updatePullRequest", {"prId": 7})

covers("addPullRequestComment")
data, _ = ok("addPullRequestComment", {"prId": 7, "content": "nit", "path": "src/a.py", "line": 12},
             {("POST", f"{REPO}/pullrequests/7/comments"): (201, {"id": 99}),
              ("GET", f"{REPO}/pullrequests/7/comments/99"): (200, {"id": 99, "inline": {"to": 12}})},
             [("POST", f"{REPO}/pullrequests/7/comments",
               {"content": {"raw": "nit"}, "inline": {"path": "src/a.py", "to": 12}}),
              ("GET", f"{REPO}/pullrequests/7/comments/99", None)])
assert data["comment"]["id"] == 99
ok("addPullRequestComment", {"prId": 7, "content": "old", "path": "a", "line": 3, "side": "from", "parentId": 5},
   {("POST", f"{REPO}/pullrequests/7/comments"): (201, {"id": 100}),
    ("GET", f"{REPO}/pullrequests/7/comments/100"): (200, {"id": 100})},
   [("POST", f"{REPO}/pullrequests/7/comments",
     {"content": {"raw": "old"}, "inline": {"path": "a", "from": 3}, "parent": {"id": 5}}),
    ("GET", f"{REPO}/pullrequests/7/comments/100", None)])
for bad in ({"prId": 7, "content": ""}, {"prId": 7, "content": "x", "path": "a"},
            {"prId": 7, "content": "x", "line": 1}, {"prId": 7, "content": "x", "path": "/etc/passwd", "line": 1},
            {"prId": 7, "content": "x", "path": "../a", "line": 1}, {"prId": 7, "content": "x", "side": "to"},
            {"prId": 7, "content": "x\x00"}, {"prId": 7, "content": "x" * (bb.MAX_BODY + 1)}):
    rejected("addPullRequestComment", bad)

covers("updatePullRequestComment")
ok("updatePullRequestComment", {"prId": 7, "commentId": 99, "content": "fixed"},
   {("PUT", f"{REPO}/pullrequests/7/comments/99"): (200, {"id": 99}),
    ("GET", f"{REPO}/pullrequests/7/comments/99"): (200, {"id": 99, "content": {"raw": "fixed"}})},
   [("PUT", f"{REPO}/pullrequests/7/comments/99", {"content": {"raw": "fixed"}}),
    ("GET", f"{REPO}/pullrequests/7/comments/99", None)])

covers("resolvePullRequestComment")
data, _ = ok("resolvePullRequestComment", {"prId": 7, "commentId": 99},
             {("POST", f"{REPO}/pullrequests/7/comments/99/resolve"): (200, {}),
              ("GET", f"{REPO}/pullrequests/7/comments/99"): (200, {"id": 99, "resolution": {"type": "resolved"}})},
             [("POST", f"{REPO}/pullrequests/7/comments/99/resolve", None),
              ("GET", f"{REPO}/pullrequests/7/comments/99", None)])
assert data["resolved"] is True

covers("reopenPullRequestComment")
data, _ = ok("reopenPullRequestComment", {"prId": 7, "commentId": 99},
             {("DELETE", f"{REPO}/pullrequests/7/comments/99/resolve"): (204, ""),
              ("GET", f"{REPO}/pullrequests/7/comments/99"): (200, {"id": 99})},
             [("DELETE", f"{REPO}/pullrequests/7/comments/99/resolve", None),
              ("GET", f"{REPO}/pullrequests/7/comments/99", None)])
assert data["resolved"] is False

for tool, method, suffix in (("approvePullRequest", "POST", "approve"),
                             ("unapprovePullRequest", "DELETE", "approve"),
                             ("requestPullRequestChanges", "POST", "request-changes"),
                             ("withdrawPullRequestChangeRequest", "DELETE", "request-changes")):
    covers(tool)
    data, _ = ok(tool, {"prId": 7}, {(method, f"{REPO}/pullrequests/7/{suffix}"): (200, {}),
                                     ("GET", f"{REPO}/pullrequests/7"): (200, PR)},
                 [(method, f"{REPO}/pullrequests/7/{suffix}", None), ("GET", f"{REPO}/pullrequests/7", None)])
    assert data["pullRequest"]["participants"][0]["approved"] is True
    rejected(tool, {"prId": 7, "content": "x"})

covers("createPullRequestTask")
ok("createPullRequestTask", {"prId": 7, "content": "do it", "commentId": 99},
   {("POST", f"{REPO}/pullrequests/7/tasks"): (201, {"id": 3}),
    ("GET", f"{REPO}/pullrequests/7/tasks/3"): (200, {"id": 3, "state": "UNRESOLVED"})},
   [("POST", f"{REPO}/pullrequests/7/tasks", {"content": {"raw": "do it"}, "comment": {"id": 99}}),
    ("GET", f"{REPO}/pullrequests/7/tasks/3", None)])

covers("resolvePullRequestTask")
data, _ = ok("resolvePullRequestTask", {"prId": 7, "taskId": 3},
             {("PUT", f"{REPO}/pullrequests/7/tasks/3"): (200, {}),
              ("GET", f"{REPO}/pullrequests/7/tasks/3"): (200, {"id": 3, "state": "RESOLVED"})},
             [("PUT", f"{REPO}/pullrequests/7/tasks/3", {"state": "RESOLVED"}),
              ("GET", f"{REPO}/pullrequests/7/tasks/3", None)])
assert data["state"] == "RESOLVED"
ok("resolvePullRequestTask", {"prId": 7, "taskId": 3, "resolved": False},
   {("PUT", f"{REPO}/pullrequests/7/tasks/3"): (200, {}),
    ("GET", f"{REPO}/pullrequests/7/tasks/3"): (200, {"id": 3, "state": "UNRESOLVED"})},
   [("PUT", f"{REPO}/pullrequests/7/tasks/3", {"state": "UNRESOLVED"}),
    ("GET", f"{REPO}/pullrequests/7/tasks/3", None)])

covers("setCommitBuildStatus")
base = f"{REPO}/commit/{HEAD}/statuses/build"
data, _ = ok("setCommitBuildStatus", {"commit": HEAD, "key": "ci-local", "state": "SUCCESSFUL",
                                      "url": "https://ci.example.com/run/1", "name": "CI", "refname": "feature/x"},
             {("POST", base): (201, {}),
              ("GET", f"{base}/ci-local"): (200, {"key": "ci-local", "state": "SUCCESSFUL"})},
             [("POST", base, {"key": "ci-local", "state": "SUCCESSFUL", "url": "https://ci.example.com/run/1",
                              "name": "CI", "refname": "feature/x"}),
              ("GET", f"{base}/ci-local", None)])
assert data["state"] == "SUCCESSFUL"
for bad in ({"state": "PASSED"}, {"url": "http://ci.example.com"}, {"url": "https://u:p@ci.example.com"},
            {"url": "javascript:alert(1)"}, {"key": "a/b"}, {"key": ""}, {"commit": "main"},
            {"description": "x" * 256}):
    rejected("setCommitBuildStatus", {"commit": HEAD, "key": "k", "state": "FAILED",
                                      "url": "https://ci.example.com", **bad})

# --- irreversible ---------------------------------------------------------
covers("mergePullRequest")
merged = {**PR, "state": "MERGED", "merge_commit": {"hash": "fedcba987654"}}
data, _ = ok("mergePullRequest", {"prId": 7, "expectedSourceCommit": HEAD + "7890abcd",
                                  "mergeStrategy": "squash", "message": "m", "closeSourceBranch": True},
             {("GET", f"{REPO}/pullrequests/7"): (200, PR), ("POST", f"{REPO}/pullrequests/7/merge"): (200, merged)},
             [("GET", f"{REPO}/pullrequests/7", None),
              ("POST", f"{REPO}/pullrequests/7/merge",
               {"merge_strategy": "squash", "message": "m", "close_source_branch": True}),
              ("GET", f"{REPO}/pullrequests/7", None)])
# Head moved: refused, no POST.
data, calls = rejected("mergePullRequest", {"prId": 7, "expectedSourceCommit": "111111111111"},
                       {("GET", f"{REPO}/pullrequests/7"): (200, PR)})
assert "moved" in data and [c[0] for c in calls] == ["GET"]
data, calls = rejected("mergePullRequest", {"prId": 7, "expectedSourceCommit": HEAD},
                       {("GET", f"{REPO}/pullrequests/7"): (200, {**PR, "state": "DECLINED"})})
assert [c[0] for c in calls] == ["GET"]
data, calls = rejected("mergePullRequest", {"prId": 7, "expectedSourceCommit": HEAD},
                       {("GET", f"{REPO}/pullrequests/7"): (200, {**PR, "source": {"commit": {"hash": "abc"}}})})
assert [c[0] for c in calls] == ["GET"]
for bad in ({"prId": 7}, {"prId": 7, "expectedSourceCommit": "HEAD"},
            {"prId": 7, "expectedSourceCommit": HEAD, "mergeStrategy": "octopus"}):
    _, calls = rejected("mergePullRequest", bad)
    assert calls == []
data, _ = ok("mergePullRequest", {"prId": 7, "expectedSourceCommit": HEAD},
             {("GET", f"{REPO}/pullrequests/7"): (200, PR), ("POST", f"{REPO}/pullrequests/7/merge"): (202, "")},
             [("GET", f"{REPO}/pullrequests/7", None), ("POST", f"{REPO}/pullrequests/7/merge", {}),
              ("GET", f"{REPO}/pullrequests/7", None)])
assert data["merge"] == "pending"

covers("declinePullRequest")
data, _ = ok("declinePullRequest", {"prId": 7},
             {("GET", f"{REPO}/pullrequests/7"): (200, PR), ("POST", f"{REPO}/pullrequests/7/decline"): (200, {})},
             [("GET", f"{REPO}/pullrequests/7", None), ("POST", f"{REPO}/pullrequests/7/decline", None),
              ("GET", f"{REPO}/pullrequests/7", None)])
_, calls = rejected("declinePullRequest", {"prId": 7},
                    {("GET", f"{REPO}/pullrequests/7"): (200, {**PR, "state": "MERGED"})})
assert [c[0] for c in calls] == ["GET"]

covers("stopPipeline")
data, _ = ok("stopPipeline", {"pipelineUuid": UUID},
             {("POST", f"{REPO}/pipelines/{UUID_Q}/stopPipeline"): (204, ""),
              ("GET", f"{REPO}/pipelines/{UUID_Q}"): (200, {"build_number": 4, "state": {"name": "COMPLETED"}})},
             [("POST", f"{REPO}/pipelines/{UUID_Q}/stopPipeline", None),
              ("GET", f"{REPO}/pipelines/{UUID_Q}", None)])
assert data["state"]["name"] == "COMPLETED"
for bad in ("", "{x}", "12345678-1234-1234-1234-1234567890ab/../x", 5):
    _, calls = rejected("stopPipeline", {"pipelineUuid": bad})
    assert calls == []

# --- cross-cutting --------------------------------------------------------
assert TESTED == set(bb.SPEC), sorted(set(bb.SPEC) - TESTED)
assert {t["name"] for t in bb.TOOLS} == set(bb.SPEC)
assert all(t["inputSchema"]["additionalProperties"] is False for t in bb.TOOLS)
assert {n for n, r in bb.RISK.items() if r == "irreversible"} == {
    "mergePullRequest", "declinePullRequest", "stopPipeline"}
# Errors never echo credentials; transport errors are categorised.
rejected("getPullRequest", {"prId": 7}, {("GET", f"{REPO}/pullrequests/7"): (401, "Unauthorized")})
os.environ.pop("BITBUCKET_MCP_TOKEN")
os.environ["BITBUCKET_READ_TOKEN"] = FAKE_TOKEN
ok("getPullRequest", {"prId": 7}, {("GET", f"{REPO}/pullrequests/7"): (200, PR)},
   [("GET", f"{REPO}/pullrequests/7", None)])
os.environ.pop("BITBUCKET_READ_TOKEN")
data, calls = rejected("getPullRequest", {"prId": 7})
assert "credentials unavailable" in data and calls == []
# JSON-RPC surface.
resp = bb.dispatch({"jsonrpc": "2.0", "id": 1, "method": "tools/call", "params": {"name": "deleteBranch"}})
assert resp["error"]["code"] == -32601
assert bb.dispatch({"jsonrpc": "2.0", "id": 2, "method": "initialize"})["result"]["serverInfo"]["name"] == "bitbucket-mcp"
print(f"bitbucket-mcp-test: PASS ({len(TESTED)} tools)")
