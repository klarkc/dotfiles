---
name: atlassian-write-human-guidance
description: Use for requests to create, update, review, or draft writes to Atlassian Confluence, Jira, or Bitbucket. Applies the OpenCode MCP permission table, the safe update procedure for Confluence pages, and copy-paste-ready manual guidance when a write is refused or a scope is missing.
---

# Atlassian writes: permissions, procedure and manual fallback

This skill is discovered by OpenCode from `~/.agents/skills/atlassian-write-human-guidance/SKILL.md`. It is the canonical tracked definition in the public dotfiles repository. Do not create a duplicate MCP, substitute another Atlassian identity, or change authentication methods to evade a denial.

## Permission table

Enforced in `.config/opencode/opencode.json` and by `.nix/tests/mcp-permission-policy-test.py`:

| Operation                                                                                                                                                                                  | OpenCode                                                                        |
| ------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------ | ------------------------------------------------------------------------------- |
| Reads and searches                                                                                                                                                                         | allow                                                                           |
| Reversible primary writes: `createJiraIssue`, `editJiraIssue`, `transitionJiraIssue`, `addOrEditJiraIssueComment`, `addGraphContext`, `createConfluenceContent`, `updateConfluenceContent` | allow                                                                           |
| `atlassian_executeWrite` (deferred writes; mixes reversible and irreversible ones such as PR merge or decline)                                                                             | ask                                                                             |
| `atlassian_executeDestructive` (cannot be undone)                                                                                                                                          | ask                                                                             |
| Bitbucket pull requests                                                                                                                                                                    | through the dedicated Bitbucket MCP, one tool per action; merge and decline ask |

Headless `opencode run` rejects every `ask`. Never work around an `ask` or a refusal.

## Identity and scopes

The `atlassian` MCP uses the existing API-token identity: Basic authentication is derived at runtime in the tracked `.profile` from `ATLASSIAN_USER_EMAIL` and `ATLASSIAN_MCP_TOKEN`; the private `.profile_override` holds values only. The token belongs to the **Atlassian MCP** app and needs the `agent-interface` scopes of each app used, for example `read:confluence:agent-interface`, `write:confluence:agent-interface` and `search:confluence:agent-interface`. Bitbucket scopes stay out of this token: pull requests go through the Bitbucket MCP. A tool appearing in `tools/list` does not prove authorization; an HTTP 401/403 or a scope error means stop and report the missing scope or admin permission, without revealing identifiers or tokens. The token is scoped to the MCP's `agent-interface` APIs, so a site REST call with it (for example `/wiki/api/v2/...` with Basic auth) returns HTTP 401 by design; that is expected, not a fault to work around.

## Confluence update procedure

- No disposable-page proof is required: the procedure below is the safeguard. The first real write reveals a missing scope as HTTP 403, which changes nothing; then use the manual fallback.
- Use only the official `atlassian` MCP, for reads as well as writes: never call the REST API, scripts, a browser or another connector, even to read. Identify the `cloudId`, space and target URL from authorized reads; never choose a target from its title alone.
- Inspect space instructions and call `getContentFormatGuide` before authoring. For existing pages, read `getConfluenceContent` with `detail=full` and `content_format=html`; preserve macros, links and surrounding HTML.
- Capture the returned `snapshotToken`, version and body. Make the smallest necessary change with a version message; preview with `dryRun=true` when supported.
- For an update, pass the current `snapshotToken`; never fabricate versions.
- Re-read with `getConfluenceContent` and confirm the content persisted and the version advanced. On a stale snapshot, HTTP 409 or another concurrency rejection, stop and fetch the latest revision; never blind-retry, force or overwrite.
- Do not delete, archive, move or change permissions of pages unless that was requested.

## Current state: Confluence writes go through the manual fallback

The organization that owns the Atlassian site has not authorized the `write_confluence` toolset for the Atlassian MCP connector, and the user decided to keep it that way. Every `createConfluenceContent` or `updateConfluenceContent` call, even with `dryRun=true`, fails with `Access denied: Your organization admin has not authorized the write_confluence permission.` This is an organization setting, not the token, the space or the OpenCode configuration: rotating the token or restarting OpenCode does not change it. Do not attempt Confluence writes; read the page through the MCP and go straight to the manual fallback below. Jira writes are not affected. Remove this section only after a real `dryRun` succeeds.

## Manual fallback

When a write is refused, a scope is missing or an `ask` is declined, produce a draft instead: the target, a paste-ready body, the UI or CLI steps for the human, the expected effects and the missing permission. Do not claim the write succeeded. Do not use REST, scripts, web browsers, another connector, another identity or another MCP as a substitute.

## Security rules

Never print or commit API tokens, Basic headers, OAuth sessions, customer text, site-specific paths or private organization identifiers. A ChatGPT Atlassian connector has separate grants; never use it to work around an OpenCode refusal.
