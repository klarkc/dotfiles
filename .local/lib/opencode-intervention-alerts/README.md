# opencode-intervention-alerts

OpenCode v2 Promise server plugin. It POSTs a small JSON alert to a webhook
whenever a session on the server needs a human:

| kind         | OpenCode v2 event          | when                                                  |
| ------------ | -------------------------- | ----------------------------------------------------- |
| `permission` | `permission.asked`         | a tool call hit an `ask` permission rule              |
| `question`   | `form.created`             | the `question` tool (or an MCP elicitation) waits     |
| `error`      | `session.execution.failed` | a turn stopped with an error (not user interruptions) |

Event names and payloads come from OpenCode 2.6.6 `packages/schema/src`
(`permission.ts`, `form.ts`, `session-event.ts`). Bump note: on an OpenCode
upgrade, recheck those files and rerun both tests below.

It is **not enabled** by default.

## Payload

```json
{
	"kind": "permission",
	"sessionID": "ses_…",
	"title": "Top-level session title",
	"directory": "/absolute/session/directory",
	"requestID": "per_…",
	"summary": "webfetch https://example.org, https://example.org/*",
	"at": "2026-01-01T00:00:00.000Z"
}
```

- `sessionID` is the session that asked (a subagent's when a subagent asked:
  reply to that one); `title` is its top-level session's title.
- `requestID` is the permission ID (`per_…`), the form ID (`frm_…`), or `null`
  for errors.
- `summary` is at most 200 characters: the permission action and its save
  pattern (or resources), with URL credentials/queries, `key=value` secrets,
  bearer tokens and long opaque strings redacted; `question|form pending (N
fields)`; or `stopped with <error type> (HTTP <status>)`.
- Never sent in the `json` format: message or question text, tool input,
  error messages, the permission `metadata`/`message`, credentials. The
  `zeroclaw-notify` format adds sanitized excerpts with `details` (below);
  it never sends tool input, reasoning, error messages or credentials.

## Options

| option              | default                                  | meaning                                                                                                                    |
| ------------------- | ---------------------------------------- | -------------------------------------------------------------------------------------------------------------------------- |
| `webhook`           | required                                 | absolute `http(s)` URL without userinfo                                                                                    |
| `tokenEnv`          | none                                     | env var whose value is sent as `Bearer` (never logged)                                                                     |
| `timeoutMs`         | `5000`                                   | per attempt, 100–5000                                                                                                      |
| `delaySeconds`      | `60`                                     | permission/question alerts wait this long (0–3600) and are dropped if answered or cancelled first; errors are immediate    |
| `details`           | `true` with `zeroclaw-notify`            | add the question text and sanitized excerpts of the last request (150 chars) and reply (300 chars); `zeroclaw-notify` only |
| `actions`           | `true` with `zeroclaw-notify`            | add buttons that answer the request through the plugin's loopback callback; `zeroclaw-notify` only                         |
| `format`            | `json`                                   | `json` posts the payload above; `zeroclaw-notify` posts `{text, idempotencyKey}` for ZeroClaw's `/api/notify`              |
| `kinds`             | `["permission","question","error"]`      | which alerts to send                                                                                                       |
| `skipClients`       | `["acp"]`                                | skip the whole server process when `OPENCODE_CLIENT` matches                                                               |
| `skipTitlePrefixes` | `[]`                                     | skip sessions whose top-level title starts with one, e.g. `"ZeroClaw ·"`                                                   |
| `skipMetadataKeys`  | `["opencode.acp.additionalDirectories"]` | skip sessions whose top-level metadata has the key                                                                         |

### Exclusion rule (sessions driven by the assistant itself)

OpenCode 2.6.6 has no per-session "client" field. `opencode acp` sets
`OPENCODE_CLIENT=acp` and spawns its own `serve --stdio` server, which inherits
it; with `skipClients: ["acp"]` the plugin stays inert in that process. ACP
sessions created with extra directories carry the metadata key
`opencode.acp.additionalDirectories`. When an assistant drives sessions over the
background service's HTTP API instead, give those sessions a fixed title prefix
and list it in `skipTitlePrefixes`. Rules are evaluated on the top-level
session, so subagents inherit the exclusion. Set any list to `[]` to disable it.

## ZeroClaw format: context and buttons

With `format: "zeroclaw-notify"` the alert is a short Portuguese message for
the user's own Discord DM: headline, session title and ID, directory, the
request (permission pattern or question text), and with `details` the last
user request and the tail of the last assistant reply (reasoning is never
sent; everything goes through the same sanitizer and is clipped).

With `actions`, the body also carries `actions` (permission: `once`,
`always`, `reject`; a question: one button per option of a single choice
field with 1–5 options, or Sim/Não for a single boolean; other forms get no
buttons and a "responda no OpenCode" note) and `callback: {url, token}`. The
plugin serves that callback on `127.0.0.1` (random port, one listener per
server process, started on the first answerable alert). Each alert gets its
own random 256-bit token, valid 24 h and single use. ZeroClaw POSTs
`{actionId}` with `Authorization: Bearer <token>` when the allowlisted user
clicks; the plugin answers through `ctx.permission.reply` or
`ctx.session.form.reply` and returns 200 (`respondido pelo Discord`), 409
(already answered in OpenCode), 410 (expired or unknown, e.g. after an
OpenCode restart), 400 (bad action) or 500 (OpenCode refused; the buttons
stay usable). The wire contract on the ZeroClaw side is documented in the
header of `.nix/zeroclaw-opencode-acp.patch`.

## Failure behaviour

Fail open and quiet: delivery runs off the event loop, never blocks or alters
a session, times out per attempt, retries once only on a network error or HTTP
5xx, and logs one `console.error` per session (`… not delivered: webhook
unreachable`). Alerts are deduplicated by request ID (event ID for errors)
across all plugin instances of the server process. Invalid options throw at
load time, so misconfiguration is visible.

## Enable

Add it to `.config/opencode/opencode.jsonc` next to the existing plugins (paths
are relative to that file), then restart the OpenCode background service:

```jsonc
"plugins": [
  "../../.local/lib/optmem-bridge/opencode-wake-plugin",
  {
    "package": "../../.local/lib/opencode-intervention-alerts",
    "options": {
      "webhook": "http://127.0.0.1:PORT/api/notify",
      "format": "zeroclaw-notify",
      "tokenEnv": "ZEROCLAW_NOTIFY_TOKEN",
      "skipTitlePrefixes": ["ZeroClaw ·"]
    }
  }
]
```

Use a loopback receiver (ZeroClaw's `/api/notify`). Keep any real token in
`~/.profile_override` and only reference its variable name here.

## Tests

```sh
node --check .local/lib/opencode-intervention-alerts/index.js
node .local/lib/opencode-intervention-alerts/test_unit.mjs
python3 -B .local/lib/opencode-intervention-alerts/test_opencode_v2_e2e.py [--opencode PATH]
```

The E2E runs the real OpenCode (default: the bump build under
`~/.local/state/opencode-bump/result`, else `opencode` on `PATH`) in an isolated
HOME with a loopback model and webhook. It proves one permission alert with the
expected fields and no secret/prompt content, that a down webhook leaves the
session running normally with a single log line, and one error alert for a
non-retryable provider failure.
