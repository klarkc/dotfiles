# Local OpenCode desktop MCP

This is a local stdio MCP, not the separate Desktop Commander connector
installed in ChatGPT. It does not create a listener, tunnel, service, new
connector, or shared workspace grant. The tracked OpenCode registration
`desktop_local` is disabled by default; all capture and input tools require
normal OpenCode approvals. Code Mode is disabled for this server.

Prefer the managed Firefox `browser-session` interface when navigating the web
concurrently. Use the desktop MCP only for supervised graphical operations,
including an existing browser window or other application.

## Operator workflow

After installing the reviewed Nix profile, explicitly enable the local
`desktop_local` server in OpenCode and restart the affected OpenCode client or
service when idle. Keep its native approval rules. From your own foreground
terminal in the intended local X11 desktop, run:

```sh
opencode-desktop-mcp authorize --seconds 300
```

Read the authorization prompt. This grants a temporary lease for the entire
selected X11 display, not just a single window. Do not authorize a screen
containing credentials, private forms, or data that the selected individually
authorized model should not receive. Never use the typing tool for secrets.
Return to the intended window and stop using keyboard and mouse while the
agent operates. To inspect or revoke the lease:

```sh
opencode-desktop-mcp status
opencode-desktop-mcp revoke
```

Only one MCP process may claim a lease; revocation or expiry stops subsequent
operations. A command already in progress cannot be undone by revocation.
Each input operation requires a recent screenshot (90 seconds maximum), an
unchanged display/workspace/active-window identity and geometry, unchanged
pixels, no recent competing input, and no held physical keys or mouse buttons.
The screenshot is consumed even if the input operation fails. Do not repeat
an uncertain input action. The strict comparison may reject dynamic or
blinking windows. Approval through the same desktop may invalidate the
snapshot; use a separate operator terminal for approvals where practical.
Do not grant broad permanent approvals to work around this.

The supported tools are status, PNG capture, one left click, an allowlisted
navigation key, and short printable ASCII text. Text is passed to xdotool
via stdin, not clipboard or process arguments. No arbitrary shell execution,
clipboard, passwords, global window-management shortcuts, or network
forwarding are provided. Screenshots are normalized to lossless RGB PNG
before transport, and temporary capture files are owner-only and deleted.
Keep all existing application restrictions, including read-only sites.

This is a coordination mechanism for an explicitly accepted single-user
local trust boundary, not security isolation between processes sharing
the same Unix UID. Do not deploy it on a shared or unverified account.
Normal authenticated Full Harness ingress and native permission checks remain
mandatory. Tool activation does not authorize publishing screenshots or
sending them to a different provider or user. A connector confirmation is
a separate authorization step: use only normal, operation-specific approval.
Do not switch to blanket action approval to make an automated test pass.

For an active turn, the pinned bridge waits up to three minutes for each
recognized manual connector confirmation (automatic confirmation keeps its
original 60-second budget). An outer cancellation or turn deadline can end
the wait earlier. This does not extend desktop leases or snapshot lifetimes.
Approve only the current request; a retired turn remains invalid. If a
request expires, verify whether any action ran before starting a new turn.

## Model capabilities and validation

The automatic Web provider catalog must declare image input. Native
OpenCode replaces unsupported media with error text before sending it to
the provider. The pinned bridge patch aligns the installed catalog
with the existing automatic Web model metadata. Existing generated
configurations need reconciliation through the normal provider installation
workflow; do not replace the user's private runtime or grant extra access.

The packaged implementation has passed the isolated Extra High end-to-end
capture and click tests, including independent confirmation of the PNG bytes
and the X11 click inside a randomly positioned synthetic rectangle.
The Nix X11 contract exercises the actual stdio protocol, capture, click,
keyboard input, literal text, concurrent-input rejection, and revocation.
This does not establish reliability for every screenshot, the Instant route,
the real-desktop operator workflow, or ordinary attachment upload.
Screenshots sent to a model can persist in conversation and tool histories;
removing the temporary local capture does not remove those histories.
