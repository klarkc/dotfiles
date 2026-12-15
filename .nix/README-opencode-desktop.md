# Supervised local desktop CLI

Prefer the [managed Firefox workflow](README-firefox-bridge.md) for web
navigation. Use the shell-invoked `opencode-desktop` CLI only when graphical
operations are genuinely required. There is no local desktop MCP registration,
server, listener, tunnel, daemon, new connector or shared-workspace grant.
The separate authenticated Desktop Commander connector is unchanged.

## Operator authorization and execution

Choose a unique execution/session identifier (8–64 ASCII letters, digits,
hyphens or underscores). Never reuse a session identifier between executions
or subagents. The operator must approve that identifier in their own
foreground terminal on the intended local X11 display:

```sh
opencode-desktop authorize --session example-session-unique --seconds 300
```

Read the prompt and enter the requested confirmation yourself. Authorization
covers the entire selected display for at most 600 seconds, not just one
window. Do not authorize private forms, credentials or other information
that the individually authorized model must not receive. Return to the
intended window and stop using the keyboard and mouse while the agent works.
Never obtain an operator authorization by simulating the confirmation.

```sh
opencode-desktop status
opencode-desktop capture --session example-session-unique
# Read the returned JSON. Use the normal authorized image-reading tool
# on its private image path; do not interpret the PNG as text/base64.
opencode-desktop discard-image --session example-session-unique --snapshot SNAPSHOT
# Only if the screenshot was actually visible, the target was verified
# and the specific action is authorized:
opencode-desktop click --session example-session-unique --snapshot SNAPSHOT --x 100 --y 100
opencode-desktop revoke
```

Replace SNAPSHOT and coordinates with the actual verified values; the sample
coordinates above are not a target. If the image cannot be interpreted,
discard it and stop; do not guess or use shell automation to evade that
limitation. All ordinary OpenCode shell/read approvals and applicable
application restrictions still apply. Do not grant broad permanent approvals.

Each new capture invalidates the previous snapshot. Capture returns JSON with
the snapshot ID, local image path, size and remaining validity. The PNG is
lossless normalized RGB, owner-only, and stored below the private runtime
directory, not the home repository. Read it only through the individually
authorized image tool. Discard it immediately after reading, including if the
image is unavailable. Discard preserves the single-use validation metadata.
Recapture, action consumption, revoke and expiry cleanup remove old images.
Expiry is enforced on every CLI invocation, not by a background timer; an
abandoned file can remain until the next invocation or runtime-directory
cleanup. Revoke on completion, errors or cancellation. Local deletion does
not erase conversation or tool histories.

An input operation needs a snapshot no older than 90 seconds, a matching
session and live lease, unchanged X11 socket and authority, unchanged active
window identity, workspace, geometry, pointer, pixels and input activity,
and no held keyboard keys or mouse buttons. State is locked across separate
CLI processes; a different session cannot consume another session's capture.
The snapshot is persisted as consumed before input, even if validation or
the action fails. An operation already in progress cannot be undone by
revocation. Never replay uncertain input. Dynamic windows can be rejected.

Other commands: `key --session ID --snapshot SNAPSHOT --key Tab` (allowlisted
navigation keys only), and `type-text --session ID --snapshot SNAPSHOT`
(short printable non-secret ASCII supplied through stdin, never clipboard or
literal text in process arguments). Use no global window-management shortcut
or password typing. This is cooperative coordination inside a trusted
single-user Unix account, not a security sandbox against same-UID shell
processes. It does not authorize transmission to another provider or user.

## Web-provider limitation and regression coverage

Earlier Extra High tests verified a normalized PNG and an independently
observed click on a disposable X11 fixture. Later Instant and Extra High
trials returned IMAGE_UNAVAILABLE even though the synthetic PNG reached
OpenCode intact. Local parser/broker/MCP stdio and stateless HTTP proxy
tests preserved image-only, text/image and JSON/image results. They do not
prove image delivery to the hosted model. Treat visual interpretation and
image-based input as unverified for both routes. The CLI removes a redundant
MCP layer; it does not fix the hosted multimodal limitation.

Keep the provider image-input declaration: native OpenCode drops unsupported
media before request lowering. Use the normal authorized provider installation
to reconcile generated configurations. Do not bypass access controls or use
alternative uploads to work around a refusal. Ordinary shell/code workflows
and the preferred Firefox DOM workflow remain independent of this limitation.

The packaged Nix checks cover normalized PNG pixels, session binding,
cross-process capture/consumption, deletion, expiry, replay and concurrent
input refusal, key allowlist, literal stdin text, and revocation in an
authenticated disposable Xvfb. They never capture the operator's desktop.

The bridge's separate manual connector confirmation budget remains three
minutes for recognized requests (automatic approval retains its original
60-second budget). An outer cancellation or turn deadline can end the wait
earlier. Approve only the current operation; never approve a retired turn.
This does not extend the CLI lease or snapshot lifetime.
