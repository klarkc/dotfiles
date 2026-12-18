# Concurrent access to the existing Firefox session

This optional runtime uses [Firefox Bridge](https://github.com/raychao-oao/firefox-bridge)
and [MCPorter](https://github.com/openclaw/mcporter). ChatGPT via an authorized
remote shell and OpenCode via the local shell use exactly the same commands.
Use this interface as the default browser workflow. The legacy Playwright
integration is disabled by default; its opt-in service and permission rules
are retained.

## One-time operator activation

The package does not change Firefox settings or install an extension. The
operator reviews the extension's broad permissions and explicitly enables it.
It is a trusted local add-on, not a security sandbox. Do not install an
unsigned extension or weaken Firefox signing requirements.

1. Install the dotfiles Nix profile and run `firefox-bridge-setup` as the
   desktop user. The command registers the native host without overwriting a
   different registration.
2. Review the upstream signed Firefox Bridge 0.3.25 release:
   <https://github.com/raychao-oao/firefox-bridge/releases/tag/v0.3.25>.
   Verify the downloaded XPI SHA-256:
   `c1d36316873c8da32e34d0d45bc83146ab435f0ea14c9c4de157f7c4f725ff34`.
   Install it manually through Firefox. Leave the existing profile in place.
   Re-review the extension and runtime together before upgrading either.
3. In a separate XMonad workspace, open a **new window of the existing
   Firefox instance**. In that window open and retain exactly one unleased
   marker tab at `about:blank#agent-browser-workspace`. Use the regular
   default container, not a private window or an alternate profile.
   Switch away from the automation window. Do not place personal forms or
   other manually operated tabs in the automation window.
4. Run the following read-only readiness check. It should return an empty
   managed tab list for a new handle.

```sh
run=$(browser-session new)
browser-session call "$run" list_tabs '{}'
```

## Execution protocol (all runtimes)

Create a fresh handle for each independent execution, including each
parallel subagent. Persist the handle in that execution's own context
between shell calls. Do not publish it or put it in shared configuration.

```sh
run=$(browser-session new)
browser-session list "$run"
browser-session call "$run" acquire_tab '{"url":"https://example.com/"}'
# Use the actual numeric tabId returned above instead of 123.
browser-session call "$run" read_page '{"tabId":123}'
browser-session call "$run" close_tab '{"tabId":123}'
```

The adapter exposes only a restricted tool set and permits operations on
new tabs that the current authenticated connection owns. It denies leasing
existing tabs, switching focus, global browser data access, raw code execution,
clipboard paste and upload. The upstream bridge may activate new tabs inside
the dedicated automation window; the window must remain out of the user's
focus. This is cooperative separation of tabs, not separate cookie jars,
site accounts, profiles, or a guarantee against malicious local processes.

MCPorter holds independent stdio connections across calls for each random
execution identifier, with five-minute idle expiry. The native host releases
leases on disconnection. A disconnected connection invalidates its old tab
ownership; create a new tab rather than re-leasing an old one. Do not close
unowned or abandoned tabs automatically: they may contain pending forms.
Manually inspect and clean up abandoned tabs in the dedicated window.
The runtime config directories are private and temporary (until logout or
reboot); do not commit them.

A missing/ambiguous marker or focused automation window fails promptly.
Do not move the user's focus or wait indefinitely. Retry read-only operations
only for transient failures and within the execution budget; continue other
work and checkpoint pending actions if needed. Never retry a mutation with an
unknown result without reconciling its effect. Server-side site state (cart,
applications, account settings, etc.) is still shared: avoid duplicate
mutations independently of tab ownership.

Use DOM reads instead of screenshots where practical. Screenshots require
the applicable approval; read only the returned private file and remove it
after use. Do not include passwords, access tokens, or other secrets in CLI
arguments, output, or logs. Respect all existing provider/tool access and
operation-level approvals; this is not an alternative after a denied action.
Never tunnel or expose the native socket or MCPorter daemon to the network.
The local OS user and the signed extension remain trusted.

## Recovery after a crash or reboot

`browser-session` never stops or restarts the shared MCPorter daemon. After a
reboot or an unclean exit, calls fail with "Previous daemon exited
unexpectedly; verify retirement of its transports before deliberate recovery",
because MCPorter keeps the dead daemon's metadata until an operator retires
it. Run `browser-session-recover --check` to inspect, then
`browser-session-recover` to recover. It refuses while a daemon or any
`firefox-bridge-session` transport is alive, retires the stale metadata into
`~/.mcporter/daemon/retired-generation-*`, starts the daemon, and ends with
the read-only readiness check (an empty managed tab list). Firefox and the
native host do not need to be restarted.

## Missing controls

A control missing from `list_elements` may still be present and actionable.
In Firefox Bridge 0.3.25, `CANDIDATE_SELECTOR` in `extension/content-script.js`
omits some ARIA roles, including `[role="option"]`. The `cursor: pointer`
fallback checks only the first 3,000 div/span/li elements, and enumeration
returns at most 300 results. A text filter cannot recover skipped candidates.

Before resorting to graphical automation or asking the operator for help:

1. Run `read_page` on the owned tab. Confirm the page, current selection
   and open state of the intended component. For example, a status picker
   may show its choices in the page text even when enumeration misses them.
2. Use `wait_for` with semantic CSS selectors. Identify the active container
   and its choices, e.g. `[role="listbox"] [role="option"]` or
   `[role="menu"] [role="menuitem"]`. Also check `[role="combobox"]`,
   `[role="treeitem"]` or `[role="tab"]` as appropriate. A match alone
   does not establish that the intended choice is unique or visible.
3. If needed, inspect the current structure and derive a relative selector
   from a known element. Verify the parent and sibling relationships, option
   count, order and text. Use a position such as `:nth-child(3)` only if
   the current DOM proves that it uniquely selects the intended option.
   If uncertain, stop. Never test guesses with side-effecting clicks.
4. Pass the observed `expectedDomEpoch` where supported. After any DOM
   change, read again and revalidate the target before acting.
5. Run `read_page` again to confirm the intended result. If persistence
   matters, reload when safe for pending work and read again. Reconcile
   any uncertain outcome before considering another action.
