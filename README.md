# Dotfiles

Optioned Linux for a dev environment

```bash
git clone --no-checkout https://github.com/klarkc/dotfiles
mv dotfiles/.git ~
rm -r dotfiles
```

⚠ Next command will replace current home files with repo files (backup first!)

```bash
git checkout main
```

## Features

- [Lemurs](https://github.com/coastalwhite/lemurs) Window Manager
- [Pipewire](https://pipewire.org) Sound Server
- [Alacritty](https://github.com/alacritty/alacritty) with ligatures + [Tmux](https://github.com/tmux/tmux) + [vim](https://github.com/vim/vim)
- [Vim Language Server Protocol](https://github.com/prabirshrestha/vim-lsp) + [Automatic Servers](https://github.com/mattn/vim-lsp-settings)
- [Nord Theme](https://www.nordtheme.com/) for the desktop; Alacritty uses its default color theme
- [Fira Code](https://github.com/tonsky/FiraCode) with ligatures support
- [LSD](https://github.com/Peltoche/lsd) replaces `ls` with the modern `lsd` alternative
- CapsLock as Escape
- Ctrl+ç as Ctrl+b through keyd, while ç remains Unicode without Ctrl
- Using [satty](https://github.com/gabm/Satty) with [scrot](https://github.com/resurrecting-open-source-projects/scrot) for annotated screenshots
- [OpenCode](https://github.com/anomalyco/opencode) as the coding agent (Codex CLI retained only for ChatGPT OAuth login)
- [kolu](https://github.com/juspay/kolu) for coding agent orchestration

## Machines

Machine-specific configurations and enabled features are maintained in host branches; `main` is the default branch.

### Aliases

- `l`: `ls -l`
- `ll`: `ls -la`
- `lt`: `ls -lt`

## Optional Features

- Maintenance [systemd scripts](https://github.com/klarkc/dotfiles/tree/main/.config/systemd/user) and [upstream dependency monitoring](.local/bin/deps-check)
- [Sunshine](https://github.com/LizardByte/Sunshine) game streaming server (to play games on my TV)
- [Handlr](https://github.com/Anomalocaridid/handlr-regex) manage default apps
- AI models with [ollama](https://ollama.com/)
- AI coding with OpenCode (and optional Lumen); Codex is not an active coding agent
- Reusable OpenCode skill for verified-public Git privacy audits: [git-privacy-audit](.agents/skills/git-privacy-audit/SKILL.md). Refuses private/unverified repositories and checks `AGENTS.md` privacy guidance.
- Rolling 30-day work activity report as an evidence-linked PDF: [work-activity-report](.agents/skills/work-activity-report/SKILL.md). Read-only on Jira/Confluence/Bitbucket (MCP), the local Git clone, OpenCode sessions and ChatGPT exports; repository and author come from `WORK_REPORT_*` values in `.profile_override`; output stays under `~/.local/state/work-activity-report/`.
- Self-hosted Desktop Commander MCP for ChatGPT (setup, OAuth and operational limits: [`.nix/desktop-commander-mcp.md`](.nix/desktop-commander-mcp.md))
- [ZeroClaw](https://github.com/zeroclaw-labs/zeroclaw) with Landlock-confined tools and a hardened user service
- Read-only Vast Qwen4 offer screening: `.local/bin/vast-qwen4-check --max-first-hour 2` uses `VAST_API_KEY` from the environment and estimates a $100 monthly budget using 93.5 billed hours, 22 starts, 100 GB disk, 60 GB download and 2 GB upload per start. It only identifies candidate RTX PRO 5000/6000 offers; price estimates do not enforce spending. The preferred context is 262144 tokens per sequence, with 65536 the minimum and two simultaneous sequences required. An offer listing validates none of those runtime capacities, the model, engine or security. No instances are created, changed or deleted.
- **Vast emergency pilot:** `vast-emergency up` resumes the recorded compatible L40S or rents one, automatically trusts and pins the first observed SSH host key, establishes the local tunnel and tests the model using an archived OpenCode session. `vast-emergency down` deletes the recorded instance and waits for Vast to confirm its absence before clearing local state. `status` and `check` do not rent or delete instances. Set `VAST_API_KEY` through the private profile override. **There is no automatic expiry:** the instance keeps billing until `down` succeeds or it is deleted in Vast. Errors and Ctrl+C leave the instance rented; retry `up` to resume. Check Vast billing directly. Run offline tests with `make vast.emergencyTest`.
  Both pilots estimate the cost through the **first useful hour**: one hour of use plus 10 minutes of provisioning/startup plus the model download at 10% of Vast's advertised download speed, with a 60 GB download and 2 GB upload transfer allowance. Qwen4 assumes 43.66 GiB of weights; Qwen3.8 conservatively uses the 60 GB download allowance. An offer needs a finite positive advertised speed, but there is no minimum-speed filter. This is a planning estimate, not a measured transfer rate or a spending cap: actual startup, data transferred and throughput can differ. `status` estimates elapsed rental plus transfer allowance, not the future hour of use.
  While waiting for vLLM, `up` reports the allocated model blob cache size, incomplete files, completed large blobs, elapsed rental time, cache growth, estimated remaining time and spend over pinned SSH; `status --qwen4` can show the same progress for an already running `up`, with average growth since rental. Shared blob symlinks are followed and deduplicated. Qwen4's percentage compares allocated cache bytes with approximately 43.66 GiB of weights and is only an estimate: incomplete files, metadata and filesystem allocation can affect it. A cached checkpoint does not mean the model is loaded or ready. SSH failures report progress as unavailable without changing or replacing the instance.
  To choose another estimate ceiling, pass `--max-first-hour <USD>` to `check` and `up`, for example `vast-emergency check --qwen4 --max-first-hour 2.50` before `vast-emergency up --qwen4 --max-first-hour 2.50`. The Qwen4 default is $1.00; Qwen3.8 has no default ceiling. The ceiling filters new offers only: an already recorded instance is not deleted or replaced automatically, and the ceiling does not stop billing.
  Automatic trust on first use does not independently authenticate the host and is vulnerable to interception on the first connection. Subsequent connections require the pinned key and reject changes. To replace the pinned key for a verified existing instance, use `vast-emergency up --accept-host-key-change` (add `--qwen4` for that pilot); the newly observed key is not independently authenticated.
  Add `--qwen4` to each subcommand for the separate experimental Qwen4 instance and tunnel. `check --qwen4` is read-only; `up --qwen4` selects an RTX PRO 5000 48 GB with an estimated first-useful-hour cost at most $1.00 and configures 262144 tokens for `vast-emergency/qwen4` in OpenCode. The optional `--context 262144` is accepted explicitly. The server-advertised limit must match; a recorded instance with a different launch configuration is not changed or replaced automatically. Estimates cannot enforce actual spending or guarantee capacity. Weights and the main KV cache target NVFP4; the QSA indexer's auxiliary cache uses FP8 per the upstream recipe. READY is not a long-context quality or capacity test. Failure does not trigger an FP8 main-KV fallback. Qwen4 and Qwen3.8 continue billing independently until their respective `down` commands succeed.

## Supported setups

Below are the supported distro setups

### Arch Linux with NVidia

#### Dependencies

```bash
pacman -Syu yay
yay -Syu openssh pwvucontrol pipewire pipewire-audio pipewire-pulse pipewire-alsa git git-lfs gvim qt5-styleplugins nix ttf-fira-code noto-fonts-emoji lsd dconf-editor picom xorg-xmodmap xclip keyd dunst libnotify lemurs haskell-language-server xmonad xmonad-contrib xorg-xsetroot xorg-xset xorg-xmessage feh the_silver_searcher satty scrot wget xorg-server taffybar libappindicator-gtk3 blueman dmenu sword i3lock xss-lock
sudo chmod +s .local/bin/pacman-*
systemctl enable --now nix-daemon.socket
systemctl enable --now lemurs
```

Alacritty is installed by the Nix profile from the `ink-splatters/alacritty-ligatures` fork, so it is intentionally not installed from pacman/yay here.

> Below dependencies are not mandatory but highly recommended

```bash
yay -Syu ffmpeg unzip htop
```

> Below dependencies are not mandatory (see [Optional Features](#optional-features))

```bash
yay -Syu snapper pacreport yay-cache-cleanup-hook sunshine bat git-delta ripgrep handlr ollama-cuda discord enpass-bin btdu btop
```

> Lumen

```bash
yay -Syu lumen
yay --asdeps fzf mdcat
```

> Yazi as file manager with optional deps

```bash
yay -Syu yazi
yay -S --asdeps 7zip jq poppler fd fzf zoxide resvg imagemagick xclip xsel chafa
```

#### Installation

```bash
nix profile install .
make
systemctl --user daemon-reload
```

#### Temporary GCE / XRDP workstation

Use the same Makefile with the `GCE=1` flag. This installs the flake's CPU-only `solo098-gce` profile instead of the default (which includes vLLM), while retaining the usual theme, icon, Vim, tmux, Git and npm setup targets:

```bash
make -n GCE=1                 # preview only
make GCE=1 SKIP_NIX_PROFILE=1  # post-bootstrap on an existing VM
# For a new machine lacking the Nix profile, run make GCE=1
systemctl --user daemon-reload
```

The current CPU-only GCE desktop uses Firefox by default, not Brave. The
privileged `host-packages.sh` installs the Firefox package. `make all` verifies
signed ChatQueue and Violentmonkey add-ons and opens their official Mozilla
pages when absent; Firefox requires the operator to approve installation. After
approving both, run `make firefox.ChatQueueImport` in a graphical terminal to
open the local compatibility userscript installer, confirm it in Violentmonkey,
then verify a test chat (see [Firefox setup](.nix/firefox/README.md)). This
manual consent step is deliberately separate from unattended bootstrap. Picom
is disabled in XMonad for this CPU-only XRDP session.

Do not also run `nix profile install .` or plain `make` on this VM. The guest bootstrap already installed `.#solo098-gce`; `SKIP_NIX_PROFILE=1` preserves it to avoid repeating the expensive ZeroClaw build. Host packages are installed in a separate privileged stage **before make** (`sudo bash .nix/servidor-hj-mesmo/host-packages.sh`), and the locales/ABNT2 are provisioned separately (`sudo bash .nix/configure-locale-arch.sh`). `make` never runs sudo, pacman or locale-gen: `host.Verify` checks host requirements as an ordinary user and fails with corrective instructions. Review third-party theme downloads before installing the user configuration. The flag affects only Nix profile installation, not themes or locales. The original bootstrap did not execute `make`. This GCE flag does not enable NVIDIA, CUDA, Sunshine or local vLLM, and is not a license to patch app behavior for XRDP. Full rebuild and manual recovery instructions are in [the solo098 runbook](.nix/servidor-hj-mesmo/RUNBOOK.md).

#### Locale and keyboard policy

The system, SSH and non-graphical services use `en_US.UTF-8`. Graphical XMonad sessions (physical X11 and XRDP) use `pt_BR.UTF-8`, with `br(abnt2)` and CapsLock as Escape. XMonad's single `Mod+Shift+Enter` terminal shortcut tries Alacritty first and automatically falls back to WezTerm only if Alacritty is missing or exits with an error; no separate shortcut is required. Interactive Bash terminals (SSH, Alacritty) use `en_US.UTF-8`. The shared `.local/bin/xmonad-session` and `.bashrc` define these policies without exporting `LC_ALL`. GUI apps launched manually from an English terminal inherit English unless started with the Portuguese locale explicitly.

On every Arch profile, generate both UTF-8 locales, set the host default to English and select ABNT2 through the shared privileged helper **before** `make`. Both plain `make` and `make GCE=1` verify it without altering the host. Only XMonad's process tree and graphical D-Bus activation use Portuguese; unrelated systemd user services keep English. The GCE flag only changes infrastructure-related package selection. NixOS requires the equivalent system locale policy in its NixOS module instead of an imperative Arch script. The existing GCE VM is unchanged until the new checkout is reviewed and applied. See the [rebuild runbook](.nix/servidor-hj-mesmo/RUNBOOK.md) for verification.

#### Verification (`make test`)

`make test` is the standard verification entrypoint for this repo. It runs `nix flake check` (static config + no-network self-tests), other local checks, and every `.local/bin/*-smoke-test` script (out-of-band live checks that require network and user secrets). The commit hook enables the live checks and runs the full suite, so do not run a separate `make test` immediately before a routine commit.

Live smoke suites from different worktrees sharing the same user `XDG_RUNTIME_DIR` acquire one `flock` lock; a competing suite waits up to one hour and fails closed if it cannot acquire the lock. The runtime directory and `flock` must be available. Offline checks can run concurrently, but do not run heavy builds alongside `make test`.

Smoke tests are disabled by default for manual runs and enabled by the commit hook. For a manual full run, set `SMOKE_TESTS_ENABLED=true`; offline-only runs do not source `~/.profile_override`.

```bash
# Local developer: full run with smoke tests
SMOKE_TESTS_ENABLED=true make test

# CI / static-only run
SMOKE_TESTS_ENABLED=false make test
# or
make test SMOKE_TESTS_ENABLED=false
# backwards-compatible alias
SKIP_SMOKE=1 make test
```

Use `make fmt` separately if you want to apply formatting locally; CI does not auto-format.

The OpenCode PR smoke test invokes the **real** OpenCode model, forces
non-interactive stdin EOF (OpenCode 1.18.x can stall at init otherwise),
and only passes after a completed MCP tool event whose real PR ID is
also referenced by the model. The quick smoke forces the REST fallback
inside the local read-only MCP; the separate Bitbucket smoke validates
the official Rovo backend. OAuth secrets remain runtime-only.

**Mandatory pre-commit gate:** Every real Git commit, including documentation-only
changes, runs make test automatically through git-hooks. The hook unsets
SKIP_SMOKE and sets SMOKE_TESTS_ENABLED=true, so a real commit cannot
bypass live checks. Network access and Atlassian/GPT credentials
are prerequisites for committing. During nix flake check only, the
hook prevents its own recursive invocation in the /build sandbox;
the outer flake check still executes all offline contracts and hook checks.
Do not disable hooks to work around a failure.

The hook also clears inherited GNU Make flags and injected makefiles
(including MAKEFLAGS=-n) before invoking make test. The offline Nix
check git-hook-make-test-contract verifies that a fake make process
actually runs and propagates its failure. As with every local Git hook,
git commit --no-verify or bypassing Git hooks entirely is possible;
protecting a shared branch against deliberate bypass requires a required
CI check and branch protection, not just client-side hooks.

The OpenCode configuration JSON is also modified by the runtime model policy
(when switching local/GPT modes). Its incidental JSON whitespace is excluded
from the Prettier formatter check; the separate MCP and model-policy Nix checks
still parse and validate it, so actual configuration errors continue to fail
make test. The verification must not rewrite another active agent's model mode.

The CI workflow at `.github/workflows/test.yml` invokes `SMOKE_TESTS_ENABLED=false make test` instead of bare `nix flake check`.

Smoke tests follow the repo convention `.local/bin/*-smoke-test`. They are out-of-band: they need network access and user secrets, must never be added to `nix flake check`, and must never print tokens, Authorization headers, or generated Basic base64 strings.

The repo ships these live smoke tests:

- `atlassian-smoke-test`: Rovo MCP connectivity, `getAccessibleAtlassianResources` for the expected site, and available Atlassian tools. It fails if the MCP exposes any Bitbucket tool: the Atlassian token deliberately carries no Bitbucket scopes.
- `bitbucket-mcp-smoke-test`: real PR listing (including two merged pages followed through `nextPage`), metadata, diff, comments, tasks and commit statuses through the Bitbucket MCP's **read** tools only (it never writes). Both `api-token` and `oauth` modes run the same REST checks; pipelines are listed too when `BITBUCKET_MCP_TOKEN` is set.
- `opencode-service-env-smoke-test`: fails when a running `opencode serve --service` holds a different value (compared by SHA-256 only) than a fresh `~/.profile` for any `{env:NAME}` the OpenCode config references, for example a stale `ATLASSIAN_MCP_BASIC_AUTH` after a token rotation, which makes every Atlassian MCP call return HTTP 401. Reopen long-lived OpenCode TUIs from a fresh login shell after rotating tokens, then restart the service from that fresh environment: an old TUI can otherwise respawn it with stale credentials.
- `coding-agents-smoke-test`: invokes **OpenCode only** and verifies a real Bitbucket PR MCP call (optional full mode also verifies Jira and Confluence). Codex is deliberately not probed. On this host branch, the smoke defaults to the headless GPT-6.2 Instant Web route, independently of the interactive OpenCode model. The Web route requires its private launcher and never falls back automatically. To explicitly run the smoke with an authenticated native model, set `CODING_AGENTS_MODEL=openai/gpt-5.6-sol`. Every OpenCode call in the smoke runs `--standalone` with a per-run private `XDG_DATA_HOME`/`XDG_STATE_HOME`/`XDG_CACHE_HOME`, so it never opens, migrates or logs into the real OpenCode data (a newer pinned release would otherwise migrate the operator's database). Only the stored provider credential rows are copied, read-only, into the private database; the offline selftest rejects any environment that reaches the real `opencode` data directories.

#### Bitbucket pull requests MCP

OpenCode's `bitbucket` local MCP is backed by `.local/bin/bitbucket-mcp` and talks to the Bitbucket Cloud REST API only. Scope: pull requests (read + write), commit build statuses (read + set) and stopping a pipeline. Anything plain `git` over SSH already does (code search, ref diffs, history, branch deletion) is out of scope. There is one tool per action, so OpenCode permissions are set per tool (`bitbucket_<tool>`):

| Risk             | Permission | Tools                                                                                                                                                                                                                                                                                                                                                                         |
| ---------------- | ---------- | ----------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------- |
| read             | allow      | `listPullRequests`, `getPullRequest`, `getPullRequestDiff`, `listPullRequestComments`, `listPullRequestTasks`, `listCommitStatuses`, `listPipelines`, `getPipeline`                                                                                                                                                                                                           |
| reversible write | allow      | `createPullRequest`, `updatePullRequest`, `addPullRequestComment` (inline via `path` + `line`), `updatePullRequestComment`, `resolvePullRequestComment`, `reopenPullRequestComment`, `approvePullRequest`, `unapprovePullRequest`, `requestPullRequestChanges`, `withdrawPullRequestChangeRequest`, `createPullRequestTask`, `resolvePullRequestTask`, `setCommitBuildStatus` |
| irreversible     | **ask**    | `mergePullRequest` (requires the reviewed `expectedSourceCommit`; refused if the PR head moved), `declinePullRequest`, `stopPipeline`                                                                                                                                                                                                                                         |

Every argument is validated strictly before any request; mutations return the state read back from the API. Every result is complete, valid JSON: pull requests are compact summaries (id, title, state, draft, author, branches and commits, dates, link; descriptions only with `includeDescription`), other objects drop links and HTML renderings, long fields are clipped per field, and lists carry `nextPage` for the `page` argument. Credentials come from `~/.profile_override` (values only): `ATLASSIAN_USER_EMAIL` plus `BITBUCKET_MCP_TOKEN`, a Bitbucket API token (app "Bitbucket") with scopes `read:pullrequest`, `write:pullrequest`, `read:repository`, `write:repository`, `read:pipeline` and `write:pipeline` (all `:bitbucket`). Until it exists the legacy `BITBUCKET_READ_TOKEN` is used, which allows reads only. `BITBUCKET_WORKSPACE` / `BITBUCKET_REPOSITORY` are the defaults. **Never commit secrets, materialize them in Nix evaluation, or configure MCP Authorization headers in tracked JSON.**

```bash
# Offline contract and mocked-HTTP unit tests (also run by the flake check)
~/.local/bin/bitbucket-mcp --selftest
python3 -B ~/.nix/tests/bitbucket-mcp-test.py ~/.local/bin/bitbucket-mcp

# Real read-only test, no agent and no write calls
~/.local/bin/bitbucket-mcp-smoke-test api-token

# OpenCode-mediated PR test
CODING_AGENTS_MODEL=openai/gpt-5.6-sol ~/.local/bin/coding-agents-smoke-test api-token
# Optional deeper agent-mediated Jira/Confluence check:
CODING_AGENTS_MODEL=openai/gpt-5.6-sol CODING_AGENTS_TIMEOUT_SECONDS=360 ~/.local/bin/coding-agents-smoke-test full
```

For repeatable live smoke tests, optionally set `BITBUCKET_SMOKE_PR_ID` to
a positive integer in your private `~/.profile_override`. Choose a real,
already merged PR with a small, nonempty diff in the configured repository.
The smoke still tests real PR listing; the explicit reference is used for
metadata, diff, comments, tasks and commit statuses. A failing configured
reference fails the test, with no fallback to another PR. When unset, the
smoke retains its listed-PR selection. This setting affects only the direct
Bitbucket smoke test.

#### Concurrent authenticated Firefox (preferred browser workflow)

See [the shared Firefox execution protocol](.nix/README-firefox-bridge.md)
for independent remote-shell and OpenCode sessions using the same existing
Firefox profile. Operator activation is required. This is the only browser
integration; use independently scoped session handles.

#### Supervised local desktop CLI (opt-in)

See [the supervised desktop CLI](.nix/README-opencode-desktop.md) for
session-bound screenshot and input operations invoked through the shell.
No desktop MCP registration, daemon, listener or additional connector is
needed. Prefer managed Firefox for non-interfering browser navigation.
Image delivery through the Web provider remains an independent limitation.

#### OpenCode Web provider (single-session MVP)

The pinned `opencode-chatgpt-web-runtime` package rebuilds the upstream
standalone bridge against the exact production dependencies from its
matching locked release archive. The matching
`opencode-chatgpt-web-launcher-runtime` package includes the graphical
launcher with that verified embedded runtime, the private-ingress
supervisor contract, and a required Chromium sandbox. It refuses to
start when sandbox prerequisites are absent instead of disabling them.
Packaging does not configure or start a browser, service, tunnel, or
connector, and does not install credentials. A working, individually
authenticated private ingress/controller and the signed OpenCode
provider installation are prerequisites.

The private ingress requires exact-host Cloudflare Access JWT enforcement
and an individually authorized connector. Local loopback transport relies on
an explicitly accepted single-operator host trust boundary; a loopback
listener alone is not individual-identity access control. On a shared or
unverified host, require additional local isolation before activation.
The separate experimental OAuth resource-handler module was tested locally;
it is not an operational resource server in the packaged CLI.

The pinned `opencode-chatgpt-web-isolation-runtime` includes the
namespace, network, Xvfb, proxy and Python dependencies under
`libexec/opencode-chatgpt-web-isolation/bin`, without an executable
startup entrypoint on the profile PATH. Before activation, the reviewed
runtime must establish the applicable local trust boundary, verify the current
individual access policy and exact ingress, and confirm normal user
authorization. Never expose the loopback origin to an untrusted network or
host user, reuse retired experiment state, or treat a packaged dependency
as authorization to open a listener.

Once that private runtime is configured and authorized, the opt-in user
service `opencode-chatgpt-web-launcher.service` runs
`.local/bin/opencode-chatgpt-web-private-launcher`. It starts the launcher on
a private Xvfb with an owner-only, Unix-socket VNC (TigerVNC, xprop and DejaVu
fontconfig come from the isolation runtime) and forces an English UI, which the
Web adapter requires. It refuses to start beside an existing bridge or
launcher, never changes the access policy, and cleans only its own display.
Enable it explicitly with
`systemctl --user enable --now opencode-chatgpt-web-launcher.service`.
When ChatGPT reports a usage limit for thinking efforts, the 6.2 picker keeps
only a disabled Instant track; the Web route accepts that state only with
exact `6.2 Instant, 1 of 1` evidence.
The provider entry itself (`providers.opencode-chatgpt-web` in
`.config/opencode/opencode.json`: loopback bridge URL, the fixed
`local-bridge-signed-turns` placeholder key and the Instant model) is tracked
so a clean checkout keeps the Instant model selectable. It is not a credential:
the bridge authenticates signed OpenCode turns, and `llm-config` only verifies
that entry, never creates it.

The Web route is headless: the launcher refuses to start unless the private
policy sets `autoApproveToolCalls` to `true`, so the bridge resolves ChatGPT's
tool-confirmation cards without a human click. ChatGPT is therefore no longer a
second human approval boundary; OpenCode permissions remain the authorization
layer for every tool call.

For an already configured, running and independently verified private
Full Harness, the interactive `codex-chatgpt-web setup-existing-private`
command attaches the native OpenCode provider using the original
transactional installer. It requires owner-only runtime files, a ready
private ingress, the authenticated launcher and matching model
capabilities; it does not configure or start a controller or tunnel,
migrate system services, change permissions, or perform website login.
Normal native tunnel setup retains its refusal to migrate a private
Cloudflare configuration. The command is not an isolation or
authorization mechanism and must only run inside the reviewed private
runtime. A live private runtime remains a prerequisite.

After installation and the normal live smoke gate, `llm-config gpt-web-6.2-sol`
selects the only supported Web route, GPT-6.2 Instant. The Web provider
rejects other efforts before submitting a request. The legacy `instant` command
remains an alias; Extra High Web is retired. Native GPT models are unaffected.
The selector never creates the provider or falls back to OAuth.
For native OpenAI models use `llm-config gpt-6.1-sol`, `llm-config gpt-6.2-sol`,
or `llm-config gpt-6.3-astra`. Choose reasoning variants in OpenCode.
The default native policy retains vLLM for subagents; append `--full` to use
GPT-6 Luna for subagents and helpers instead. The legacy `gpt` and `full-gpt`
commands retain their GPT-6.1 Sol policies. The native selector checks the
installed catalog before applying a model change.
The initial Web MVP uses a fresh, single primary session, with native
delegation depth set to zero. Project/managed configuration must not
override that scope. Finish existing sessions before switching modes.
Returning to the existing local/GPT policy restores the previous
delegation setting. The Web modes also append a reversible local
`provider.use` denial for vLLM, unless the operator already supplied
that final denial. The native local-provider discovery plugin respects
effective provider policy before and during polling. Re-enabling the
provider resumes discovery; a replaced or denied request cannot publish
stale inventory. The selector removes only its own unchanged denial,
preserving other policies and managed-policy precedence. No changes are
made to tool permissions or MCP grants.
Async delegation, parallel sessions, OptMem and compaction/recovery as
an integrated production workflow remain outside this MVP's acceptance
scope. Keep the existing broker available.

Post-MVP follow-up: improve authenticated session renewal. Determine which
browser session or OAuth grant expires, verify the documented renewal and
refresh behavior, and evaluate supported ways to reduce frequent manual
reauthentication.
Preserve individual authorization, revocation, normal reauthentication,
and fail-closed behavior; do not weaken authentication or bypass expiry.
Evaluate Cloudflare Managed OAuth refresh-token support, policy revalidation,
revocation, and compatibility with the ChatGPT connector before considering
any session-duration changes. This investigation is deferred until the
single-session MVP is complete.

#### OpenCode + Codex OAuth (Codex is an authentication helper only)

The `codex` executable remains in the Nix profile **only** to perform or renew ChatGPT web OAuth login. It is not configured as a separate coding agent, MCP client, reviewer, or smoke-test target. The tracked `.codex/config.toml` and Codex-specific Atlassian MCP have been retired. Preserve the private runtime `~/.codex/auth.json`: it is still consumed by OpenCode's OAuth import wrapper.

The Nix profile pins **OpenCode 2.6.6** from upstream source, using the
release's locked toolchain, a local opt-in explicit-tool-inventory patch, and
a CLI catalog-readiness patch that checks the selected model without enabling
an excluded model or changing providers. Before that check, `opencode run`
waits (bounded to 60 s) for plugin activation and for configured MCP servers to
leave `pending`. Upstream waits only 5 s for plugins and 2 s for MCP, so a
loaded host otherwise loses the race ("Model unavailable", or a first step
without MCP tools). A backport of upstream PR #69553 (commit 51616d5c) makes
`opencode acp` reuse the running background service, or start it once, instead
of spawning a private server per editor client that contends on the same
database; `opencode acp --standalone` keeps the private server. It refuses a
background service of another version, so restart that service after an
OpenCode upgrade. It is dropped once that PR is merged upstream.
The development shell uses that same wrapped binary so full commit hooks test
the release they will install. These patches do not change the default provider,
permissions or authentication. Native background subagents are asynchronous;
provider integrations must support their completion lifecycle before use.
OpenCode 2.x maintains its own credential registry; verify
stored authentication with `opencode auth list --format json` and inspect
**only** provider/method metadata, never tokens. For backward compatibility,
the wrapper can still import Codex OAuth into the legacy private auth file
`~/.local/share/opencode/auth.json`; that file is not the authoritative 2.x
credential registry, and the importer does not replace interactive OpenCode
OAuth login for new installations.

Run the sync explicitly after authenticating Codex or when rotating accounts:

```bash
opencode-codex-auth-import
```

Verify the imported OpenAI provider auth:

```bash
jq '.openai | {type, has_access: has("access"), has_refresh: has("refresh"), has_accountId: has("accountId"), expires}' ~/.local/share/opencode/auth.json
```

Install the Lemurs XMonad session wrapper after checkout. It starts XMonad with a valid D-Bus session when needed, imports the graphical environment into D-Bus and systemd user activation, and starts a notification daemon if one is installed.

```bash
sudo install -Dm755 .local/bin/xmonad-session /etc/lemurs/wms/xmonad
```

Test desktop notifications after logging in again:

```bash
notify-send "dotfiles" "desktop notifications work"
```

Configure the system-wide keyd remap so `ç` remains the regular Unicode character, while `Ctrl+ç` is emitted as `Ctrl+b` for tmux and terminal shortcuts. This requires sudo because the keyd config lives in `/etc/keyd` and the daemon runs system-wide.

```bash
sudo install -d /etc/keyd
sudo tee /etc/keyd/default.conf >/dev/null <<'EOF'
[ids]
*

[control]
semicolon = C-b
EOF
sudo keyd check
sudo systemctl enable --now keyd
sudo keyd reload
```

If the `ç` key is not reported as `semicolon` on a machine, check it with:

```bash
sudo keyd monitor
```

> Below steps are not mandatory (see [Optional Features](#optional-features))

```bash
systemctl --user enable home-cleanup.timer
systemctl --user enable nix-cleanup.timer
systemctl --user enable pacreport.timer
systemctl --user enable --now sunshine.service
systemctl --user enable --now kolu
```

#### ZeroClaw

ZeroClaw is pinned to an upstream release in `flake.nix` and built with the
`sandbox-landlock` feature. The daemon keeps normal host networking; Landlock
is the filesystem boundary for agent tool subprocesses.

`~/.zeroclaw/config.toml` is versioned as the declarative, secret-free runtime
configuration. Provider and channel secrets must not be written to that file;
they come from the ignored `~/.profile_override` through `llm-config`. After
upgrading the profile, migrate old schemas with the pinned ZeroClaw binary and
review the resulting diff before committing it. The default risk profile keeps
`sandbox_enabled = true`, `sandbox_backend = "landlock"`,
`workspace_only = true`, and an empty `shell_env_passthrough`.

`llm-config` owns the private systemd user-manager environment. It reads
`VLLM_API_KEY` and, when present, `DISCORD_BOT` from the ignored
`~/.profile_override`, imports only the variables needed by vLLM/ZeroClaw, and
never teaches the generic `.profile` about provider-specific secret names.
`llm-environment.service` calls `llm-config --restore-environment` when the user
manager starts, because `systemctl --user import-environment` state does not
survive a reboot. The tracked config contains no Discord token, so hosts that
enable the Discord channel must provide `DISCORD_BOT` in `.profile_override`.

```bash
nix profile install --profile ~/.local/state/nix/profiles/zeroclaw .#zeroclaw
~/.local/state/nix/profiles/zeroclaw/bin/zeroclaw config migrate
systemctl --user daemon-reload
llm-config
systemctl --user enable --now llm-environment.service zeroclaw.service
```

The unit applies host-level systemd hardening without `ProtectHome` or network
isolation, leaving per-tool filesystem confinement to Landlock. Enable user
lingering separately if the daemon must start before interactive login.

The local ZeroClaw package carries a narrow patch that exposes the runtime's
existing read-only root tier to risk profiles. This lets Nix work without
making all supporting system paths writable in Landlock. The intended grants
are `/nix/store` as the executable/read-write tier (the Nix store's own DAC
still prevents user writes), plus read-only access to the daemon socket,
`/etc/nix/sentry-endpoint`, `/proc/meminfo`, and `/proc/stat`. Both `nix` and
`nix-collect-garbage` are explicitly allowlisted commands.

To expose a user service running HTTPS on port `4443` through local port `443`,
allow user processes to bind ports down to `443` once at the system level:

```bash
sudo install -Dm644 /dev/stdin /etc/sysctl.d/99-unprivileged-ports.conf <<'EOF'
net.ipv4.ip_unprivileged_port_start=443
EOF
sudo sysctl --system
```

Then enable the socket-activated user proxy:

```bash
systemctl --user enable --now https-proxy.socket
```

#### vLLM

The local vLLM workflow is target-based. Only one vLLM model target should run at a time:

- `vllm-qwen3.6-35B-a3b.target` starts `vllm@qwen3.6-35B-a3b.service`
- `vllm-qwen3.6-27B.target` starts `vllm@qwen3.6-27B.service`

Use `llm-config` to choose the active local model. It stops all vLLM units, disables the non-selected target, enables the selected target for future user-session starts, starts the selected target, and follows its journal until `vllm@...service` is active.

The vLLM service patches the local opencode default, starts the model, and waits for `GET /v1/models` to respond with the selected served model before systemd marks the service ready.

Pick the model interactively:

```bash
llm-config
```

Or switch directly:

```bash
llm-config qwen3.6-35B-a3b
llm-config qwen3.6-27B
```

Verify which target will start with the user systemd session:

```bash
systemctl --user is-enabled vllm-qwen3.6-35B-a3b.target
systemctl --user is-enabled vllm-qwen3.6-27B.target
```

The selected target should be `enabled`; the other targets should be `disabled`. The legacy single-model `vllm.service` is obsolete; `llm-config` stops and disables it when switching models.

User systemd services start when the user manager starts. To start the selected vLLM target after reboot before an interactive login, enable lingering once:

```bash
loginctl show-user "$USER" -p Linger
sudo loginctl enable-linger "$USER"
```

After lingering is enabled, re-check:

```bash
loginctl show-user "$USER" -p Linger
```

Expected:

```text
Linger=yes
```

Watch startup progress:

```bash
journalctl --user-unit vllm-qwen3.6-35B-a3b.target -f
journalctl --user-unit vllm@qwen3.6-35B-a3b.service -f
```

Run the maintained vLLM benchmark wrapper against the active target:

```bash
vllm-benchmark
```

Benchmark artifacts are written below `~/.cache/vllm-benchmarks/`.

For the 27B target, replace `35B-a3b` with `27B` in the commands above.

#### Generic archive pack (`archive-pack`)

The `archive-pack` and `archive-pack-test` commands are provided by the Nix flake
(`.nix/backup-tools.nix`) and installed into the user profile by `nix profile install .`.

Inputs live in `~/.backup/`:

- Any file or directory — archives (`*.tar`, `*.tar.gz`, `*.tar.bz2`, `*.tar.xz`,
  `*.tar.zst`, `*.tar.lz`, `*.zip`, `*.7z`) get extracted and their contents
  stored.
- Plain files are stored as-is.
- Directories are stored recursively.

Excluded by default: `stage/`, `logs/`, `manifest/`, `archive.lrz`,
`archive.lrz.SUMMARY.txt`, `archive-*.lrz`, `.gitignore`, `README.md`. Use
`--exclude GLOB` to add more.

Outputs:

- `~/.backup/archive.lrz` — single deduplicated archive (`lrzip`).
- `~/.backup/archive-YYYYMMDD-HHMMSS.lrz` — datestamped snapshots when `--retain > 0`.
- `~/.backup/archive.lrz.SUMMARY.txt` — generation report.
- `~/.backup/stage/` — staging directory (visible, kept unless `--clean-temp`).
- `~/.backup/logs/` — log directory (visible, kept unless `--clean-temp`).
- `~/.backup/manifest/` — list of files inside the archive.

The script is **append-only**: re-pack merges the previous archive with new
sources. Files removed from `~/.backup/` stay in the archive; lrzip dedups
identical content across all files.

Install/upgrade:

```bash
nix profile install .
# or
nix profile upgrade klarkc
```

Run with safe defaults (≈8 threads, ≈8 GB RAM cap, window 2 GB, level 6):

```bash
archive-pack
```

Tune resources:

```bash
archive-pack --threads 4 --maxram 40 --window 10 --level 6
```

Dry run:

```bash
archive-pack --dry-run
```

Skip per-file integrity check:

```bash
archive-pack --skip-source-integrity
```

Keep original archive files alongside their extracted contents:

```bash
archive-pack --keep-archives
```

Exclude additional paths (repeatable):

```bash
archive-pack --exclude '*.tmp' --exclude 'cache/'
```

Snapshot retention (default: keep last 5 datestamped archives):

```bash
archive-pack --retain 5
archive-pack --retain-days 30
```

Clean temporary staging and logs after a successful pack:

```bash
archive-pack --clean-temp
```

Clean original sources (everything in `~/.backup/` except the built-in
excludes and any `--exclude` patterns) after a successful pack and `lrzip -t`:

```bash
archive-pack --clean-source
```

Combine both:

```bash
archive-pack --clean-temp --clean-source
```

Verify the archive integrity without repacking:

```bash
archive-pack --verify
```

The final `archive.lrz` is **never** removed by the script.

Run the self-test (synthetic backup with append-only check):

```bash
archive-pack-test
# or, via flake check
nix flake check
```

`nix flake check` runs the formatting check, pre-commit checks and
`archive-pack-test` as part of `checks.archive-pack-test`.

How to extract later (no Nix required at extraction time):

```bash
lrzip -t ~/.backup/archive.lrz          # verify integrity
lrzip -d -o - ~/.backup/archive.lrz     # produces .tar on stdout
lrzip -d ~/.backup/archive.lrz          # produces archive.tar
mkdir -p restored && tar -xf archive.tar -C restored
```

### Repeatable Nix profile bootstrap

`make GCE=1 nix.Profile` now upgrades the existing CPU-only `solo098-gce`
profile in place, or installs it when absent. The helper
`.nix/profile-ensure.sh` validates the profile JSON, refuses duplicate
installs and foreign profile sources, and never overwrites a different
profile element. The normal `make nix.Profile` follows the analogous default
profile path. An offline mocked-Nix test covers new installs, upgrades and
fail-closed behavior without changing the installed profile.
