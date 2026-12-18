# Public Git repository privacy

Before the first modification task in each Git repository/session, load the `git-privacy-audit` skill and follow its public-visibility gate. Do not infer visibility from authentication, a remote URL, local refs, or another project's result. The skill refuses private and unverified repositories; do not bypass that refusal or add public-repository instructions to them. This does not prohibit ordinary authorized development in a private repository.

For a verified-public repository, use the skill to check the root and applicable tracked `AGENTS.md` files for an explicit public-repository declaration and a prohibition on exposing credentials and private information. If guidance is missing, propose a small, idempotent section and obtain permission before inserting it. Preserve existing instructions. Never insert deployment endpoints, tenant names, personal identities, internal addresses, or other private examples.

For public-repository changes, review the staged diff before committing and prefer the project's existing pre-commit framework with Gitleaks' native staged scan. Do not invoke a model inside a Git hook, replace existing hooks/tests, configure global Git hooks, or automatically scan full history. If the repository lacks a secret-check hook, offer integration with an existing tool and wait for approval. History audits require an explicit request.

Keep findings and reports private and redacted. Never print, validate remotely, or commit discovered secret values. A scanner result is not proof of privacy compliance; manually review metadata, environment references, fixtures, and false positives. Suspected public credential exposure requires revocation/rotation advice; rewriting history, force-pushing, or deleting unrelated data requires explicit authorization.

## Atlassian Confluence delegated write gate

Load the canonical `atlassian-write-human-guidance` skill for any requested Atlassian write, including BuildDoc documentation edits. OpenCode auto-discovers this skill from `~/.agents/skills/`. The official single `atlassian` MCP can advertise write tools without effective scope permission: a real Confluence read previously returned HTTP 403. Keep Confluence writes denied until actual reads succeed and admin, token, identity, and space permissions are confirmed. Then, after explicit test authorization and a tested dotfiles change, set only Confluence create/update tools to `ask` for the disposable-page smoke test; retain generic write and destructive tools at `deny`. Never lift the deny rules based on `opencode mcp list`, tool discovery, or an API token's name alone. Do not permit updates to official pages until the test page's persisted version has been verified. No REST, browser or secondary MCP fallback after access denial. Preserve full HTML, `snapshotToken`, explicit approval and re-read/version proof for every eventual authorized update. Keep ChatGPT connector authorization separate from OpenCode.

## Shared Firefox: independent browser executions

For an authorized task requiring the existing Firefox session, read
`~/.nix/README-firefox-bridge.md` and use the `browser-session` CLI if the
operator has activated it. Each independent run or parallel subagent must
create its own execution handle; never share handles or tab IDs between runs.
Use only newly acquired tabs, explicitly pass their IDs, verify mutations, and
close only owned disposable tabs after completing them. Preserve pending forms.

Do not use this interface to circumvent an approval, denial, browser/tool
restriction or credential boundary; existing operation-level approval rules
still apply, including screenshot and sensitive interactions. Do not inspect
or export credentials, cookies, session tokens, or unrelated tabs. Do not
restart Firefox, change its preferences, activate tabs, or use the user's
keyboard or clipboard. A missing or focused automation window is a temporary
availability issue, not permission to switch the desktop. Continue independent
work; record pending work when a safe retry does not fit the run's budget.
Do not automatically repeat an operation with an unknown outcome.

If `list_elements` misses a control, follow “Missing controls” in the guide
above before using graphical automation or asking for help. Never try
side-effecting clicks to discover which control is correct.

## Persistent working files: never rely on /tmp

`/tmp` does not survive a reboot. Do not keep anything there that a later
turn, session, agent or the user may need: logs, reports, proposals, extracted
data, build evidence, handoffs, scratch scripts or Git worktrees. Store private
working artifacts under `~/.local/state/<topic>/` (directory mode `0700`,
files `0600`), worktrees under `~/Sources/.worktrees/`, and runtime-only
secrets under `$XDG_RUNTIME_DIR`. Use `/tmp` only for throwaway intermediates
consumed within the same command, and say where durable outputs were written.
