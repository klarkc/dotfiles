# Public Git repository privacy

Before the first modification task in each Git repository/session, load the `git-privacy-audit` skill and follow its public-visibility gate. Do not infer visibility from authentication, a remote URL, local refs, or another project's result. The skill refuses private and unverified repositories; do not bypass that refusal or add public-repository instructions to them. This does not prohibit ordinary authorized development in a private repository.

For a verified-public repository, use the skill to check the root and applicable tracked `AGENTS.md` files for an explicit public-repository declaration and a prohibition on exposing credentials and private information. If guidance is missing, propose a small, idempotent section and obtain permission before inserting it. Preserve existing instructions. Never insert deployment endpoints, tenant names, personal identities, internal addresses, or other private examples.

For public-repository changes, review the staged diff before committing and prefer the project's existing pre-commit framework with Gitleaks' native staged scan. Do not invoke a model inside a Git hook, replace existing hooks/tests, configure global Git hooks, or automatically scan full history. If the repository lacks a secret-check hook, offer integration with an existing tool and wait for approval. History audits require an explicit request.

Keep findings and reports private and redacted. Never print, validate remotely, or commit discovered secret values. A scanner result is not proof of privacy compliance; manually review metadata, environment references, fixtures, and false positives. Suspected public credential exposure requires revocation/rotation advice; rewriting history, force-pushing, or deleting unrelated data requires explicit authorization.

## Atlassian and Bitbucket write permissions

MCP permissions follow one table, enforced by `.nix/tests/mcp-permission-policy-test.py`: reads and reversible writes (Jira issues, comments, transitions, Confluence create/update, PR comments and approvals) run without a prompt; operations that cannot be undone (PR merge or decline, the Atlassian `executeDestructive` tier) and the Atlassian `executeWrite` dispatcher, which mixes reversible and irreversible deferred tools, require `ask`. Change the table only together with that test. For any Atlassian write, load the `atlassian-write-human-guidance` skill. Never switch connector, identity, REST or browser to get around a refusal or a missing scope; report it instead. Keep ChatGPT connector authorization separate from OpenCode.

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

## Agent workflow and handoffs

OpenCode runs its native agents (Build, Plan and the General and Explore
subagents) with their native prompts. Handoffs between agents are written in
English and travel in the conversation or the subagent prompt, never in a
repository file; private working notes follow the rule above. Give the
executing agent one recommended option, not a menu of alternatives, and do
not advance while questions that affect the outcome remain open: resolve them
from evidence or ask the user.

When reviewing, report findings first, ordered by severity, with file and line
evidence. Prefer the smallest design that fits existing conventions. Verify the
actual files and command output before accepting another agent's report; when
a handoff conflicts with current evidence, trust the evidence.

Never modify `git config user.name` or `git config user.email`, and never use
the AI model as the Git author or committer.

Generic, reusable skills live in `.agents/skills/<name>/SKILL.md`. To turn
completed work into a skill, follow the `learn-from-work` skill.

## Memory: OptMem or the tool's native memory

OptMem is the global memory shared by every tool (OpenCode, ZeroClaw or any
other harness); each tool may also keep its own native memory. Store in
OptMem what any agent in any tool or project should know: the user's
preferences and way of working, decisions and policies that span projects or
tools, and durable facts about the user and the infrastructure. Keep in the
tool's native memory what only matters there: a project's context and
conventions, task and session state, tool-specific procedures and short-lived
operational notes. Test: if another tool, in another project, would benefit
from knowing it tomorrow, it belongs in OptMem. Never store secrets in either.

When a user approves a reusable procedure, establishes a cross-project
preference or constraint, or a completed validation proves a reusable
lesson, evaluate whether another agent in another project would need it.
If so, search OptMem and store the new fact with its scope.

Do not promote questions, tentative proposals, rejected options, or
project-only state to global memory. When the user explicitly asks to
remember something, record it in the appropriate memory and report the
confirmed outcome; search alone is not a successful store. If a write
fails, say it was not saved.
