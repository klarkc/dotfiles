# OptMem stage-only reader MCP

The server exposes only optmem_wake, optmem_recall, and optmem_zoom through
stdio MCP. All three read the upstream OptMem LOG/TREE in the exact G4P
private staging root; there is no independent semantic store. Startup and
each read verify the staging path/owner, complete record alignment, immutable
LOG hash and audited upstream memo hash. All write operations, arbitrary paths,
regex queries, partial wake responses and oversized output fail closed.

OpenCode MCP discovery passed in a private OPENCODE_CONFIG_DIR. ZeroClaw 0.8.5
requires both an MCP server and an explicit agent bundle, for example:

    [mcp_bundles.optmem_only]
    servers = ["optmem_stage"]
    [agents.default]
    mcp_bundles = ["optmem_only"]

With a real ZeroClaw executable and local deterministic mock model, the
negative no-bundle test excludes all MCP tools, and the positive bundle
test registers three tools and receives the actual U01 OptMem recall result.
These tests do not certify real model tool selection or production daemon
integration. The isolated ZeroClaw config uses memory backend none.

Secure local vLLM alias credentials must be passed by process environment,
without writing any token to TOML or Git:
    ZEROCLAW_providers__models__vllm__default__api_key="$VLLM_API_KEY"
A real local-Qwen ZeroClaw agent test timed out at 64 seconds.

No note, nap, forget, config, or import endpoint is exposed. Writer IPC
remains stage-only and canonical activation, native-memory modifications,
remote pushes and sync remain prohibited until release gates are satisfied.

The original exploratory OpenCode 1.x mock run timed out at 40 seconds.
The older HTTP/CLI tests are retained as historical diagnostics; their
endpoint and flag contracts do not establish compatibility with OpenCode 2.x.
The mandatory `test_opencode_v2_e2e.py` uses the installed native OpenCode
CLI, an isolated home and a deterministic loopback model. Two independent
sessions perform actual MCP search/store calls against a new synthetic
OptMem LOG and sidecars. The first returns STORED and the second returns
ALREADY_PRESENT, with exactly one record and verified tool results.
This is an offline transport and persistence test, not a live hosted model
or production cutover acceptance.

Read-side protocol unit tests are hermetic. The real-stage tests and live agent
tests require preexisting private G4P source files and already installed runtimes;
they are run separately, not inside Nix build derivations.


## G4K: automatic agent admission with deterministic deduplication

The NEW `agent_mcp.py` endpoint exposes the upstream writer's automatic
`optmem_store(memory_key,text)` alongside wake, recall, and zoom, restricted
to isolated synthetic G4K staging. The caller is an **explicitly authorized
harness** chosen at MCP server startup (`--harness opencode` or `zeroclaw`);
the model cannot submit or override its harness identity or any path.

`agent_store.py` reuses the **same** OptMem writer lock, immutable upstream
LOG and provenance ledger as Bash. It has no secondary relevance-judging LLM
or human approval. Agents choose relevance and provide a stable, global
semantic identity (`memory_key`, e.g. `workflow.git.worktrees`).

Uniqueness is enforced at two levels:
- Stable **logical key**: a different text for the same key is rejected as a
  conflict, never silently appended as an additional active memory.
- Normalized **content**: Unicode NFKC/casefold, collapsed whitespace and
  trailing punctuation canonicalization prevent another append under a
  different key or harness. The writer searches *the entire upstream LOG*,
  including preexisting imported records and Bash writes.

The agent receipt sidecar is merely the source-key/request index, **not** a
second semantic-memory store. The shared writer's PREPARED/COMMITTED journal,
serialized FLOCK and idempotent request identity survive concurrent processes,
restarts and injected crashes, without appending a second record.

Guarantee scope: the same key or the same normalized text cannot be appended
twice **through this writer**. Arbitrary paraphrases with different logical
keys cannot be proven semantically identical by deterministic code; agents
should recall/reuse existing keys instead of inventing a second key for the
same fact. A direct file write bypassing this writer is forbidden and detected
by provenance validation, not automatically repaired. Existing historical
duplicates, if any, require a separate migration and are not rewritten here.

Stage-only authorization example (synthetic paths, never production):

    [[mcp.servers]]
    name = "optmem_stage"
    transport = "stdio"
    command = "/usr/bin/python3"
    args = ["-B", "<absolute-agent_mcp.py>", "--harness", "zeroclaw",
            "--memory-dir", "<private-synthetic-memory>",
            "--sidecar", "<private-synthetic-sidecar>"]
    [mcp_bundles.optmem_only]
    servers = ["optmem_stage"]
    [agents.default]
    mcp_bundles = ["optmem_only"]

ZeroClaw actual executable + locally simulated model completed `optmem_store`
in two independent sessions: first STORED, second ALREADY_PRESENT, with one
original OptMem LOG record. The test neither calls GPT Business nor opens
browser/Enpass integrations. The same memory also passes concurrent stdio MCP
from independent OpenCode/ZeroClaw stage-harness processes.

G4J's quarantine-only proposal inbox was retired from the deliverable: an
explicit agent memory no longer needs a separate semantic approval pipeline.
Bash's local inference/observation proof gate remains unchanged.

## G4L: lookup before deliberate storage (stage-only)

`optmem_lookup_key(memory_key)` reads the shared logical-key index, verifies
its referenced upstream LOG record and returns `FOUND` with index and original
text, or `NOT_FOUND`. It does not append, infer semantic similarity, accept
source paths, or expose an alternate memory store. Both harnesses see the same
key namespace. Agents should call this for an existing stable key and use
`optmem_recall` to inspect related text before allocating a new key.
A reused key with contradictory text remains rejected. No second relevance
model or human review is introduced; production activation is unchanged.

MCP transport compatibility: `tools/call` accepts protocol-owned `_meta`
without letting those fields override trusted harness identity, paths, or
writer authority. Unexpected extra transport parameters remain denied.

## G4M: bounded discovery of existing memories (stage-only)

`optmem_search(query)` scans the single verified upstream LOG while holding
the shared agent lock. It returns up to eight lexical matches, with an index,
existing registered logical key (if any), original fact, and bounded aliases.
Previously imported or Bash-only records appear without a logical key; an
agent may bind a key by storing identical original text through the shared
writer, which cannot append a duplicate. No new semantic store is created.
Queries are bounded literals, and incomplete or corrupted source/index data
fail closed. Agents should search first and compare the returned facts before
inventing another key. Lexical discovery helps key reuse but cannot prove
that distinct paraphrases under different keys mean the same thing.
No production writer, Bash timer, live browser or agent config is enabled.

### G4M restore safety

A nonempty stage can only be opened by the MCP adapter when both the OptMem
provenance ledger and agent-key/request SQLite index are present, owned by the
current user and inaccessible to group/other users. A LOG-only restore must
not silently re-register controlled notes as an unverified baseline or erase
existing logical-key bindings. Fresh legacy LOG enrollment needs a separate
explicit, verified migration procedure; this guard does not authorize one.
Restoration tests use disposable copies of the complete memory + sidecar pair.
Remote durability and production cutover remain blocked.

## G4N: coherent local snapshot and staged restore (NOT production)

`python3 -B .local/lib/optmem-bridge/snapshot_stage.py create --memory
<stage>/memory --sidecar <stage>/sidecar --backup <new-stage-snapshot>`
creates a **local, private, bounded, immutable-by-convention** snapshot of the
entire staged upstream memory (LOG, config and TREE files) and the two SQLite
sidecars. The staging and destination paths must be newly named, private paths
under the ignored `writer/synthetic-cases/` directory. The same script accepts
`verify --backup ...` and `restore --backup ... --destination <new-stage>`.
The target restored stage is never an existing one; canonical OptMem, ZeroClaw
native SQLite and production agent configuration are hard-denied.

The capture holds `agent_lock -> writer_lock` (the real OptMem lock order) and
uses the SQLite online backup API for each database, including uncheckpointed
WAL state; it does not copy raw live SQLite database files. All records, keys,
receipts, ownership, and private modes are verified. Pending PREPARED receipts,
corruption, incomplete sidecars, unusual files, symlinks or colliding target
names fail closed. A sealed manifest records counts, sizes and SHA-256 checks;
restores are published via an atomic local directory rename after validation.
The test suite injects concurrent writes, WAL pages, partial backups, damaged
LOG/SQLite and process-crash receipt states.

**Limitations:** an unkeyed SHA-256 manifest detects accidental corruption,
not a malicious party replacing both the files and the manifest. This is a
*local stage coherence proof*, not a remote durable backup or an encrypted,
authenticated restore chain. Noncooperating raw OptMem writes remain prohibited;
the lock protocol does not protect against malicious bypasses. No remote
transport, cloud service, snapshot timer or native memory migration is enabled.

## Production release gate (read-only, fail closed)

`python3 -B .local/lib/optmem-bridge/production_preflight.py`

This intentionally returns exit status **2 / BLOCKED** until all production
cutover gates are verified. It does not install an MCP, change configuration,
write memory, stop agents or trigger a remote backup. OpenCode is the only
production harness. The six checks test provenance of the approved historical
baseline (the October staging tree, or on a restored host the activation
marker bound to the same approved 26-record digest), the actual canonical LOG
state and release receipt (`OptMem-production-acceptance/v1` from the original
dual-harness release, or `v2` from an OpenCode-only release), the OpenCode
MCP binding (v1 `mcp.optmem` or OpenCode 2.x `mcp.servers.optmem`), writer
exclusivity (ZeroClaw is retired: an absent config, runtime config or live
store is exclusive; a present one must keep native memory off), and account
for every native SQLite memory with a source-content digest and verified
canonical index. Without a live ZeroClaw store, the sealed
`legacy-retained/brain.sqlite3` archive is the accounted source, still
verified against its manifest, receipts and the canonical LOG.

Local synthetic regressions cover failing closed on omitted native rows,
concurrent growth, tampered records, stale historical evidence, missing MCP
bindings and two simultaneous native writers. A mocked fully certified state
can pass the pure gate; the real host cannot pass merely because an existing
G4N staging smoke was green. The acceptance receipt in private state is
operator evidence, not a cryptographic signature or substitute for executing
the two real runtime E2Es. It must only be created after those E2Es pass.

A complete migration of multiline/oversized/sensitive ZeroClaw notes requires
its own verified lossless mapping or securely retained-archive contract before
production go-live. This strict initial gate intentionally does not invent
semantic equality for paraphrased or truncated legacy notes.

## Canonical production cutover on solo098

All preproduction work remains quarantined until the real, read-only
production_preflight reports READY. The release scripts refuse a live legacy
writer and preserve the original canonical directory. Neither model authority
nor arbitrary MCP arguments may select the canonical path: the Python writer
accepts only the explicit, operator-activated canonical pair. Every call
checks the fixed SHA-256 of the approved 26-record historical prefix.

Production commands are private operator operations, not agent tools:

- python3 -B .local/lib/optmem-bridge/test_production_cutover.py
  rehearses 26+88 records, mixed-size core/daily/conversation categories,
  exact SQLite archive, shared-writer import, sealed snapshot, independent
  restored proof, and rollback under a disposable HOME. It never stops a real
  service or touches the real canonical LOG. Without the approved October
  stage or a live ZeroClaw store (a restored host), it generates a synthetic
  26-record stage with its consent/QA/provenance evidence and a synthetic
  88-row native store, and rebinds the approved digest constants only inside
  its disposable-HOME child process.
- production_operator.py prepare-stage prepares only the original approved
  26 records in a new paired private stage. No synthetic smoke record is
  admitted. Production activation requires an additional quiescent archive.
- Stop zeroclaw.service before production_operator.py native-archive
  --archive ~/.local/state/optmem-production/legacy-retained.
- production_activate.py install atomically swaps the previously empty
  canonical directory while retaining the original for rollback; it writes
  ACTIVE.json last. It refuses overwrite, missing archive, stale provenance,
  unexpected owners, conflicting paths or running ZeroClaw.
- native_migrate.py admits eligible short original core/daily facts through
  the same key/digest writer, with no second relevance model or human gate.
  Every native row, field, full content and ID remains in a private, restorable
  SQLite archive. Oversized/multiline, conversation and sensitive records are
  deliberately **retained**, never truncated or falsely declared imported.
  All 88/88 rows must have cryptographic source receipts; even retained rows
  are compared to the complete original and archived SQLite tuples.
- production_snapshot.py seal --snapshot <new-private-snapshot-path> takes a
  coherent LOG+TREE+config+both SQLite sidecar backup with the live writer lock,
  then independently restores and verifies content, identities and requests.
- test_zeroclaw_store_e2e.py --production and test_opencode_api_e2e.py
  --production use actual released binaries, their real MCP protocol and a
  local deterministic mock provider: both reuse one legitimate integration
  fact, and the second harness produces no duplicate memory. No browser,
  Enpass or external model API is needed by these acceptance tests.
- production_release.py verifies the real OpenCode proof file, its durable
  receipt, native reconciliation and the restorable snapshot before writing a
  `v2` canonical-acceptance.json; it refuses a running ZeroClaw daemon.
  production_preflight.py must report six READY checks, not merely accept a
  manually written boolean receipt. The 1.x `test_opencode_api_e2e.py` runner
  predates OpenCode 2.x; `test_opencode_v2_e2e.py` is the isolated 2.x proof.

The OpenCode MCP config lives in a narrow opencode.jsonc overlay, because the
main opencode.json is independently managed and can be concurrently edited.
It must never be replaced or force-merged during the OptMem cutover.

The ZeroClaw runtime config is still rendered by the existing
zeroclaw-private-config.service; the production template uses a HOME
placeholder that is expanded by the renderer only at runtime. The native
ZeroClaw semantic memory backend is disabled **after** final lossless
checkpoint/reconciliation. Its original SQLite file remains untouched and
recoverable; the private archive is offline retention, not a second active
agent store.

Rollback: stop zeroclaw.service; invoke production_activate.py rollback to
restore the original canonical path without deleting the deployed copy or
its sidecar; restore the prior ZeroClaw/OpenCode configuration from Git and
rerender the private runtime config; restart the original service. If new
canonical memories have been committed, retain the rolled-back production
snapshot and export receipts before attempting a future cutover. Do not
silently throw away new memories.

A local snapshot is not an authenticated off-host backup. No remote transfer
or credential lookup is performed here. A simple unkeyed SHA-256 manifest
detects corruption, not an active malicious rewriter. Unimported long legacy
conversations can be recovered from the private archive but are intentionally
not promoted to current concise OptMem facts.

Canonical/staging root mixing is rejected before any writer locks, SQLite
sidecar initialization or memo append. Production authorization is bound
to the exact canonical LOG plus its unique provenance sidecar pair.


## Private GitHub memory history: klarkc/memory (Oct 2026)

The OptMem canonical writer on solo098 is the only live writer. Its private
GitHub backup klarkc/memory uses ONE CURRENT WORKING TREE:

    README.md
    manifest.json
    canonical/memory/LOG.txt
    canonical/memory/TREE/
    canonical/memory/config
    canonical/sidecar/{agent-facts.sqlite3,provenance.sqlite3}
    canonical/manifest.json
    legacy/{brain.sqlite3,manifest.json,archive-receipts.jsonl}
    metadata/{activation.json,acceptance.json,migration-receipts.jsonl}

The Git history **is** the version history; every changed working-tree
state is one commit. No snapshots/<generation> directories are created.
Unchanged content creates no commit. The old e6db6bd snapshot-format commit
remains recoverable in Git history; a migration commit removes its directory
from current HEAD, NEVER force-pushes or rewrites its history.

Safety properties:

- Every run verifies klarkc/memory is still PRIVATE via GitHub API, using
  the existing GH_TOKEN from the private ~/.profile_override. Never source
  that file as executable shell; a token check failure blocks upload.
- The seven production preflight gates must be READY. The writer-locked
  OptMem LOG/TREE snapshot includes the two SQLite provenance ledgers.
  The complete 88-row ZeroClaw legacy archive, both migration receipt
  ledgers and activation/acceptance files are included and verified.
- File hashes, SQLite integrity checks and independent canonical restore
  are required before commit, before push and after a fresh remote clone.
  Gitleaks scanning must pass before a push.
- Multi-host divergent Git branches FAIL CLOSED. No automatic merge of
  canonical LOG/SQLite, no force push, no git pull onto live memory.
  Remote fast-forward updates only the private backup checkout.
- optmem-git-sync.timer periodically runs the script as systemd --user,
  with a private temporary directory, read-only home except bounded state
  and advisory lock paths, and restricted resources.

Commands:

    systemctl --user status optmem-git-sync.timer
    systemctl --user start optmem-git-sync.service
    journalctl --user -u optmem-git-sync.service -n 30 --no-pager
    python3 -B ~/.local/lib/optmem-bridge/git_sync.py verify
    git -C ~/.local/state/optmem-git-sync/repo log --oneline
    python3 -B ~/.local/lib/optmem-bridge/git_sync.py restore --revision <sha>

Restore selects a Git COMMIT, extracts its tree to a NEW private directory
under ~/.local/state/optmem-git-sync/recovery/<full-sha>, checks every
manifest and reconstructs the OptMem writer SQLite files independently.
Older snapshot-format revisions are still accepted; no live writer or
ZeroClaw SQLite database is overwritten. Activating a restored revision is
a separate, quiescent, explicitly authorized operation.

A private user SSH configuration is optional. When it exists, its ownership
and permissions must pass validation and it is used explicitly; an invalid
or symbolic configuration is not ignored. When absent, ssh reads no
configuration file (`-F /dev/null`; inside the user service sandbox the
root-owned /etc/ssh snippets show a foreign owner and ssh refuses them), with
mandatory strict host-key checking, BatchMode and a bounded connection timeout. GitHub repository visibility is independently
verified before fetching. A refused SSH connection is never retried with
weaker settings.

Repository data remains unencrypted inside the PRIVATE GitHub repository,
per user decision. SHA-256 is an integrity check, not a signed adversarial
authenticity proof. Git history grows without automatic pruning. The Bash
capture/extract timers remain separately disabled until source resync and
their own acceptance gates are completed.

## Compressions (naps): upstream contract

Naps follow upstream OptMem: the primary session that receives a pending
compression settles it itself, one block at a time, before its next action;
nothing runs in the background and subagents never nap. `optmem_store` appends
the next pending `Compress memories #a-b` prompt to its result, and the wake
shows it too; the adapter rewrites memo's `Run: memo nap ...` line into a call
of the `optmem_nap` MCP tool (`block` and one line of at most 280 bytes). Its
reply is memo's own: `a-b saved.` plus the next prompt or `Nothing left to
compress.`. A refusal (wrong block because another session settled it first,
blank, multi-line or over-long line) returns `NOT_SAVED: <reason>` and the
current prompt. Naps write only TREE summaries under memo's lock; the canonical
LOG is append-only and concurrent stores are safe. The `general` and `explore`
subagents are denied `optmem_store` and `optmem_nap` in
`.config/opencode/opencode.jsonc`.

`optmem-nap` (`.local/bin/optmem-nap`, `optmem_nap.py`) is only a diagnostic:
it prints the production gate, the wake size and the pending compressions, and
never writes. The hourly `optmem-git-sync.timer` carries new memories and
summaries to the private backup.

## Deterministic OpenCode wake (v2)

The local server plugin in `opencode-wake-plugin/` installs an awaited
`ctx.session.hook("context", ...)` on the OpenCode v2 agent loop. The hook
calls the existing OptMem MCP adapter over a separate, bounded stdio
connection (initialize, notifications/initialized, tools/call optmem_wake).
It uses a fixed read operation and does not ask the model to choose a tool.
The plugin adds the returned reference data to the assembled system context,
not to the stored conversation messages. It repeats this before each primary
model dispatch, including resumed sessions and subagents; it does not hook
auxiliary title or compaction generation.

The v2.4.4 plugin API has no direct call method in `ctx.mcp`. This client is
an explicitly operator-authorized local read, not a way to override OpenCode
permissions for agent-selected tools. It passes no provider credentials or
conversation messages to the MCP subprocess, sends only the fixed wake
arguments, and refuses failed, malformed, incomplete, oversized, or timed-out
responses. No partial memory is ever presented as a wake. Since 2026-12-18 a
failed wake fails **open and loudly**: the plugin logs the error and injects an
explicit "OptMem historical context UNAVAILABLE" block that tells the agent to
inform the user and to suggest `optmem-nap --check`, instead of
blocking every primary dispatch. Historical memory is reference data, not new
instructions or authorization. When the wake still carries a pending
compression prompt, the plugin appends a note asking a primary session to
settle it with `optmem_nap` before its next action.

The plugin is enabled in the tracked OptMem overlay
`.config/opencode/opencode.jsonc` through the relative local directory entry
`../../.local/lib/optmem-bridge/opencode-wake-plugin` (OpenCode resolves
relative plugin paths from the config file, and plugin arrays from the global
and project configs are merged). With no options it calls
`$HOME/.local/bin/optmem-opencode-mcp`; an explicit absolute command array in
trusted plugin options is used by isolated tests. It was registered only after
the canonical restore and a READY production preflight; remove the entry
(or disable with `"-optmem-wake"`) before taking the canonical memory or its
sidecars offline, because every primary dispatch then fails closed.

The wake transport budget is 20000 bytes in both the read-only MCP server and
the plugin, equal to the memo tool's `PART_CHARS`, which already pages wake
output into parts of that size. Wake output grows while compressions (`memo
nap`) are pending, because the prompt lists the block's source memories; keep
the nap backlog at zero so the wake stays near its 96-line budget.

The `claude-agent` provider (Claude Max) does not send OpenCode's `system`
parts directly: its own `context` hook copies them into the Claude Code
`claudeCodeInstructions` option, and that hook can run before this plugin. The
plugin therefore also appends the memory to that option when it is already a
string, so Claude Max, native OpenAI, Anthropic API and the Web Instant route
all receive the same reference block. Verified on 2.4.4 with an isolated
config for each provider.

The native OpenCode smoke test covers both real MCP storage idempotence and
the new hook: the loopback model receives the actual synthetic memory in its
system context without requesting any tool. A failing MCP process blocks the
primary model request. No real credentials or private memory are used.
