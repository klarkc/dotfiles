---
name: disk-inventory-cleanup
description: Inventory Linux disk usage, diagnose full filesystems and oversized repositories, and propose or perform explicitly authorized disk cleanup. Use for disk-space audits, Btrfs space accounting, repeated SDK/build/cache artifacts, Git repository and worktree cleanup, and devenv/Nix garbage collection. Always inventory first; never delete, stash, relocate, prune or collect garbage without separate operator approval covering the current plan. Exclude the home repository itself, including when dotfiles are checked out directly in HOME.
---

# Disk inventory and authorized cleanup

**Repository cleanup is disabled.** A new candidate can appear between the
last revalidation and `git clean -fdx` and be deleted without approval. The
executor blocks before relocating or deleting repository data. Do not bypass
this safeguard with an older executor, manual Git commands or ad-hoc scripts.
Recovery-tree deletion also remains disabled.

## Inventory and plan

Use the designated Linux terminal or remote connector on the intended machine;
verify hostname and filesystem. An inventory is read-only. Never elevate
privileges, change services, schedule work or bypass a denied operation.
Resolve `SKILL_DIR` from this skill. Supply actual source and CI roots with
repeated `--root` options; otherwise the executor uses existing `HOME/Sources`
and `HOME/Documents`. Never target HOME itself.

Measure the filesystem with `df -B1`, and on Btrfs with `btrfs filesystem
usage /` and, where appropriate, `btrfs filesystem du -s`. Use bounded,
cross-filesystem-safe `du` scans on approved paths. Do not traverse mounted
client drives, symlinks, credentials or unrelated private data. Distinguish
logical bytes from compressed physical allocation and shared extents. Check
Nix GC roots and profile generations read-only. Do not add overlapping sizes.

**Anti-drift:** worktrees are inventory units, not deletion targets. Propose
repository cleanup only through the bundled executor's `git clean -fdx`
operation; estimate removable bytes only from its classified reproducible
candidates, not whole worktree sizes. Preserve branches and worktrees unless
separately approved; this executor never removes either.

Generate the exact plan with the mandatory executor in `--dry-run` mode.
Prepare a private, ignored directory outside all cleanup roots, respecting
`XDG_STATE_HOME`; do not publish its contents. For example, once its parent
has been verified private and ignored:

```bash
umask 077
run=$(mktemp -d "${XDG_STATE_HOME:-$HOME/.local/state}/disk-inventory-cleanup/plan.XXXXXXXX")
python3 "$SKILL_DIR/scripts/disk-cleanup.py" --dry-run \
  --root "$HOME/Sources" > "$run/plan.json"
sha256sum "$run/plan.json"
```

Create the parent directory privately beforehand if needed. The plan is JSON
on standard output; redirect it to the private file and retain its exact
SHA-256. Dry-run does not perform cleanup or write recovery state. The executor
classifies candidates as reproducible deletion, relocation or blocked;
inspect the classifications and evidence before proposing approval. An ignore
rule alone does not prove reproducibility. Treat paths as data, not shell code.
Review discovery errors, nested repositories, excluded paths, skipped targets
and registered worktrees outside the roots; disclose gaps.

Names, tracked build rules and generated headers alone are insufficient to
exclude local additions. The classifier can prove only a narrow case: a
top-level `.devenv.flake.nix` or `.pre-commit-config.yaml` regular file whose
exact bytes and mode match the same tracked blob in both HEAD and the Git
index. It also checks ownership, link count, extended attributes and stable
file metadata; the plan records the source path, commit and blob. It can also
prove a flat top-level `coverage` directory containing only `lcov.info`,
`coverage-final.json`, `clover.xml` or `cobertura-coverage.xml`, provided every
file meets the same proof and the directory passes its own checks. An extra
entry, subdirectory or unproved file preserves the entire directory. All other
otherwise safe candidates are classified for preservation. Classification is
not authorization or proof that application is currently available.
Do not claim unproved candidates are deletable or override the classification.
Preserve writable Android SDK additions, AVD data, environment
files, local overrides, database and service state, non-seed storage,
credentials, non-regenerable evidence, and anything not positively classified.
Never delete a nested repository to make its parent clean.

The plan reports recovery trees within retention and expired trees blocked or
included for deletion. If a future implementation includes any deletion,
display each exact planned tree prefixed `SERÁ APAGADO:` when presenting it.
**Currently recovery deletion is disabled:** ownership, mode, activity and
fingerprints do not establish exclusive access against concurrent writers.
Expired trees are blocked and remain intact, even if an older plan lists them
for deletion. Report their footprint separately; relocation is not disk saving.

Present exact roots and eligible repositories, classified logical deletion
estimate, relocation and blocked data, physical-space uncertainty, skipped
repositories, recovery decisions and any collectors. Include the private plan
path and SHA-256. **Stop and obtain separate explicit approval of that exact
plan before applying it.** A general cleanup request, prior approval or an
inventory is not approval of a new plan.
`estimated_removable_logical_bytes` is zero while repository cleanup is
disabled; `potential_reproducible_logical_bytes` is an informational
classification, not currently actionable savings.

To include collectors, add `--gc-project <discovered-devenv-project>` to the
dry-run. This explicitly proposes both `devenv gc` and `nix-collect-garbage -d`,
including loss of old profile generations and rollback options. Without this
option neither collector is authorized. Do not run either independently as
part of this workflow.

## Apply only the approved plan

Use the same state directory in planning and application, if overriding the
default. Pass the approved plan file and its exact hash:

```bash
python3 "$SKILL_DIR/scripts/disk-cleanup.py" --apply \
  --plan "$run/plan.json" --plan-sha256 "<approved-sha256>"
```

`disk-cleanup.py` is the only cleanup CLI; `clean.py` is an internal helper,
not an alternate execution route. Do not create ad-hoc cleanup scripts. The
executor rechecks the plan hash, hostname, discovery, HEAD, tracked status and
diffs, activity and candidates. Material changes or newly eligible
repositories require a new plan and approval. An approved skip remains a skip.
The same activity rules apply at planning and application: processes, active
devenv services, Git operations and changes in the past 24 hours block a
repository. Process visibility can be incomplete; skip uncertain targets.

Preserve staged and tracked work and all existing stash recovery refs. Never
stash, reset, remove branches, remove or prune worktrees, or rewrite history.
Currently, apply reports repositories with candidates as blocked and performs
neither relocation nor `git clean`. It keeps a private fsync'd journal; check
the results and reconcile partial outcomes before any retry. A planned
collector is skipped when repository cleanup is blocked. The executor also
skips a repository with an existing cleanup evidence note rather than risk
losing it.

If repository mutation is safely re-enabled in the future, each touched
repository must receive an exclusively created evidence note listing deleted
and relocated entries, recovery location and report. It must state that
recovery is eligible for deletion after the stated date only in an approved
plan. Keep reports and stash recovery refs indefinitely.
Fifteen days is a minimum retention threshold, not automatic authorization.
Trees expiring after planning are not approved by that plan; unverifiable
exclusive access blocks deletion regardless of age or approval.

Collectors, if explicitly planned, run only after repository operations and
activity checks; inspect the private collector log and stop on failure. Never
use sudo or manually delete Nix store paths. Run the complete skill test suite
after changes to its rules.

## Verify and report

Remeasure disk and Btrfs allocation and report actual before/after free bytes,
repository outcomes, skipped and blocked items, recovery footprint, collector
results and any incomplete verification. Logical deletion estimates are not
guaranteed physical savings. Keep plans, journals and recovery files private;
do not commit them. Restore individual recovery entries only after checking
for destination conflicts and with separate approval. Apply any existing stash
only with separate approval. Never represent a partial or unknown outcome as
completed cleanup.
