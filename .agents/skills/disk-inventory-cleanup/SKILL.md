---
name: disk-inventory-cleanup
description: Inventory Linux disk usage and perform separately approved repository cleanup and legacy recovery purge. Use for disk-space audits, Btrfs accounting, Git worktree inventory, and optional approved collectors. Exclude the home repository itself.
---

# Skill: disk-inventory-cleanup

Inventory disk usage and clean only the repository paths or legacy recovery
trees explicitly approved by the operator. Never elevate privileges, schedule
cleanup, remove worktrees or branches, stash, reset, or rewrite history.

## Accepted repository cleanup risk

The operator accepts that repository identity and contents are **not**
revalidated after approval. Another checkout can occupy a listed path, and new
or changed untracked or ignored files can be permanently deleted. This is not
an exclusive or lossless operation. The exact-name `.env.local` exception is
preserved at every depth; no other ignored or untracked path is protected.

Resolve `SKILL_DIR` from the skill's location. Inventory disk and Btrfs usage
read-only first. Supply actual roots below HOME with `--root`; HOME itself is
never a discovery target. Use `--recovery-root` only for an explicitly
reviewed legacy recovery root. The following writes a private plan outside
the cleanup roots, without previewing individual Git candidates:

```sh
python3 "$SKILL_DIR/scripts/disk-cleanup.py" --dry-run \
  --root "$HOME/Sources" > "$PRIVATE_PLAN"
```

Present every eligible repository path, every skipped repository and its
reason, discovery gap and excluded worktree. Display
every proposed recovery tree as `SERÁ APAGADO: <exact path>`, including its
age and logical size, and flag trees younger than 15 days as requiring a
one-time retention exception. Clearly state that legacy `.env.local` copies
inside approved recovery trees are also to be deleted. Obtain separate
approval of the displayed list before applying. An implementation request is
not approval of a generated list.

```sh
python3 "$SKILL_DIR/scripts/disk-cleanup.py" --apply --plan "$PRIVATE_PLAN"
```

By default the planner skips repositories with ongoing activity or changes in
the last 24 hours; it checks tracked, untracked and ignored paths by metadata,
without reading working-file contents. The executor rechecks activity before
each clean and records every skip and its reason. Incomplete activity
visibility for a same-user process or an unknown process owner also causes a
skip. Permission-denied details of processes belonging only to other users
are excluded from process inspection; activity by those processes can be
missed. `--active-window-hours <hours>` changes the
lookback; zero disables only the time window, not ongoing activity checks.
`--include-active` disables both checks and must be visible in the approved
plan. These options are supplied when planning, not applying.

The executor runs `git clean -fdx -e '.env.local'` once per approved
eligible repository, without a Git dry-run, plan hash, host check, identity
check or content fingerprint. It records outcomes in a private fsync'd journal. Do not call
`git clean` directly or substitute another command. Never automatically retry
an unknown outcome.

## Legacy recovery trees

Purging recovery trees is separate from repository cleanup and requires each
tree in the approved plan. Check identity and metadata again before deletion;
skip changed trees, symlinks, mounts, and unverified data. Preserve logs,
journals and cleanup notes; if evidence cannot be separated safely, skip the
tree. The one-time request may include named legacy trees younger than 15 days
only when the exception is visible in the plan and explicitly approved. New
repository cleanups create no recovery trees.

By default the plan includes `devenv gc` for every discovered project with a
real `devenv.nix`, followed once by `nix-collect-garbage -d`. These commands
can remove old profile generations and rollback options. Present every
collector project and the global command alongside the plan, and require the
operator to explicitly approve them; approval of repository cleanup alone
does not authorize collectors. Use `--no-gc-project` during `--dry-run` to
omit both collectors, or `--gc-project <path>` to select one discovered
project. A failed repository cleanup, active build or project activity blocks
collectors; stop on collector failure. Skipped recovery trees do not block
otherwise eligible collectors.

Earlier plans cannot be applied after this policy change; generate and
approve a new plan. Keep plans and reports private, and measure actual
free-space changes after applying. Logical sizes are not guaranteed physical
savings on Btrfs.
