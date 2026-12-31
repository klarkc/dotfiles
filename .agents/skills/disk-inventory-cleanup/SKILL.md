---
name: disk-inventory-cleanup
description: Inventory Linux disk usage and perform separately approved repository cleanup and legacy recovery purge. Use for disk-space audits, Btrfs accounting, Git worktree inventory, and optional approved collectors. Exclude the home repository itself.
---

# Skill: disk-inventory-cleanup

Inventory disk usage and clean only the repository paths or legacy recovery
trees explicitly approved by the operator. Never elevate privileges, schedule
cleanup, remove worktrees or branches, stash, reset, or rewrite history.

## Accepted repository cleanup risk

The operator accepts that repository targets and contents are **not**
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

Present every repository path, discovery gap and excluded worktree. Display
every proposed recovery tree as `SERÁ APAGADO: <exact path>`, including its
age and logical size, and flag trees younger than 15 days as requiring a
one-time retention exception. Clearly state that legacy `.env.local` copies
inside approved recovery trees are also to be deleted. Obtain separate
approval of the displayed list before applying. An implementation request is
not approval of a generated list.

```sh
python3 "$SKILL_DIR/scripts/disk-cleanup.py" --apply --plan "$PRIVATE_PLAN"
```

The executor runs `git clean -fdx -e '.env.local'` once per approved
repository, without a dry-run, plan hash, host check, fingerprint or
revalidation. It records outcomes in a private fsync'd journal. Do not call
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

Collectors require explicit inclusion and approval; they are not implicitly
authorized by cleanup approval. Keep plans and reports private, and measure
actual free-space changes after applying. Logical sizes are not guaranteed
physical savings on Btrfs.
