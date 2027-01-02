"""Approved repository cleanup and separately approved legacy recovery purge."""
import hashlib
import json
import math
import os
from pathlib import Path
import shutil
import stat
import subprocess
import tempfile
import time
from types import SimpleNamespace

import clean
import inventory

POLICY = "Repository identity and contents are not revalidated; data may be irrecoverably deleted."


def is_btrfs_subvolume(path, entry):
    """Btrfs subvolume roots use inode 256; other filesystems may also use it."""
    if not stat.S_ISDIR(entry.st_mode) or entry.st_ino != 256:
        return False
    try:
        result = subprocess.run(["stat", "-f", "-c", "%T", "--", str(path)],
                                capture_output=True, text=True, check=True, timeout=30)
    except (OSError, subprocess.SubprocessError) as exc:
        raise ValueError("cannot verify recovery filesystem type") from exc
    kind = result.stdout.strip()
    if not kind or kind.startswith("UNKNOWN"):
        raise ValueError("cannot verify recovery filesystem type")
    return kind == "btrfs"


def recovery_row(tree, timestamp):
    """Record metadata of one recovery tree; never read the recovered contents."""
    tree = Path(tree)
    entries = []
    size = 0
    evidence = []
    device = tree.lstat().st_dev

    def visit(path):
        nonlocal size, evidence
        st = path.lstat()
        if (stat.S_ISLNK(st.st_mode) or st.st_dev != device or path.is_mount() or
                is_btrfs_subvolume(path, st)):
            raise ValueError("recovery contains symlink, mount or possible Btrfs subvolume")
        if not (stat.S_ISREG(st.st_mode) or stat.S_ISDIR(st.st_mode)):
            raise ValueError("recovery contains unsupported file type")
        rel = path.relative_to(tree).as_posix()
        if stat.S_ISREG(st.st_mode):
            size += st.st_size
            name = path.name.lower()
            if ("cleanup" in name and name.endswith(".md")) or name.endswith((".jsonl", ".log")):
                evidence.append(rel)
        entries.append([rel, st.st_dev, st.st_ino, st.st_mode, st.st_uid, st.st_gid, st.st_nlink, st.st_size,
                        st.st_mtime_ns, st.st_ctime_ns])

    visit(tree)
    for directory, dirs, files in os.walk(tree, followlinks=False,
                                          onerror=lambda error: (_ for _ in ()).throw(error)):
        dirs.sort()
        parent = Path(directory)
        for name in sorted(dirs + files):
            visit(parent / name)
    fingerprint = hashlib.sha256(json.dumps(entries, ensure_ascii=True).encode()).hexdigest()
    return {"path": str(tree), "timestamp": timestamp,
            "expired": time.time() >= timestamp + 15 * 86400,
            "logical_bytes": size, "fingerprint": fingerprint, "evidence": evidence}


def preserve_evidence(tree, paths, run):
    """Copy evidence out of an approved tree, verifying source stability."""
    if not paths:
        return None
    destination = Path(tempfile.mkdtemp(prefix="evidence-", dir=run))
    for name in paths:
        relative = Path(name)
        if relative.is_absolute() or any(part in ("", ".", "..") for part in relative.parts):
            raise ValueError("invalid evidence path")
        source = tree / relative
        target = destination / relative
        target.parent.mkdir(parents=True, exist_ok=True, mode=0o700)
        source_fd = os.open(source, os.O_RDONLY | os.O_NOFOLLOW)
        try:
            before = os.fstat(source_fd)
            if not stat.S_ISREG(before.st_mode):
                raise ValueError("evidence is not a regular file")
            out_fd = os.open(target, os.O_WRONLY | os.O_CREAT | os.O_EXCL | os.O_NOFOLLOW, 0o600)
            with os.fdopen(os.dup(source_fd), "rb") as inp, os.fdopen(out_fd, "wb") as out:
                source_hash = hashlib.sha256()
                while chunk := inp.read(1024 * 1024):
                    source_hash.update(chunk)
                    out.write(chunk)
                out.flush()
                os.fsync(out.fileno())
            after = os.fstat(source_fd)
            if (before.st_dev, before.st_ino, before.st_size, before.st_mtime_ns, before.st_ctime_ns) != (
                    after.st_dev, after.st_ino, after.st_size, after.st_mtime_ns, after.st_ctime_ns):
                raise ValueError("evidence changed while copying")
            if target.stat().st_size != before.st_size:
                raise ValueError("evidence copy has wrong size")
            with target.open("rb") as copied:
                if hashlib.file_digest(copied, "sha256").digest() != source_hash.digest():
                    raise ValueError("evidence copy differs")
            parent = target.parent
            while parent.is_relative_to(destination):
                parent_fd = os.open(parent, os.O_RDONLY | os.O_DIRECTORY | os.O_NOFOLLOW)
                try:
                    os.fsync(parent_fd)
                finally:
                    os.close(parent_fd)
                if parent == destination:
                    break
                parent = parent.parent
        finally:
            os.close(source_fd)
    return str(destination)


def activity_reason(repo, window_hours):
    """Detect ongoing or recent activity without reading working-file contents."""
    try:
        active = clean.process_activity(repo) or clean.devenv_services(repo)
        if active:
            return active
        gitdir = clean.gitdir(repo)
        if not gitdir.is_absolute() or not gitdir.is_dir():
            return "Git directory unavailable"
        if any((gitdir / marker).exists() for marker in clean.IN_PROGRESS):
            return "Git operation in progress"
        if window_hours == 0:
            return None
        cutoff = time.time_ns() - int(window_hours * 3600 * 1_000_000_000)

        def recent(path):
            info = path.lstat()
            return info.st_mtime_ns >= cutoff or info.st_ctime_ns >= cutoff

        for path in (gitdir / "HEAD", gitdir / "index", gitdir / "logs/HEAD"):
            try:
                if recent(path):
                    return "recent Git activity"
            except FileNotFoundError:
                continue
        if recent(repo):
            return "recent worktree activity"
        for directory, dirs, files in os.walk(repo, followlinks=False,
                                              onerror=lambda error: (_ for _ in ()).throw(error)):
            parent = Path(directory)
            dirs[:] = [name for name in dirs if name != ".git"]
            for name in dirs + files:
                if name == ".git" and parent == repo:
                    continue
                path = parent / name
                if path.is_mount():
                    return "cannot verify activity across a mount"
                if recent(path):
                    return "recent worktree activity"
        return None
    except (OSError, ValueError, RuntimeError, subprocess.SubprocessError):
        return "activity could not be verified"


def make_plan(roots, recovery_roots, gc_project=None, no_gc_project=False,
              window_hours=24, include_active=False):
    if gc_project and no_gc_project:
        raise ValueError("collector project and opt-out cannot be combined")
    if not math.isfinite(window_hours) or window_hours < 0:
        raise ValueError("activity window must be a non-negative finite number")
    home = Path.home().resolve()
    repos, excluded, outside, errors = inventory.discover(roots, home)
    eligible = []
    skipped = []
    for repo in repos:
        reason = None if include_active else activity_reason(repo, window_hours)
        if reason:
            skipped.append({"repo": str(repo), "reason": reason})
        else:
            eligible.append(repo)
    repos = eligible
    recovery = []
    for root in recovery_roots:
        ctx = SimpleNamespace(state=root, run=root / ".never-the-current-run")
        for tree, timestamp in clean.recovery_trees(ctx):
            try:
                recovery.append({**recovery_row(tree, timestamp), "root": str(root)})
            except (OSError, ValueError) as exc:
                recovery.append({"path": str(tree), "blocked": str(exc)})
    projects = [repo for repo in repos if (repo / "devenv.nix").is_file()
                and not (repo / "devenv.nix").is_symlink()]
    if gc_project:
        if gc_project not in projects:
            raise ValueError("collector project must be a discovered devenv repository")
        projects = [gc_project]
    if no_gc_project:
        projects = []
    collectors = {"projects": [str(project) for project in projects], "nix_gc": not no_gc_project}
    return {"version": 4, "risk": POLICY, "repositories": [str(p) for p in repos],
            "skipped_repositories": skipped,
            "activity": {"window_hours": window_hours, "include_active": include_active},
            "recovery": recovery, "collectors": collectors, "discovery_errors": errors,
            "excluded": excluded, "worktrees_outside_scope": outside}


def apply(plan, state):
    if plan.get("version") != 4:
        raise ValueError("unsupported plan version")
    if plan.get("discovery_errors"):
        raise ValueError("plan has discovery errors")
    activity = plan["activity"]
    if (not isinstance(activity, dict) or set(activity) != {"window_hours", "include_active"} or
            not isinstance(activity["include_active"], bool) or
            not isinstance(activity["window_hours"], (int, float)) or
            not math.isfinite(activity["window_hours"]) or activity["window_hours"] < 0):
        raise ValueError("invalid activity policy")
    collectors = plan["collectors"]
    if not isinstance(collectors, dict) or set(collectors) != {"projects", "nix_gc"}:
        raise ValueError("invalid collector plan")
    projects = collectors["projects"]
    if (not isinstance(collectors["nix_gc"], bool) or not isinstance(projects, list) or
            any(not isinstance(project, str) for project in projects) or
            len(projects) != len(set(projects)) or
            any(project not in plan["repositories"] for project in projects) or
            (projects and not collectors["nix_gc"])):
        raise ValueError("invalid collector plan")
    state = state.expanduser().absolute()
    if state.resolve() != state:
        raise ValueError("state directory contains a symlink")
    for target in list(plan["repositories"]) + [row["path"] for row in plan["recovery"]]:
        target = Path(target).absolute()
        if state == target or state.is_relative_to(target) or target.is_relative_to(state):
            raise ValueError("state directory overlaps a cleanup target")
    state.mkdir(mode=0o700, parents=True, exist_ok=True)
    mode = state.lstat()
    if not stat.S_ISDIR(mode.st_mode) or mode.st_uid != os.getuid() or stat.S_IMODE(mode.st_mode) & 0o077:
        raise ValueError("state directory is not private")
    run = Path(tempfile.mkdtemp(prefix="cleanup-", dir=state))
    results = []
    fd = os.open(run / "report.jsonl", os.O_CREAT | os.O_EXCL | os.O_WRONLY | os.O_NOFOLLOW, 0o600)
    with os.fdopen(fd, "w", encoding="utf-8") as journal:
        def record(row):
            journal.write(json.dumps(row, ensure_ascii=True) + "\n")
            journal.flush()
            os.fsync(journal.fileno())

        record({"event": "start", "risk": POLICY})
        env = {k: v for k, v in os.environ.items() if not k.startswith("GIT_")}
        for skipped in plan["skipped_repositories"]:
            row = {"repo": skipped["repo"], "result": "skipped", "reason": skipped["reason"]}
            record({"event": "clean_skipped", **row})
            results.append(row)
        for repo in plan["repositories"]:
            reason = None if activity["include_active"] else activity_reason(Path(repo), activity["window_hours"])
            if reason:
                row = {"repo": repo, "result": "skipped", "reason": reason}
                record({"event": "clean_skipped", **row})
                results.append(row)
                continue
            command = ["git", "clean", "-fdx", "-e", ".env.local"]
            record({"event": "clean_begin", "repo": repo, "command": command})
            try:
                proc = subprocess.run(command, cwd=repo, env=env, capture_output=True, text=True,
                                      errors="replace", check=False)
                row = {"repo": repo, "result": "cleaned" if proc.returncode == 0 else "failed",
                       "returncode": proc.returncode, "stdout": proc.stdout, "stderr": proc.stderr}
            except OSError as exc:
                row = {"repo": repo, "result": "failed", "error": str(exc)}
            record({"event": "clean_finish", **row})
            results.append({k: v for k, v in row.items() if k not in ("stdout", "stderr")})
        for item in plan["recovery"]:
            path = Path(item["path"])
            record({"event": "purge_begin", "path": str(path)})
            try:
                if "blocked" in item:
                    raise ValueError(item["blocked"])
                root = Path(item["root"])
                if (not root.is_absolute() or root.resolve() != root or
                        not path.is_absolute() or path.resolve() != path or
                        path == root or not path.is_relative_to(root) or
                        not path.name.startswith(("recovery", "full-clean-recovery")) or
                        not (path / "repos").is_dir()):
                    raise ValueError("recovery target outside approved root")
                current = recovery_row(path, item["timestamp"])
                if current["fingerprint"] != item["fingerprint"]:
                    raise ValueError("recovery changed after planning")
                evidence = preserve_evidence(path, current["evidence"], run)
                if recovery_row(path, item["timestamp"])["fingerprint"] != item["fingerprint"]:
                    raise ValueError("recovery changed while preserving evidence")
                if evidence:
                    record({"event": "evidence_preserved", "tree": str(path), "destination": evidence})
                shutil.rmtree(path)
                row = {"tree": str(path), "result": "purged", "evidence": evidence}
            except (OSError, ValueError, KeyError) as exc:
                row = {"tree": str(path), "result": "skipped", "reason": str(exc)}
            record({"event": "purge_finish", **row})
            results.append(row)
        operations = [(["devenv", "gc"], Path(project)) for project in projects]
        if collectors["nix_gc"]:
            operations.append((["nix-collect-garbage", "-d"], state))
        repo_failed = any(row.get("repo") in plan["repositories"] and
                          row["result"] in ("failed", "skipped") for row in results)
        for command, project in operations:
            if (repo_failed or clean.active_builds() or
                    (command[0] == "devenv" and clean.process_activity(project))):
                row = {"result": "skipped", "reason": "collector blocked by plan or activity",
                       "collector": command, "project": str(project)}
                record({"event": "collectors_skipped", **row})
                results.append(row)
                break
            record({"event": "collector_begin", "project": str(project), "command": command})
            try:
                proc = subprocess.run(command, cwd=project, env=env, capture_output=True, text=True,
                                      errors="replace", check=False)
                row = {"collector": command, "project": str(project),
                       "result": "completed" if proc.returncode == 0 else "failed",
                       "returncode": proc.returncode, "stdout": proc.stdout, "stderr": proc.stderr}
            except OSError as exc:
                row = {"collector": command, "project": str(project), "result": "failed", "error": str(exc)}
            record({"event": "collector_finish", **row})
            results.append({k: v for k, v in row.items() if k not in ("stdout", "stderr")})
            if row["result"] != "completed":
                break
        record({"event": "finish", "results": results})
    results.append({"result": "report", "path": str(run / "report.jsonl")})
    return results


def main(argv=None):
    import argparse
    parser = argparse.ArgumentParser(description=__doc__)
    mode = parser.add_mutually_exclusive_group(required=True)
    mode.add_argument("--dry-run", action="store_true")
    mode.add_argument("--apply", action="store_true")
    parser.add_argument("--root", action="append", type=Path)
    parser.add_argument("--recovery-root", action="append", type=Path)
    parser.add_argument("--plan", type=Path)
    gc_options = parser.add_mutually_exclusive_group()
    gc_options.add_argument("--gc-project", type=Path, help="collect only this discovered devenv project")
    gc_options.add_argument("--no-gc-project", action="store_true",
                            help="omit both devenv gc and nix-collect-garbage from the plan")
    parser.add_argument("--active-window-hours", type=float, default=24,
                        help="skip repositories changed within this many hours (default: 24; 0 disables the time window)")
    parser.add_argument("--include-active", action="store_true",
                        help="also include active and recently changed repositories")
    parser.add_argument("--state-dir", type=Path, default=Path(os.environ.get(
        "XDG_STATE_HOME", str(Path.home() / ".local/state"))) / "disk-inventory-cleanup" / "cleanup")
    args = parser.parse_args(argv)
    try:
        if args.apply:
            if (not args.plan or args.root or args.recovery_root or args.gc_project or args.no_gc_project or
                    args.active_window_hours != 24 or args.include_active):
                parser.error("--apply requires --plan and does not accept planning options")
            plan = json.loads(args.plan.read_bytes())
            result = apply(plan, args.state_dir.expanduser())
            print(json.dumps({"results": result}, ensure_ascii=True))
            return 2 if any(row["result"] in ("failed", "skipped") for row in result) else 0
        if args.plan:
            parser.error("--plan is only valid with --apply")
        home = Path.home().resolve()
        roots = args.root or [p for p in (home / "Sources", home / "Documents") if p.is_dir()]
        roots = [p.expanduser().absolute() for p in roots]
        if not roots or any(not p.is_dir() or p.resolve() != p or p == home or home not in p.parents
                            or p.is_mount() for p in roots):
            raise ValueError("root must be a real, non-mounted directory below HOME")
        recovery_roots = [p.expanduser().absolute() for p in (args.recovery_root or [])]
        if any(not p.is_dir() or p.resolve() != p or p == home or home not in p.parents
               or p.is_mount() for p in recovery_roots):
            raise ValueError("recovery root must be a real, non-mounted directory below HOME")
        project = args.gc_project.expanduser().absolute() if args.gc_project else None
        payload = make_plan(roots, recovery_roots, project, no_gc_project=args.no_gc_project,
                            window_hours=args.active_window_hours, include_active=args.include_active)
        print(json.dumps(payload, indent=2, ensure_ascii=True))
        return 0
    except (OSError, ValueError, KeyError, TypeError, subprocess.SubprocessError) as exc:
        parser.error(str(exc))
