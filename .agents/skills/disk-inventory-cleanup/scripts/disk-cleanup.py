#!/usr/bin/env python3
"""Plan and apply approved cleanup of verified reproducible candidates."""
import argparse
import ctypes
import datetime
import hashlib
import json
import os
from pathlib import Path
import socket
import stat
import subprocess
import sys
import tempfile
from types import SimpleNamespace

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent))
import clean
import inventory


def measure(path):
    """Count logical file bytes without following links or crossing mounts."""
    root = path.lstat()
    if path.is_symlink():
        return root.st_size
    if not path.is_dir():
        if not stat.S_ISREG(root.st_mode):
            raise ValueError("unsupported file type")
        return root.st_size
    total = 0
    for directory, dirs, files in os.walk(path, followlinks=False, onerror=lambda e: (_ for _ in ()).throw(e)):
        parent = Path(directory)
        for name in dirs + files:
            item = parent / name
            st = item.lstat()
            if name == ".git" or item.is_mount() or st.st_dev != root.st_dev:
                raise ValueError("nested repository or mount")
            if item.is_symlink():
                total += st.st_size
                if name in dirs:
                    dirs.remove(name)
            elif item.is_dir():
                continue
            elif stat.S_ISREG(st.st_mode):
                total += st.st_size
            else:
                raise ValueError("unsupported file type")
    return total


def fingerprint_entries(path):
    """Fingerprint every entry of a path without following symlinks."""
    entries = []
    device = path.lstat().st_dev
    def add(item):
        st = item.lstat()
        if item != path and (item.name == ".git" or item.is_mount() or st.st_dev != device):
            raise ValueError("nested repository or mount")
        if not (stat.S_ISREG(st.st_mode) or stat.S_ISDIR(st.st_mode) or stat.S_ISLNK(st.st_mode)):
            raise ValueError("unsupported file type")
        entries.append((str(item.relative_to(path.parent)), st.st_dev, st.st_ino,
                        st.st_mode, st.st_size, st.st_mtime_ns, st.st_ctime_ns))
    add(path)
    if path.is_dir() and not path.is_symlink():
        for directory, dirs, files in os.walk(path, followlinks=False,
                                               onerror=lambda e: (_ for _ in ()).throw(e)):
            parent = Path(directory)
            for name in sorted(dirs + files):
                item = parent / name
                add(item)
                if item.is_symlink() and name in dirs:
                    dirs.remove(name)
    return entries


def fingerprint(path):
    return hashlib.sha256(json.dumps(sorted(fingerprint_entries(path))).encode()).hexdigest()


def indexed_copy_evidence(repo, rel, *, directory_fd=None):
    """Prove a config copy matches a blob in both the index and HEAD."""
    if directory_fd is None and rel not in (".devenv.flake.nix", ".pre-commit-config.yaml"):
        return None
    path = repo / rel if directory_fd is None else rel
    try:
        fd = os.open(path, os.O_RDONLY | os.O_NOFOLLOW | os.O_NONBLOCK, dir_fd=directory_fd)
        try:
            before = os.fstat(fd)
            mode = stat.S_IMODE(before.st_mode)
            if (not stat.S_ISREG(before.st_mode) or before.st_nlink != 1
                    or before.st_uid != os.geteuid() or before.st_gid != os.getegid()
                    or mode not in (0o644, 0o755) or before.st_size > 16 * 1024 * 1024
                    or os.listxattr(fd)):
                return None
            with os.fdopen(os.dup(fd), "rb") as source:
                data = source.read(16 * 1024 * 1024 + 1)
            after = os.fstat(fd)
            if (len(data) != before.st_size or
                    (before.st_dev, before.st_ino, before.st_size, before.st_mtime_ns, before.st_ctime_ns)
                    != (after.st_dev, after.st_ino, after.st_size, after.st_mtime_ns, after.st_ctime_ns)):
                return None
        finally:
            os.close(fd)
        env = {k: v for k, v in os.environ.items() if not k.startswith("GIT_")}
        env.update(GIT_OPTIONAL_LOCKS="0", GIT_TERMINAL_PROMPT="0", GIT_NO_LAZY_FETCH="1",
                   GIT_NO_REPLACE_OBJECTS="1", GIT_CONFIG_NOSYSTEM="1",
                   GIT_CONFIG_GLOBAL=os.devnull, LC_ALL="C")
        def git(*args, data_in=None):
            return subprocess.run(["git", "-C", str(repo), *args], input=data_in,
                                  capture_output=True, check=True, timeout=120, env=env).stdout
        oid = git("hash-object", "--no-filters", "--stdin", data_in=data).strip()
        entries = git("ls-files", "--stage", "-z").split(b"\0")
        expected_mode = b"100755" if mode == 0o755 else b"100644"
        matches = []
        for entry in entries:
            if not entry:
                continue
            fields, name = entry.split(b"\t", 1)
            index_mode, index_oid, stage = fields.split(b" ")
            if index_mode == expected_mode and index_oid == oid and stage == b"0":
                matches.append(name)
        if not matches or git("cat-file", "blob", oid.decode("ascii")) != data:
            return None
        commit = git("rev-parse", "--verify", "HEAD").strip()
        prefix = expected_mode + b" blob " + oid + b"\t"
        committed = {entry[len(prefix):] for entry in git("ls-tree", "-r", "-z", commit.decode("ascii")).split(b"\0")
                     if entry.startswith(prefix)}
        shared = set(matches) & committed
        if not shared:
            return None
        return {"kind": "exact_committed_blob", "tracked_path": os.fsdecode(min(shared)),
                "blob": oid.decode("ascii"), "commit": commit.decode("ascii"), "mode": oct(mode)}
    except (OSError, ValueError, UnicodeError, subprocess.SubprocessError):
        return None


def coverage_tree_evidence(repo, rel):
    """Prove every entry in a small, flat coverage directory."""
    if rel != "coverage":
        return None
    allowed = {"lcov.info", "coverage-final.json", "clover.xml", "cobertura-coverage.xml"}
    try:
        if (repo / rel).is_mount():
            return None
        fd = os.open(repo / rel, os.O_RDONLY | os.O_DIRECTORY | os.O_NOFOLLOW)
        try:
            root = os.fstat(fd)
            if (root.st_dev != repo.stat().st_dev or root.st_uid != os.geteuid() or root.st_gid != os.getegid()
                    or stat.S_IMODE(root.st_mode) != 0o755 or os.listxattr(fd)):
                return None
            with os.scandir(fd) as entries:
                names = sorted(entry.name for entry in entries)
            if not names or len(names) > len(allowed) or any(name not in allowed for name in names):
                return None
            files = []
            total = 0
            for name in names:
                child = os.stat(name, dir_fd=fd, follow_symlinks=False)
                if not stat.S_ISREG(child.st_mode) or child.st_dev != root.st_dev:
                    return None
                total += child.st_size
                if total > 16 * 1024 * 1024:
                    return None
                evidence = indexed_copy_evidence(repo, name, directory_fd=fd)
                if not evidence:
                    return None
                files.append({"path": name, **evidence})
            if len({item["commit"] for item in files}) != 1:
                return None
            return {"kind": "exact_committed_coverage_tree", "directory_mode": "0o755",
                    "files": files}
        finally:
            os.close(fd)
    except (OSError, ValueError):
        return None


def classify(repo, rel, repositories):
    """Classify all pieces of a Git candidate using the executor's rules."""
    path = repo / rel
    if any(other != repo and clean.under(other, path) for other in repositories):
        return [{"path": rel, "operation": "block", "reason": "contains repository"}]
    if rel == ".devenv" and path.is_dir() and not path.is_symlink():
        result = []
        for child in sorted(path.iterdir()):
            if child.name == "state" and child.is_dir() and not child.is_symlink():
                for entry in sorted(child.iterdir()):
                    result.extend(classify(repo, entry.relative_to(repo).as_posix(), repositories))
            else:
                result.extend(classify(repo, child.relative_to(repo).as_posix(), repositories))
        return result
    try:
        size = measure(path)
        before = fingerprint(path)
        evidence = indexed_copy_evidence(repo, rel) or coverage_tree_evidence(repo, rel)
        after = fingerprint(path)
        if before != after:
            raise ValueError("candidate changed during classification")
        result = {"path": rel, "operation": "delete_reproducible" if evidence else "relocate",
                  "bytes": size, "fingerprint": after}
        if evidence:
            result["evidence"] = evidence
        return [result]
    except (OSError, ValueError) as exc:
        return [{"path": rel, "operation": "block", "reason": str(exc)}]


def existing_notes(repo, host):
    """List evidence notes without reading or following their contents."""
    prefix = "." + host + "-cleanup"
    return sorted(item.name for item in repo.iterdir()
                  if item.name == prefix + ".md"
                  or (item.name.startswith(prefix + "-") and item.name.endswith(".md")))


def tree_identity(tree):
    """Stable identity of the recovery tree directory itself."""
    st = tree.lstat()
    return {"device": st.st_dev, "inode": st.st_ino, "mode": st.st_mode, "uid": st.st_uid}


def plan_recovery(ctx, repositories):
    """Inventory retention decisions without authorizing unverifiable deletion.

    An expired tree enters the plan only when exclusive access can be
    verified: every item has a verified repository owner, no owner is
    active, and the whole tree is fingerprinted. Anything else stays
    blocked and is never deleted.
    """
    recovery = {"within_retention": [], "expired_blocked": [], "expired_in_plan": []}
    if ctx.state.is_symlink():
        raise ValueError("recovery state is a symlink")
    for tree, timestamp in clean.recovery_trees(ctx):
        expires = timestamp + 15 * 86400
        item = {"path": str(tree), "expires_at": datetime.datetime.fromtimestamp(
            expires, datetime.timezone.utc).isoformat()}
        if ctx.now < expires:
            item["remaining_seconds"] = max(1, int(expires - ctx.now))
            recovery["within_retention"].append(item)
            continue
        try:
            st = tree.lstat()
            if (tree.is_symlink() or not stat.S_ISDIR(st.st_mode) or st.st_uid != os.getuid()
                    or stat.S_IMODE(st.st_mode) & 0o077 or tree.is_mount()
                    or (tree / "repos").is_symlink() or (tree / "repos").is_mount()
                    or not (tree / "repos").is_dir()):
                raise ValueError("exclusive access to recovery tree cannot be verified")
            blocker = clean.recovery_tree_blocker(ctx, tree / "repos", set(repositories))
            if blocker:
                raise ValueError(blocker)
            # Ownership, permissions and process inspection cannot exclude an
            # existing writer or a same-user process replacing path entries.
            raise ValueError("exclusive access to recovery tree cannot be verified")
        except (OSError, ValueError, RuntimeError, subprocess.SubprocessError) as exc:
            item["reason"] = str(exc)
            recovery["expired_blocked"].append(item)
            continue
        recovery["expired_in_plan"].append(item)
    return recovery


def make_plan(roots, state, gc_project=None):
    home = Path.home().resolve()
    state = state.expanduser().absolute()
    if state.resolve() != state:
        raise ValueError("recovery state path contains a symlink")
    manifest = inventory.inventory(roots, home)
    repositories = [Path(row["repo"]) for row in manifest["repositories"]]
    args = SimpleNamespace(state_dir=str(state), simulate_recovery=True, retention_days=15,
                           root=[str(p) for p in roots], exclude=[], active_window_hours=24)
    ctx = clean.Ctx(args)
    rows = []
    for repo in repositories:
        row = {"repo": str(repo), "candidates": [], "skip_reason": None}
        try:
            if not clean.valid(ctx, repo):
                raise ValueError("invalid repository root")
            entries = clean.status(repo)
            head = clean.git(repo, "rev-parse", "--verify", "-q", "HEAD", t=30)
            if head.returncode not in (0, 1):
                raise ValueError("HEAD could not be verified")
            tracked = clean.git(repo, "status", "--porcelain=v1", "-z", "--untracked-files=no", t=1800)
            if tracked.returncode:
                raise ValueError("tracked status could not be verified")
            tracked_diffs = []
            for extra in ([], ["--cached"]):
                diff = clean.git(repo, "diff", "--no-ext-diff", "--binary", *extra, t=1800)
                if diff.returncode:
                    raise ValueError("tracked changes could not be verified")
                tracked_diffs.append(hashlib.sha256(diff.stdout.encode()).hexdigest())
            paths, nested = clean.dry(repo)
            notes = existing_notes(repo, ctx.host)
            row.update(head=head.stdout.strip() if head.returncode == 0 else None,
                       tracked_status=tracked.stdout, tracked_diff_sha256=tracked_diffs,
                       git_candidates=paths, nested=nested, existing_notes=notes)
            for path in paths:
                if path in notes:
                    row["candidates"].append({"path": path, "operation": "block",
                                              "reason": "existing evidence note requires safe coordination"})
                else:
                    row["candidates"].extend(classify(repo, path, repositories))
            row["skip_reason"] = (clean.process_activity(repo) or clean.devenv_services(repo)
                                  or clean.in_progress(repo) or clean.recent(ctx, repo, entries))
            if clean.under(Path(__file__).resolve(), repo) or clean.under(Path.cwd().resolve(), repo):
                row["skip_reason"] = row["skip_reason"] or "cleanup process belongs to repository"
            if notes:
                row["skip_reason"] = row["skip_reason"] or "existing evidence note requires safe coordination"
            if any(c["operation"] == "block" for c in row["candidates"]):
                row["skip_reason"] = row["skip_reason"] or "blocked candidate"
        except (OSError, ValueError, RuntimeError, subprocess.SubprocessError) as exc:
            row["skip_reason"] = str(exc)
        rows.append(row)
    recovery = plan_recovery(ctx, repositories)
    collectors = []
    if gc_project is not None:
        project = gc_project.expanduser().absolute()
        if (project.resolve() != project or project not in repositories
                or not (project / "devenv.nix").is_file()
                or (project / "devenv.nix").is_symlink()):
            raise ValueError("collector project must be a discovered repository with a real devenv.nix")
        collectors = [{"project": str(project),
                       "commands": [["devenv", "gc"], ["nix-collect-garbage", "-d"]]}]
    return {"version": 1, "hostname": socket.gethostname(), "manifest": manifest,
            "manifest_sha256": hashlib.sha256(json.dumps(manifest, sort_keys=True,
                                           ensure_ascii=True).encode()).hexdigest(),
            "repositories": rows, "recovery": recovery, "collectors": collectors,
            "estimated_removable_logical_bytes": sum(
                c["bytes"] for row in rows if not row["skip_reason"] for c in row["candidates"]
                if c["operation"] == "delete_reproducible")}


def verify_plan(plan_path, expected_sha256, state, target=None, relocated=()):
    """Re-inventory and reject changed approved repositories before mutation."""
    raw = plan_path.read_bytes()
    if hashlib.sha256(raw).hexdigest() != expected_sha256:
        raise ValueError("plan SHA-256 mismatch")
    approved = json.loads(raw)
    if approved["version"] != 1 or approved["hostname"] != socket.gethostname():
        raise ValueError("plan version or hostname mismatch")
    manifest = approved["manifest"]
    digest = hashlib.sha256(json.dumps(manifest, sort_keys=True, ensure_ascii=True).encode()).hexdigest()
    if digest != approved["manifest_sha256"]:
        raise ValueError("manifest SHA-256 mismatch")
    roots = [Path(p) for p in manifest["roots"]]
    home = Path.home().resolve()
    if not roots or any(not p.is_absolute() or not p.is_dir() or p.resolve() != p
                        or p == home or home not in p.parents or p.is_mount() for p in roots):
        raise ValueError("invalid approved roots")
    if manifest["discovery_errors"]:
        raise ValueError("approved inventory has discovery errors")
    current = make_plan(roots, state)
    if current["manifest"]["discovery_errors"]:
        raise ValueError("current inventory has discovery errors")
    current_rows = {row["repo"]: row for row in current["repositories"]}
    approved_paths = [row["repo"] for row in approved["repositories"]]
    if len(approved_paths) != len(set(approved_paths)) or set(approved_paths) != set(current_rows):
        raise ValueError("repository discovery changed")
    if set(approved_paths) != {row["repo"] for row in manifest["repositories"]}:
        raise ValueError("plan repositories differ from manifest")
    for row in approved["repositories"]:
        if row["skip_reason"] is not None:
            if current_rows[row["repo"]]["skip_reason"] is None:
                raise ValueError("previously skipped repository became eligible: " + row["repo"])
            continue
        if target is not None and row["repo"] != target:
            continue
        observed = current_rows.get(row["repo"])
        expected = dict(row)
        moved = set(relocated) if row["repo"] == target else set()
        if moved:
            expected["candidates"] = [c for c in row["candidates"] if c["path"] not in moved]
            expected["git_candidates"] = [p for p in row["git_candidates"] if p not in moved]
        if expected != observed:
            raise ValueError("approved repository changed or became active: " + row["repo"])
    return approved


class Journal:
    """Append-only write-ahead evidence, created exclusively with private mode."""

    def __init__(self, path):
        self.path = path
        self.fd = os.open(path, os.O_WRONLY | os.O_CREAT | os.O_EXCL | os.O_NOFOLLOW, 0o600)
        try:
            parent = os.open(path.parent, os.O_RDONLY | os.O_DIRECTORY | os.O_NOFOLLOW)
            try:
                os.fsync(parent)
            finally:
                os.close(parent)
        except BaseException:
            os.close(self.fd)
            raise

    def record(self, row):
        data = (json.dumps(row, ensure_ascii=True, sort_keys=True) + "\n").encode()
        while data:
            count = os.write(self.fd, data)
            if count <= 0:
                raise OSError("journal write failed")
            data = data[count:]
        os.fsync(self.fd)

    def close(self):
        os.close(self.fd)


def open_relative_directory(root, parts):
    """Open a relative directory chain without following symlink components."""
    fd = os.open(root, os.O_RDONLY | os.O_DIRECTORY | os.O_NOFOLLOW)
    try:
        for part in parts:
            if part in ("", ".", "..") or "/" in part:
                raise ValueError("unsafe path component")
            next_fd = os.open(part, os.O_RDONLY | os.O_DIRECTORY | os.O_NOFOLLOW, dir_fd=fd)
            os.close(fd)
            fd = next_fd
        return fd
    except BaseException:
        os.close(fd)
        raise


def relocate_verified(repo, relative, destination_dir, expected_fingerprint, journal, revalidate):
    """Move one approved candidate without overwriting; journal intent and outcome."""
    rel = Path(relative)
    if rel.is_absolute() or not rel.parts or any(p in ("", ".", "..") for p in rel.parts):
        raise ValueError("unsafe relocation path")
    src_fd = open_relative_directory(repo, rel.parts[:-1])
    dst_fd = None
    try:
        dst_fd = os.open(destination_dir, os.O_RDONLY | os.O_DIRECTORY | os.O_NOFOLLOW)
        dst_stat = os.fstat(dst_fd)
        if dst_stat.st_uid != os.getuid() or stat.S_IMODE(dst_stat.st_mode) & 0o077:
            raise ValueError("recovery directory is not private")
        source = Path("/proc/self/fd") / str(src_fd) / rel.name
        before = os.stat(rel.name, dir_fd=src_fd, follow_symlinks=False)
        if before.st_dev != dst_stat.st_dev:
            raise ValueError("recovery destination is on another filesystem")
        journal.record({"event": "relocate_intent", "repo": str(repo), "path": relative,
                        "destination": str(destination_dir / rel.name),
                        "device": before.st_dev, "inode": before.st_ino})
        revalidate()
        if fingerprint(source) != expected_fingerprint:
            raise ValueError("relocation source changed")
        current = os.stat(rel.name, dir_fd=src_fd, follow_symlinks=False)
        if (before.st_dev, before.st_ino, before.st_mode) != (current.st_dev, current.st_ino, current.st_mode):
            raise ValueError("relocation source identity changed")
        libc = ctypes.CDLL(None, use_errno=True)
        rename = libc.renameat2
        rename.argtypes = [ctypes.c_int, ctypes.c_char_p, ctypes.c_int, ctypes.c_char_p, ctypes.c_uint]
        rename.restype = ctypes.c_int
        if rename(src_fd, os.fsencode(rel.name), dst_fd, os.fsencode(rel.name), 1) != 0:
            error = ctypes.get_errno()
            raise OSError(error, os.strerror(error))
        os.fsync(src_fd)
        os.fsync(dst_fd)
        moved = os.stat(rel.name, dir_fd=dst_fd, follow_symlinks=False)
        if (before.st_dev, before.st_ino, before.st_mode) != (moved.st_dev, moved.st_ino, moved.st_mode):
            journal.record({"event": "relocate_identity_mismatch", "repo": str(repo), "path": relative})
            raise RuntimeError("relocated entry identity changed")
        journal.record({"event": "relocated", "repo": str(repo), "path": relative,
                        "backup": str(destination_dir / rel.name)})
    finally:
        if dst_fd is not None:
            os.close(dst_fd)
        os.close(src_fd)


def create_run(state, roots):
    """Create a private recovery and journal directory outside cleanup targets."""
    state = state.expanduser().absolute()
    home = Path.home().resolve()
    if (not state.is_relative_to(home) or state == home or state.resolve() != state
            or any(state == r or state.is_relative_to(r) or r.is_relative_to(state) for r in roots)):
        raise ValueError("state directory must be a real path outside cleanup roots below HOME")
    if (home / ".git").exists():
        ignored = inventory.git(home, "check-ignore", "--no-index", "-q", "--", str(state))
        if ignored["rc"] != 0:
            raise ValueError("state directory is not verified ignored by the HOME repository")
    state.mkdir(parents=True, exist_ok=True, mode=0o700)
    st = state.lstat()
    if (not stat.S_ISDIR(st.st_mode) or st.st_uid != os.getuid()
            or stat.S_IMODE(st.st_mode) & 0o077 or state.is_mount()):
        raise ValueError("state directory is not private")
    run = Path(tempfile.mkdtemp(prefix="cleanup-", dir=state))
    parent_fd = os.open(state, os.O_RDONLY | os.O_DIRECTORY | os.O_NOFOLLOW)
    try:
        os.fsync(parent_fd)
    finally:
        os.close(parent_fd)
    return run


def cumulative_note(previous, new_section):
    """Compose note bytes without decoding or changing earlier evidence."""
    if not previous:
        return new_section
    return previous + (b"" if previous.endswith(b"\n") else b"\n") + b"\n" + new_section


def write_new_note(repo, row, relocated, run, journal, previous=b""):
    """Create evidence exclusively; never replace an existing note.

    Previous evidence must already have been preserved and verified by the
    caller; this function never removes or opens an existing worktree note.
    """
    name = "." + socket.gethostname() + "-cleanup.md"
    expires = (datetime.date.today() + datetime.timedelta(days=15)).isoformat()
    recovery = run / "recovery" / "repos" / repo.relative_to(Path.home().resolve())
    deleted = [item["path"] for item in row["candidates"] if item["operation"] == "delete_reproducible"]
    lines = ["# Disk cleanup evidence (" + socket.gethostname() + ")", "",
             "## " + datetime.date.today().isoformat(), "",
             "Deleted as reproducible: " + json.dumps(deleted, ensure_ascii=True),
             "Relocated unique data: " + json.dumps(relocated, ensure_ascii=True),
             "Recovery directory: " + str(recovery),
             "Recovery data is eligible for deletion after " + expires + " in an approved plan.",
             "Report: " + str(journal.path), ""]
    journal.record({"event": "note_intent", "repo": str(repo), "path": str(repo / name)})
    parent = os.open(repo, os.O_RDONLY | os.O_DIRECTORY | os.O_NOFOLLOW)
    try:
        fd = os.open(name, os.O_WRONLY | os.O_CREAT | os.O_EXCL | os.O_NOFOLLOW, 0o600, dir_fd=parent)
        try:
            data = cumulative_note(previous, "\n".join(lines).encode("utf-8"))
            while data:
                size = os.write(fd, data)
                if size <= 0:
                    raise OSError("note write failed")
                data = data[size:]
            os.fsync(fd)
        finally:
            os.close(fd)
        os.fsync(parent)
    finally:
        os.close(parent)
    journal.record({"event": "note_created", "repo": str(repo), "path": str(repo / name)})


def purge_verified(approved_item, approved, journal, state):
    """Fail closed even for an old or forged plan until exclusivity is proven."""
    raise ValueError("exclusive access to recovery tree cannot be verified")


def apply_plan(plan_path, expected_sha256, state):
    approved = verify_plan(plan_path, expected_sha256, state)
    path = plan_path.absolute()
    roots = [Path(p) for p in approved["manifest"]["roots"]]
    if any(path == root or root in path.parents for root in roots):
        raise ValueError("plan file must be outside cleanup roots")
    results = []
    run = create_run(state, roots)
    journal = Journal(run / "report.jsonl")
    try:
        journal.record({"event": "start", "plan_sha256": expected_sha256, "hostname": socket.gethostname()})
        try:
            results = apply_repositories(approved, plan_path, expected_sha256, state, run, journal, results)
            results.extend(apply_recovery(approved, state, run, journal))
            if not any(row["result"] == "blocked" for row in results):
                apply_collectors(approved, plan_path, expected_sha256, state, run, journal)
            else:
                journal.record({"event": "collectors_skipped", "reason": "repository cleanup blocked"})
            journal.record({"event": "finish", "results": results})
            return results
        except Exception as exc:
            try:
                journal.record({"event": "failure", "error": str(exc)})
            except OSError:
                pass
            raise RuntimeError("partial or failed apply; journal: " + str(journal.path) + ": " + str(exc)) from exc
    finally:
        journal.close()


def apply_recovery(approved, state, run, journal):
    """Delete only plan-approved expired trees; keep everything else."""
    results = []
    recovery = approved.get("recovery", {})
    for item in recovery.get("expired_in_plan", []):
        try:
            purge_verified(item, approved, journal, state)
        except (OSError, ValueError, KeyError, TypeError, RuntimeError,
                subprocess.SubprocessError) as exc:
            journal.record({"event": "purge_blocked", "path": item["path"], "reason": str(exc)})
            results.append({"tree": item["path"], "result": "blocked", "reason": str(exc)})
            continue
        results.append({"tree": item["path"], "result": "purged"})
    for item in recovery.get("expired_blocked", []):
        results.append({"tree": item["path"], "result": "expired_kept",
                        "reason": item.get("reason")})
    for item in recovery.get("within_retention", []):
        expiry = datetime.datetime.fromisoformat(item["expires_at"])
        if expiry.tzinfo is None:
            raise ValueError("recovery expiry has no timezone")
        if datetime.datetime.now(datetime.timezone.utc) >= expiry:
            results.append({"tree": item["path"], "result": "expired_kept",
                            "reason": "expired after planning; not approved for deletion"})
    return results


def apply_repositories(approved, plan_path, expected_sha256, state, run, journal, results):
    for row in approved["repositories"]:
        if row["skip_reason"] is not None:
            results.append({"repo": row["repo"], "result": "skipped", "reason": row["skip_reason"]})
            continue
        if any(c["operation"] not in ("delete_reproducible", "relocate") for c in row["candidates"]):
            results.append({"repo": row["repo"], "result": "blocked",
                            "reason": "blocked candidate"})
            continue
        if not row["git_candidates"]:
            results.append({"repo": row["repo"], "result": "unchanged"})
            continue
        repo = Path(row["repo"])
        if existing_notes(repo, socket.gethostname()):
            results.append({"repo": row["repo"], "result": "blocked",
                            "reason": "existing cleanup note requires safe preservation"})
            continue
        relocated = []
        journal.record({"event": "repo_begin", "repo": str(repo)})
        for candidate in row["candidates"]:
            if candidate["operation"] != "relocate":
                continue
            rel = Path(candidate["path"])
            if rel.is_absolute() or ".." in rel.parts or not rel.parts:
                raise ValueError("unsafe approved candidate path")
            dest = run / "recovery" / "repos" / repo.relative_to(Path.home().resolve()) / rel.parent
            dest.mkdir(parents=True, exist_ok=True, mode=0o700)
            relocate_verified(repo, candidate["path"], dest, candidate["fingerprint"], journal,
                              lambda: verify_plan(plan_path, expected_sha256, state,
                                                  target=str(repo), relocated=relocated))
            relocated.append(candidate["path"])
            verify_plan(plan_path, expected_sha256, state, target=str(repo), relocated=relocated)
        verify_plan(plan_path, expected_sha256, state, target=str(repo), relocated=relocated)
        journal.record({"event": "clean_intent", "repo": str(repo)})
        verify_plan(plan_path, expected_sha256, state, target=str(repo), relocated=relocated)
        result = clean.git(repo, "clean", "-fdx", t=3600)
        if result.returncode:
            raise RuntimeError("git clean failed for " + str(repo))
        remaining, nested = clean.dry(repo)
        after = clean.git(repo, "status", "--porcelain=v1", "-z", "--untracked-files=no", t=1800)
        head = clean.git(repo, "rev-parse", "--verify", "-q", "HEAD", t=30)
        after_diffs = []
        for extra in ([], ["--cached"]):
            diff = clean.git(repo, "diff", "--no-ext-diff", "--binary", *extra, t=1800)
            if diff.returncode:
                raise RuntimeError("post-clean diff failed for " + str(repo))
            after_diffs.append(hashlib.sha256(diff.stdout.encode()).hexdigest())
        if (remaining or after.returncode or after.stdout != row["tracked_status"]
                or head.returncode not in (0, 1) or after_diffs != row["tracked_diff_sha256"]
                or (head.stdout.strip() if head.returncode == 0 else None) != row["head"]):
            raise RuntimeError("post-clean verification failed for " + str(repo))
        write_new_note(repo, row, relocated, run, journal)
        results.append({"repo": row["repo"], "result": "cleaned", "nested": nested,
                        "clean_output": result.stdout, "journal": str(journal.path)})
        journal.record({"event": "repo_finished", "repo": str(repo), "result": "cleaned"})
    return results


def run_collector_command(command, project, output):
    return subprocess.run(command, cwd=project, stdout=output, stderr=subprocess.STDOUT,
                          check=False).returncode


def apply_collectors(approved, plan_path, expected_sha256, state, run, journal):
    collectors = approved["collectors"]
    if not collectors:
        return
    if len(collectors) != 1:
        raise ValueError("invalid collector plan")
    item = collectors[0]
    commands = [["devenv", "gc"], ["nix-collect-garbage", "-d"]]
    project = Path(item["project"])
    if (item != {"project": str(project), "commands": commands}
            or str(project) not in {r["repo"] for r in approved["repositories"]}
            or project.resolve() != project or not (project / "devenv.nix").is_file()
            or (project / "devenv.nix").is_symlink()):
        raise ValueError("invalid collector project or commands")
    log = run / "collectors.log"
    fd = os.open(log, os.O_WRONLY | os.O_CREAT | os.O_EXCL | os.O_NOFOLLOW, 0o600)
    with os.fdopen(fd, "wb") as output:
        for command in commands:
            verify_plan(plan_path, expected_sha256, state, target="__collectors__")
            if clean.active_builds() or clean.process_activity(project):
                raise RuntimeError("collector blocked by active builds or project activity")
            journal.record({"event": "collector_begin", "project": str(project),
                            "command": command, "log": str(log)})
            rc = run_collector_command(command, project, output)
            output.flush()
            os.fsync(output.fileno())
            journal.record({"event": "collector_finish", "command": command, "returncode": rc,
                            "log": str(log)})
            if rc:
                raise RuntimeError("collector failed: " + command[0])


def main(argv=None):
    parser = argparse.ArgumentParser(description=__doc__)
    mode = parser.add_mutually_exclusive_group(required=True)
    mode.add_argument("--dry-run", action="store_true")
    mode.add_argument("--apply", action="store_true")
    parser.add_argument("--root", action="append", type=Path)
    parser.add_argument("--plan", type=Path)
    parser.add_argument("--plan-sha256")
    parser.add_argument("--gc-project", type=Path, help="include both collectors in the dry-run plan")
    parser.add_argument("--state-dir", type=Path, default=Path(os.environ.get(
        "XDG_STATE_HOME", str(Path.home() / ".local/state"))) / "disk-inventory-cleanup" / "cleanup")
    args = parser.parse_args(argv)
    if args.apply:
        if not args.plan or not args.plan_sha256:
            parser.error("--apply requires --plan and --plan-sha256")
        if args.gc_project:
            parser.error("--gc-project must be included during --dry-run, not --apply")
        try:
            results = apply_plan(args.plan, args.plan_sha256, args.state_dir.expanduser())
        except (OSError, ValueError, KeyError, TypeError, RuntimeError, subprocess.SubprocessError) as exc:
            parser.error("plan verification failed: " + str(exc))
        json.dump({"results": results}, sys.stdout, ensure_ascii=True)
        print()
        return 2 if any(row["result"] == "blocked" for row in results) else 0
    if args.plan or args.plan_sha256:
        parser.error("--plan and --plan-sha256 are only valid with --apply")
    home = Path.home().resolve()
    roots = args.root or [p for p in (home / "Sources", home / "Documents") if p.is_dir()]
    checked = []
    for root in roots:
        root = root.expanduser().absolute()
        if (not root.is_dir() or root.resolve() != root or root == home
                or home not in root.parents or root.is_mount()):
            parser.error("root must be a real, non-mounted directory below HOME")
        checked.append(root)
    if not checked:
        parser.error("no search roots; specify --root")
    try:
        payload = make_plan(sorted(set(checked)), args.state_dir.expanduser(), args.gc_project)
    except (OSError, ValueError) as exc:
        parser.error(str(exc))
    json.dump(payload, sys.stdout, indent=2, ensure_ascii=True)
    print()
    return 0


if __name__ == "__main__":
    sys.exit(main())
