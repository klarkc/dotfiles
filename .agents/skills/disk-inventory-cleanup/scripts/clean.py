#!/usr/bin/env python3
"""Internal helpers for disk-cleanup.py; direct CLI execution is disabled."""
import argparse
import concurrent.futures
import datetime
import hashlib
import json
import os
import pathlib
import re
import shutil
import socket
import stat
import subprocess
import sys
import threading
import time

H = pathlib.Path.home().resolve()
GIT_ENV = {**os.environ, 'GIT_OPTIONAL_LOCKS': '0'}
DEVENV_GENERATED = {
    'bash', 'cli-options.nix', 'devenv.json', 'flake.json', 'gc', 'imports.txt', 'input-paths.txt',
    'load-exports', 'nix-eval-cache.db', 'nix-eval-cache.db-shm', 'nix-eval-cache.db-wal', 'profile',
    'run', 'tasks.db', 'tasks.db-shm', 'tasks.db-wal', 'logs', 'processes', 'processes.log',
    'processes.pid'}
GENERATED_NAMES = {'node_modules', 'coverage', '__pycache__', '.expo', '.cache'}
GENERATED_FILES = {'.devenv.flake.nix', '.devenv-test-ports', '.pre-commit-config.yaml'}
RUNTIME_ENV_HEADER = '# Generated runtime environment'
IN_PROGRESS = ('MERGE_HEAD', 'rebase-merge', 'rebase-apply', 'CHERRY_PICK_HEAD', 'REVERT_HEAD',
               'BISECT_LOG', 'sequencer')
CONFLICT = {'DD', 'AU', 'UD', 'UA', 'DU', 'AA', 'UU'}
STAMP_RE = re.compile(r'(\d{8}T\d{6})')


class Ctx:
    def __init__(self, a):
        self.a = a
        self.now = time.time()
        self.stamp = datetime.datetime.now().strftime('%Y%m%dT%H%M%S')
        self.state = pathlib.Path(a.state_dir).expanduser().resolve()
        if not a.simulate_recovery:
            self.state.mkdir(parents=True, exist_ok=True, mode=0o700)
        n = 0
        while (self.state / (self.stamp + (f'-{n}' if n else ''))).exists():
            n += 1
        if n:
            self.stamp += f'-{n}'
        self.run = self.state / self.stamp
        self.recovery = self.run / 'recovery'
        self.log = self.run / 'report.jsonl'
        self.host = socket.gethostname()
        self.note_name = '.' + self.host + '-cleanup.md'
        self.legacy_note = re.compile(r'^\.' + re.escape(self.host) + r'-cleanup-\d{8}\.md$')
        self.expires = (datetime.date.today() + datetime.timedelta(days=a.retention_days)).isoformat()
        self.lock = threading.Lock()
        self.roots = [pathlib.Path(r).expanduser().resolve() for r in a.root]
        self.exclude = {pathlib.Path(e).expanduser().resolve() for e in a.exclude}
        self.window = a.active_window_hours * 3600

    def emit(self, row):
        with self.lock:
            if not self.a.simulate_recovery:
                with self.log.open('a') as f:
                    f.write(json.dumps(row, ensure_ascii=False) + '\n')
            print(json.dumps({k: v for k, v in row.items() if k not in ('clean_output', 'dry_paths', 'backup_paths', 'status_before')},
                             ensure_ascii=False), flush=True)


def git(p, *args, t=600):
    return subprocess.run(['git', '-c', 'core.quotePath=false', '-C', str(p), *args], capture_output=True, text=True,
                          timeout=t, env=GIT_ENV)


def free():
    v = os.statvfs(str(H))
    return v.f_bavail * v.f_frsize


def under(q, p):
    return q == p or p in q.parents


def tracked_mentions(repo, needle):
    if not repo.is_dir():
        return False
    r = git(repo, 'grep', '-q', '-F', needle, '--', '.', ':!.gitignore', t=120)
    return r.returncode == 0


def sdk_tree(q):
    # The SDK sync records its Nix source in a small marker next to the copy.
    names = {x.name for x in q.iterdir()} if q.is_dir() and not q.is_symlink() else None
    return names is not None and 'android-sdk' in names and names <= {'android-sdk', '.solofield-sdk-source'}


def generated_runtime_env(q):
    try:
        return q.is_file() and not q.is_symlink() and q.read_text(errors='replace').startswith(RUNTIME_ENV_HEADER)
    except OSError:
        return False


def state_entry_generated(q):
    return (q.name == 'git-hooks' and q.is_dir() and not q.is_symlink()) or (q.name == 'runtime.env' and generated_runtime_env(q))


def reproducible(repo, rel, q):
    """True only when tracked source of `repo` proves `rel` is regenerated."""
    if not (q.exists() or q.is_symlink()):
        return True
    if q.is_symlink():
        return False
    parts = pathlib.PurePosixPath(rel).parts
    n = parts[-1]
    if rel == '.android-home':
        # The source marker records a sync, not the absence of local additions.
        # Until the copy is verified against its source, retain it for review.
        return False
    if rel == '.android':
        # Recreating an AVD does not recreate its user data.
        return False
    if len(parts) == 2 and parts[0] == '.devenv':
        return n in DEVENV_GENERATED
    if len(parts) == 3 and parts[:2] == ('.devenv', 'state'):
        return state_entry_generated(q)
    if rel in GENERATED_FILES:
        return True
    if n in GENERATED_NAMES and q.is_dir():
        return True
    if rel.endswith('/web/target') or n == 'target' and (q.parent / 'pom.xml').exists():
        return True
    return False


# ---------------------------------------------------------------- notes

def read_notes(ctx, p):
    """Return (cumulative_text, [legacy texts]) currently on disk, without removing them."""
    cur, legacy = '', []
    for q in sorted(p.iterdir()):
        if q.is_symlink() or not q.is_file():
            continue
        if q.name == ctx.note_name:
            cur = q.read_text(errors='replace')
        elif ctx.legacy_note.match(q.name):
            legacy.append(q.read_text(errors='replace'))
    return cur, legacy


def unlink_notes(ctx, p):
    for q in p.iterdir():
        if q.is_file() and not q.is_symlink() and (q.name == ctx.note_name or ctx.legacy_note.match(q.name)):
            q.unlink()


HEADER = ('# Disk cleanup evidence ({host})\n\n'
          'Automated disk cleanups touched this repository. Each section records what was removed,\n'
          'stashed or relocated and how to restore it. Review it and delete this file when you no\n'
          'longer need it; the cleanup tooling never deletes it.\n')


def compose_note(ctx, cur, legacy, section):
    if not cur:
        older = ''
    elif '\n## ' in cur:
        older = '## ' + cur.split('\n## ', 1)[1]
    else:
        # Free text left by a concurrent editor is kept verbatim.
        older = cur
    extra = ''.join('\n## Earlier note (legacy format)\n\n' + t.strip() + '\n' for t in legacy if t.strip())
    return HEADER.format(host=ctx.host) + '\n' + section.rstrip() + '\n\n' + older.rstrip() + ('\n' if older else '') + extra


def write_note(ctx, p, text):
    note = p / ctx.note_name
    note.write_text(text)
    backup = ctx.run / 'notes' / (hashlib.sha1(str(p).encode()).hexdigest()[:16] + '.md')
    backup.parent.mkdir(parents=True, exist_ok=True, mode=0o700)
    backup.write_text(str(p) + '\n\n' + text)


# ---------------------------------------------------------------- purge

def recovery_trees(ctx):
    if ctx.state.is_symlink() or not ctx.state.is_dir():
        return []
    out = []

    def fail(error):
        raise error

    for directory, dirs, _ in os.walk(ctx.state, topdown=True, followlinks=False, onerror=fail):
        parent = pathlib.Path(directory)
        dirs[:] = sorted(name for name in dirs
                         if not (parent / name).is_symlink()
                         and not os.path.ismount(parent / name)
                         and not under(parent / name, ctx.run))
        for name in dirs:
            d = parent / name
            repos = d / 'repos'
            if not (name.startswith(('recovery', 'full-clean-recovery'))
                    and repos.is_dir() and not repos.is_symlink() and not os.path.ismount(repos)):
                continue
            m = STAMP_RE.search(d.name) or STAMP_RE.search(str(d.relative_to(ctx.state)))
            ts = datetime.datetime.strptime(m.group(1), '%Y%m%dT%H%M%S').timestamp() if m else d.stat().st_mtime
            out.append((d, ts))
    return out


def purge_entry(ctx, tree, q, reason):
    if not ctx.a.simulate_recovery:
        ctx.emit({'event': 'purge_disabled',
                  'reason': 'recovery mutation disabled: concurrent path changes cannot be excluded'})
        return

    def fail(error):
        raise error

    if q.is_symlink() or os.path.ismount(q):
        ctx.emit({'event': 'purge_skipped', 'path': str(q), 'reason': 'symlink or mount'})
        return
    if q.is_dir():
        for directory, dirs, files in os.walk(q, followlinks=False, onerror=fail):
            for name in dirs + files:
                child = pathlib.Path(directory) / name
                if name == '.git' or child.is_symlink() or os.path.ismount(child):
                    ctx.emit({'event': 'purge_skipped', 'path': str(q),
                              'reason': 'nested repository, symlink or mount'})
                    return
    elif not q.is_file():
        ctx.emit({'event': 'purge_skipped', 'path': str(q), 'reason': 'not a regular file'})
        return
    ctx.emit({'event': 'would_purge', 'path': str(q), 'reason': reason, 'tree': str(tree)})


def stable_note_snapshot(path):
    """Read a bounded regular file without following its final symlink.

    This detects changes during the read; it does not authorize later mutation.
    """
    def fingerprint(s):
        return (s.st_dev, s.st_ino, s.st_mode, s.st_size, s.st_mtime_ns, s.st_ctime_ns)

    limit = 8 * 1024 * 1024
    fd = os.open(path, os.O_RDONLY | os.O_NOFOLLOW | os.O_NONBLOCK)
    try:
        before = os.fstat(fd)
        if not stat.S_ISREG(before.st_mode) or before.st_size > limit:
            raise ValueError('note is not a bounded regular file')
        chunks, size = [], 0
        while True:
            chunk = os.read(fd, min(65536, limit + 1 - size))
            if not chunk:
                break
            chunks.append(chunk)
            size += len(chunk)
            if size > limit:
                raise ValueError('note exceeds size limit')
        if fingerprint(before) != fingerprint(os.fstat(fd)) or fingerprint(before) != fingerprint(path.lstat()):
            raise ValueError('note changed during inspection')
        return b''.join(chunks).decode('utf-8')
    finally:
        os.close(fd)


def purge_walk(ctx, tree, repos_root, d, repos):
    """Top-down walk that stops at the first recognised relocated entry."""
    complete = True
    for q in sorted(d.iterdir()):
        if q.is_symlink() or os.path.ismount(q) or q.name == '.git':
            ctx.emit({'event': 'purge_skipped', 'path': str(q), 'reason': 'symlink, mount or nested repository'})
            continue
        repo = H / q.parent.relative_to(repos_root)
        if (H / q.relative_to(repos_root) / '.git').exists():
            repos.add(H / q.relative_to(repos_root))
        if q.name in ('.android-home', '.android'):
            repos.add(repo)
            if reproducible(repo, q.name, q):
                purge_entry(ctx, tree, q, 'reproducible')
        elif q.is_file() and (ctx.legacy_note.match(q.name) or q.name == ctx.note_name):
            repos.add(repo)
            if ctx.a.simulate_recovery:
                note = repo / ctx.note_name
                try:
                    if not stable_note_snapshot(q).strip():
                        raise ValueError('empty legacy note')
                    if note.exists() or note.is_symlink():
                        stable_note_snapshot(note)
                except (OSError, UnicodeError, ValueError):
                    complete = False
                    ctx.emit({'event': 'note_migration_skipped', 'path': str(q)})
                else:
                    ctx.emit({'event': 'would_migrate_note', 'path': str(q), 'repo': str(repo)})
            elif merge_legacy_note(ctx, repo, q):
                purge_entry(ctx, tree, q, 'note merged')
            else:
                complete = False
                ctx.emit({'event': 'note_migration_skipped', 'path': str(q)})
        elif q.name == '.devenv' and q.is_dir():
            repos.add(repo)
            for x in sorted(q.iterdir()):
                if x.name == 'state' and x.is_dir() and not x.is_symlink():
                    for y in sorted(x.iterdir()):
                        if state_entry_generated(y):
                            purge_entry(ctx, tree, y, 'reproducible')
                elif x.name in DEVENV_GENERATED:
                    purge_entry(ctx, tree, x, 'reproducible')
        elif q.is_dir():
            if not purge_walk(ctx, tree, repos_root, q, repos):
                complete = False
    return complete


def prune_empty(root):
    for d in sorted((x for x in root.rglob('*') if x.is_dir() and not x.is_symlink()), key=lambda x: -len(x.parts)):
        if not any(d.iterdir()):
            d.rmdir()


def recovery_tree_blocker(ctx, repos_root, repos):
    """Fail closed if a recovered item has an unknown or active owner."""
    owners = set()
    def walk_error(error):
        raise error

    for directory, dirs, files in os.walk(repos_root, followlinks=False, onerror=walk_error):
        root = pathlib.Path(directory)
        if root.is_symlink():
            return 'symlink in recovery tree'
        for name in dirs + files:
            item = root / name
            if item.is_symlink() or os.path.ismount(item):
                return 'symlink or mount in recovery tree'
            original = H / item.relative_to(repos_root)
            matches = [repo for repo in repos if under(original, repo)]
            if matches:
                owners.add(max(matches, key=lambda repo: len(repo.parts)))
            elif not any(under(repo, original) for repo in repos):
                return 'recovery item has no verified repository owner'
    for repo in sorted(owners):
        if not valid(ctx, repo):
            return 'repository owner is unavailable'
        try:
            why = process_activity(repo) or devenv_services(repo) or in_progress(repo) or recent(ctx, repo, status(repo))
        except (OSError, subprocess.SubprocessError, RuntimeError):
            return 'repository activity could not be verified'
        if why:
            return 'repository owner active: ' + why
    return None


def purge(ctx, repos):
    if not ctx.a.simulate_recovery:
        ctx.emit({'event': 'purge_disabled',
                  'reason': 'recovery mutation disabled: concurrent path changes cannot be excluded'})
        return False
    before = free()
    for tree, ts in recovery_trees(ctx):
        repos_root = tree / 'repos'
        for repo in repos:
            owner_root = repos_root / repo.relative_to(H)
            try:
                path = repos_root
                for part in repo.relative_to(H).parts:
                    path /= part
                    if path.is_symlink() or os.path.ismount(path):
                        raise ValueError('symlink or mount in owner path')
                if not owner_root.is_dir():
                    continue
                if any(other != repo and under(other, repo) for other in repos):
                    raise ValueError('nested repository ownership requires separate review')
                if not valid(ctx, repo):
                    raise ValueError('repository owner is unavailable')
                why = process_activity(repo) or devenv_services(repo) or in_progress(repo) or recent(ctx, repo, status(repo))
                if why:
                    raise ValueError('repository owner active: ' + why)
                tree_repos = set()
                complete = purge_walk(ctx, tree, repos_root, owner_root, tree_repos)
                if complete and ctx.now - ts > ctx.a.retention_days * 86400:
                    # Unique entries require an independently reviewed exact-path plan.
                    ctx.emit({'event': 'expiry_review_required', 'repo': str(repo), 'tree': str(tree)})
            except (OSError, ValueError, subprocess.SubprocessError, RuntimeError) as exc:
                ctx.emit({'event': 'purge_skipped', 'repo': str(repo), 'tree': str(tree), 'reason': str(exc)})
    ctx.emit({'event': 'purge_finish', 'before': before, 'after': free(), 'delta': free() - before})
    return True


def merge_legacy_note(ctx, repo, q):
    # No path-based note update is safe against uncoordinated concurrent writes.
    return False


def note_expiry(ctx, tree, repos):
    day = datetime.date.today().isoformat()
    line = 'Recovery data in ' + str(tree) + ' expired and was deleted on ' + day + '.'
    for repo in sorted(repos):
        if repo == H or repo in H.parents or not (repo / '.git').exists():
            continue
        note = repo / ctx.note_name
        cur = note.read_text(errors='replace') if note.is_file() and not note.is_symlink() else HEADER.format(host=ctx.host)
        if line not in cur:
            note.write_text(cur.rstrip() + '\n\n' + line + '\n')


# ---------------------------------------------------------------- activity

def valid(ctx, p):
    if p == H or p in H.parents or not p.is_relative_to(H) or p.is_symlink():
        return False
    if not any(p.is_relative_to(r) for r in ctx.roots) or p in ctx.exclude or os.path.ismount(p):
        return False
    if not (p / '.git').exists():
        return False
    r = git(p, 'rev-parse', '--show-toplevel', t=30)
    return r.returncode == 0 and pathlib.Path(r.stdout.strip()).resolve() == p.resolve()


def gitdir(p):
    return pathlib.Path(git(p, 'rev-parse', '--absolute-git-dir', t=30).stdout.strip())


def process_activity(p):
    me = str(os.getpid())
    try:
        with os.scandir('/proc') as entries:
            pids = [pathlib.Path(entry.path) for entry in entries if entry.name.isdigit()]
    except OSError:
        return 'process visibility incomplete: cannot enumerate /proc'
    for pid in pids:
        if pid.name == me:
            continue
        try:
            status = (pid / 'status').read_text()
            uid_lines = [line for line in status.splitlines() if line.startswith('Uid:')]
            if len(uid_lines) != 1:
                return 'process visibility incomplete: process ' + pid.name
            uid_fields = uid_lines[0].split()[1:]
            if len(uid_fields) != 4 or not all(field.isdecimal() for field in uid_fields):
                return 'process visibility incomplete: process ' + pid.name
            same_user = str(os.geteuid()) in uid_fields
        except FileNotFoundError:
            if pid.exists():
                return 'process visibility incomplete: process ' + pid.name
            continue
        except OSError:
            return 'process visibility incomplete: process ' + pid.name
        try:
            if under(pathlib.Path(os.readlink(pid / 'cwd')), p):
                return 'process cwd ' + pid.name
            for fd in (pid / 'fd').iterdir():
                if under(pathlib.Path(os.readlink(fd)), p):
                    return 'open file ' + pid.name
            cmd = (pid / 'cmdline').read_bytes().replace(b'\0', b' ').decode(errors='replace')
            if (str(p) + '/') in cmd or (str(p) + ' ') in cmd or cmd.rstrip().endswith(str(p)):
                return 'command line ' + pid.name
        except FileNotFoundError:
            if pid.exists():
                return 'process visibility incomplete: process ' + pid.name
        except PermissionError:
            if same_user:
                return 'process visibility incomplete: process ' + pid.name
        except OSError:
            return 'process visibility incomplete: process ' + pid.name
    return None


def devenv_services(p):
    for f in (p / '.devenv/processes.pid', p / '.devenv/state/process-compose/pid'):
        try:
            pid = int(f.read_text().strip())
            if pathlib.Path('/proc', str(pid)).exists():
                return 'devenv process ' + str(pid)
        except (OSError, ValueError):
            pass
    return None


def recent(ctx, p, entries):
    g = gitdir(p)
    for x in (g / 'logs/HEAD', g / 'HEAD', g / 'index'):
        try:
            if ctx.now - x.stat().st_mtime < ctx.window:
                return 'recent git activity ' + x.name
        except OSError:
            pass
    for e in entries:
        path = e[3:]
        if e.startswith('?? ') and (path == ctx.note_name or ctx.legacy_note.match(path)):
            continue
        q = p / path
        try:
            if ctx.now - q.lstat().st_mtime < ctx.window:
                return 'recently edited ' + path
        except OSError:
            pass
    return None


def in_progress(p):
    g = gitdir(p)
    for n in IN_PROGRESS:
        if (g / n).exists():
            return n
    return None


def status(p):
    r = git(p, 'status', '--porcelain=v1', '-z', '--untracked-files=all', t=1800)
    if r.returncode:
        raise RuntimeError('status failed: ' + r.stderr[:200])
    out, items, i = [], r.stdout.split('\0'), 0
    while i < len(items):
        e = items[i]
        if e:
            out.append(e)
            if e[:1] in ('R', 'C'):
                i += 1
        i += 1
    return out


# ---------------------------------------------------------------- per repo

def dry(p, home=H):
    r = git(p, 'clean', '-ndx', t=3600)
    if r.returncode:
        raise RuntimeError('dry run failed ' + r.stderr[:200])
    paths, nested = [], []
    for line in r.stdout.splitlines():
        if line.startswith('Would remove '):
            rel, dest = line[13:].rstrip('/'), paths
        elif line.startswith('Would skip repository '):
            rel, dest = line[22:].rstrip('/'), nested
        else:
            raise RuntimeError('unexpected dry-run output: ' + line[:150])
        if not rel or rel.startswith('"') or rel.startswith('/') or '..' in pathlib.PurePosixPath(rel).parts:
            raise RuntimeError('unsafe path syntax')
        q = p / rel
        if q == p or q == home or not q.parent.resolve().is_relative_to(p.resolve()):
            raise RuntimeError('path escape')
        dest.append(rel)
    return paths, nested


def relocate(ctx, p, q, rec, repos):
    if not (q.exists() or q.is_symlink()):
        return
    if any(under(z, q) for z in repos if z != p):
        raise RuntimeError('candidate contains embedded repository ' + str(q.relative_to(p)))
    if not q.parent.resolve().is_relative_to(p.resolve()):
        raise RuntimeError('relocation source escapes repository')
    dest = ctx.recovery / 'repos' / p.relative_to(H) / q.relative_to(p)
    if dest.exists() or dest.is_symlink():
        raise RuntimeError('recovery target exists')
    dest.parent.mkdir(parents=True, exist_ok=True, mode=0o700)
    os.rename(q, dest)
    if not (dest.exists() or dest.is_symlink()):
        raise RuntimeError('relocation not verified')
    row = {'event': 'relocated', 'repo': str(p), 'path': str(q.relative_to(p)), 'backup': str(dest)}
    rec['backup_paths'].append(row)
    ctx.emit(row)


def prep(ctx, p, rel, rec, repos):
    q = p / rel
    if not (q.exists() or q.is_symlink()):
        return
    if rel == '.devenv' and q.is_dir() and not q.is_symlink():
        for x in sorted(q.iterdir()):
            if x.name == 'state' and x.is_dir() and not x.is_symlink():
                for y in sorted(x.iterdir()):
                    if not state_entry_generated(y):
                        relocate(ctx, p, y, rec, repos)
            elif x.name not in DEVENV_GENERATED:
                relocate(ctx, p, x, rec, repos)
        return
    if reproducible(p, rel, q):
        rec['deleted_reproducible'].append(rel)
    else:
        relocate(ctx, p, q, rec, repos)


def remaining_ok(p, rel):
    q = p / rel
    if rel == '.devenv':
        if q.is_symlink():
            return False
        for x in q.iterdir():
            if x.name == 'state' and x.is_dir():
                if not all(state_entry_generated(y) for y in x.iterdir()):
                    return False
            elif x.name not in DEVENV_GENERATED:
                return False
        return True
    return reproducible(p, rel, q)


def stash(ctx, p, rec, entries):
    rec['status_before'] = entries
    if not entries:
        return
    if git(p, 'rev-parse', '--verify', '-q', 'HEAD', t=30).returncode:
        raise RuntimeError('unborn HEAD with local changes')
    if any(e[:2] in CONFLICT for e in entries):
        raise RuntimeError('conflicted index')
    for e in entries:
        if e.startswith('?? ') and e.endswith('/') and (p / e[3:] / '.git').exists():
            raise RuntimeError('untracked embedded repository ' + e[3:])
    old = git(p, 'rev-parse', '-q', '--verify', 'refs/stash', t=30).stdout.strip()
    r = git(p, 'stash', 'push', '-u', '-m', ctx.a.label + ' ' + str(p.relative_to(H)), t=3600)
    new = git(p, 'rev-parse', '-q', '--verify', 'refs/stash', t=30).stdout.strip()
    rec['stash_rc'] = r.returncode
    if not new or new == old:
        raise RuntimeError('stash not created: ' + (r.stderr or r.stdout)[:250])
    rec['stash'] = new
    ref = 'refs/disk-cleanup/' + ctx.stamp + '/' + hashlib.sha1(str(p).encode()).hexdigest()[:16]
    u = git(p, 'update-ref', ref, new, t=30)
    if u.returncode:
        raise RuntimeError('recovery ref failed ' + u.stderr[:200])
    rec['stash_ref'] = ref
    if git(p, 'cat-file', '-e', new + '^{commit}', t=30).returncode:
        raise RuntimeError('stash object missing')
    ctx.emit({'event': 'stashed', 'repo': str(p), 'stash': new, 'ref': ref, 'rc': r.returncode})
    if r.returncode:
        raise RuntimeError('stash push returned error: ' + r.stderr[:250])
    if git(p, 'status', '--porcelain=v1', t=1800).stdout.strip():
        raise RuntimeError('worktree not clean after stash')


def section(ctx, rec):
    lines = ['## ' + datetime.date.today().isoformat() + ' (' + ctx.a.label + ')', '', 'Result: ' + rec['result'] +
             ((' - ' + rec['error']) if rec.get('error') else '')]
    if rec.get('stash'):
        lines += ['', 'Uncommitted tracked and untracked work was stashed:', '',
                  '- stash commit: ' + rec['stash'], '- recovery ref: ' + rec['stash_ref'],
                  '- restore: git stash apply --index ' + rec['stash']]
    if rec.get('deleted_reproducible'):
        lines += ['', 'Deleted as reproducible (regenerate with the project setup): ' + ', '.join(sorted(set(rec['deleted_reproducible'])))]
    if rec['backup_paths']:
        lines += ['', 'Relocated unique ignored data (restore to the same relative path):', '']
        lines += ['- ' + b['path'] for b in rec['backup_paths']]
        lines += ['', 'Recovery directory: ' + str(ctx.recovery / 'repos' / pathlib.Path(rec['repo']).relative_to(H)),
                  'Recovery data is eligible for deletion after ' + ctx.expires + ' in an approved plan.']
    lines += ['', 'Report: ' + str(ctx.log)]
    return '\n'.join(lines) + '\n'


def process(ctx, p, repos):
    rec = {'repo': str(p), 'before': free(), 'backup_paths': [], 'deleted_reproducible': [], 'batch': ctx.stamp}
    notes = None
    try:
        if not valid(ctx, p):
            raise RuntimeError('skipped: not an exact repository root in scope')
        entries = status(p)
        why = process_activity(p) or devenv_services(p) or in_progress(p) or recent(ctx, p, entries)
        if why:
            raise RuntimeError('skipped: ' + why)
        hd = git(p, 'rev-parse', '--verify', '-q', 'HEAD', t=30)
        rec['head'] = hd.stdout.strip() if hd.returncode == 0 else None
        notes = read_notes(ctx, p)
        if notes[0] or notes[1]:
            keep = ctx.run / 'notes' / ('before-' + hashlib.sha1(str(p).encode()).hexdigest()[:16] + '.md')
            keep.parent.mkdir(parents=True, exist_ok=True, mode=0o700)
            keep.write_text(str(p) + '\n\n' + notes[0] + '\n'.join(notes[1]))
            # A concurrent writer may have edited the notes since the read;
            # skip instead of deleting or later overwriting that edit.
            if read_notes(ctx, p) != notes:
                raise RuntimeError('skipped: notes modified concurrently')
            unlink_notes(ctx, p)
            entries = status(p)
        stash(ctx, p, rec, entries)
        tracked = git(p, 'status', '--porcelain=v1', '--untracked-files=no', t=1800)
        if tracked.returncode:
            raise RuntimeError('tracked status failed')
        paths, nested = dry(p)
        rec['dry_paths'], rec['nested'] = paths, nested
        for rel in paths:
            prep(ctx, p, rel, rec, repos)
        left, nested = dry(p)
        for rel in left:
            if not remaining_ok(p, rel):
                raise RuntimeError('unexpected remaining non-reproducible path ' + rel)
        why = process_activity(p)
        if why:
            raise RuntimeError('skipped: became active: ' + why)
        ctx.emit({'event': 'clean_begin', 'repo': str(p), 'candidate_count': len(left), 'nested': nested, 'free': free()})
        c = git(p, 'clean', '-fdx', t=3600)
        rec['clean_output'], rec['clean_rc'] = c.stdout.splitlines(), c.returncode
        if c.returncode:
            raise RuntimeError('git clean failed: ' + c.stderr[:250])
        final, remaining_nested = dry(p)
        if final:
            raise RuntimeError('remaining candidates ' + repr(final[:8]))
        after = git(p, 'status', '--porcelain=v1', '--untracked-files=no', t=1800)
        if after.returncode or after.stdout != tracked.stdout:
            raise RuntimeError('tracked status changed')
        if git(p, 'rev-parse', '--verify', '-q', 'HEAD', t=30).stdout.strip() != (rec['head'] or ''):
            raise RuntimeError('HEAD changed')
        rec.update(result='OK', nested_remaining=remaining_nested, removed_candidates=len(left))
    except Exception as e:  # noqa: BLE001 - every failure is a recorded skip
        rec.update(result='SKIP_OR_PARTIAL', error=str(e)[:400])
    rec['after'] = free()
    rec['delta'] = rec['after'] - rec['before']
    rec['relocated_count'] = len(rec['backup_paths'])
    ctx.emit(rec)
    if notes is not None:
        try:
            # The notes may have been recreated or changed by a concurrent
            # writer after the unlink; compose on top of the latest content so
            # a concurrent edit is not silently overwritten. (Verify-then-mutate
            # is not atomic: a writer with an open descriptor can still race.)
            current = read_notes(ctx, p)
            if current != notes and (current[0] or current[1]):
                notes = current
            touched = rec.get('stash') or rec['backup_paths'] or rec.get('dry_paths')
            if touched:
                write_note(ctx, p, compose_note(ctx, notes[0], notes[1], section(ctx, rec)))
            elif notes[0] or notes[1]:
                write_note(ctx, p, compose_note(ctx, notes[0], notes[1], '') if notes[1] else notes[0])
        except Exception as e:  # noqa: BLE001
            ctx.emit({'event': 'note_error', 'repo': str(p), 'error': str(e)})
    return rec


def load_repos(ctx):
    m = pathlib.Path(ctx.a.manifest).read_bytes()
    if hashlib.sha256(m).hexdigest() != ctx.a.manifest_sha256:
        sys.exit('manifest SHA-256 mismatch')
    data = json.loads(m)
    rs = set()
    for r in data['repositories']:
        p = pathlib.Path(r['repo'])
        rs.add(p)
        for line in r.get('dry_run', {}).get('stdout', '').splitlines():
            if line.startswith('Would skip repository '):
                rs.add(p / line[22:].rstrip('/'))
    rs = sorted(p for p in rs if valid(ctx, p))
    assert H not in rs and not any(p in H.parents for p in rs)
    return rs


def active_builds():
    out = []
    for pid in pathlib.Path('/proc').glob('[0-9]*'):
        try:
            cmd = (pid / 'cmdline').read_bytes().replace(b'\0', b' ').decode(errors='replace')
        except OSError:
            continue
        if any(k in cmd for k in ('nix build', 'nix-build', 'devenv test', 'devenv build', 'nix-store --realise')):
            out.append(pid.name + ' ' + cmd[:120])
    return out


def main(argv=None):
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument('--manifest', required=True)
    ap.add_argument('--manifest-sha256', required=True)
    ap.add_argument('--label', required=True)
    ap.add_argument('--expect-hostname', required=True)
    ap.add_argument('--state-dir', default=os.path.join(os.environ.get('XDG_STATE_HOME', str(H / '.local/state')), 'disk-inventory-cleanup', 'cleanup'))
    ap.add_argument('--root', action='append', default=None)
    ap.add_argument('--exclude', action='append', default=[])
    ap.add_argument('--retention-days', type=int, default=15)
    ap.add_argument('--active-window-hours', type=float, default=24)
    ap.add_argument('--workers', type=int, default=2)
    ap.add_argument('--purge-only', action='store_true')
    ap.add_argument('--simulate-recovery', action='store_true',
                    help='inspect recovery decisions without modifying files')
    ap.add_argument('--gc-project')
    a = ap.parse_args(argv)
    if a.root is None:
        a.root = [str(H / 'Sources'), str(H / 'Documents')]
    if socket.gethostname() != a.expect_hostname:
        sys.exit('unexpected hostname')
    os.umask(0o077)
    ctx = Ctx(a)
    repos = load_repos(ctx)
    if not a.simulate_recovery:
        ctx.recovery.mkdir(parents=True, mode=0o700)
    ctx.emit({'event': 'start', 'batch': ctx.stamp, 'free': free(), 'recovery': str(ctx.recovery), 'retention_days': a.retention_days,
              'active_window_hours': a.active_window_hours})
    purge_ok = purge(ctx, repos)
    if a.purge_only or a.simulate_recovery:
        return 0 if purge_ok else 2
    ctx.emit({'event': 'clean_start', 'repo_count': len(repos), 'home_excluded': H not in repos})
    before = free()
    pending, results = list(repos), []
    while pending:
        level = [p for p in pending if not any(p in q.parents for q in pending if q != p)]
        with concurrent.futures.ThreadPoolExecutor(max_workers=a.workers) as pool:
            results.extend(pool.map(lambda p: process(ctx, p, repos), level))
        pending = [p for p in pending if p not in level]
    after = free()
    ctx.emit({'event': 'clean_finish', 'repo_count': len(repos), 'ok': sum(r['result'] == 'OK' for r in results),
              'exceptions': sum(r['result'] != 'OK' for r in results), 'stashed': sum(1 for r in results if r.get('stash')),
              'relocated': sum(r['relocated_count'] for r in results), 'before': before, 'after': after, 'delta': after - before})
    if not a.gc_project:
        return 0
    builds = active_builds()
    if builds:
        ctx.emit({'event': 'gc_skipped', 'reason': 'active builds', 'builds': builds})
        return 2
    gclog = ctx.run / 'gc.log'
    with gclog.open('w') as f:
        g = subprocess.run(['bash', '-c', 'devenv gc && nix-collect-garbage -d'], cwd=a.gc_project, stdout=f, stderr=subprocess.STDOUT)
    ctx.emit({'event': 'finish', 'gc_rc': g.returncode, 'gc_log': str(gclog), 'after_gc': free()})
    return g.returncode


if __name__ == '__main__':
    sys.exit('This helper is not a CLI; use disk-cleanup.py --dry-run or --apply.')
