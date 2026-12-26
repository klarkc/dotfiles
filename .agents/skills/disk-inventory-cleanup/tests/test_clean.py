"""Synthetic HOME only; exercises scripts/clean.py end to end without touching real data."""
import hashlib
import json
import os
from pathlib import Path
import socket
import subprocess
import sys
import tempfile
import time
import unittest

SCRIPT = Path(__file__).resolve().parents[1] / "scripts" / "clean.py"
OLD = time.time() - 3 * 86400
HEADER = "# Generated runtime environment. Do not edit manually.\nRUNTIME_X=1\n"


class CleanTest(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory()
        self.home = Path(self.tmp.name) / "home"
        self.home.mkdir()
        self.env = dict(os.environ, HOME=str(self.home), GIT_CONFIG_NOSYSTEM="1", GIT_CONFIG_GLOBAL=os.devnull,
                        GIT_AUTHOR_NAME="Test", GIT_AUTHOR_EMAIL="test@example.invalid",
                        GIT_COMMITTER_NAME="Test", GIT_COMMITTER_EMAIL="test@example.invalid")
        self.env.pop("XDG_STATE_HOME", None)
        self.git(self.home, "init")
        (self.home / "precious.txt").write_text("home data")
        self.state = self.home / ".local/state/cleanup"
        self.note = "." + socket.gethostname() + "-cleanup.md"

    def tearDown(self):
        self.tmp.cleanup()

    def git(self, path, *args):
        return subprocess.run(["git", "-C", str(path), *args], env=self.env, check=True,
                              capture_output=True, text=True).stdout

    def repo(self, name):
        repo = self.home / "Sources" / name
        repo.mkdir(parents=True)
        self.git(repo, "init")
        (repo / ".gitignore").write_text(".android-home\n.android\n.env.local\n.devenv\nnode_modules\n")
        (repo / "devenv.nix").write_text('{ env.ANDROID_HOME_PATH = ".android-home"; }\n')
        (repo / "tracked.txt").write_text("v1\n")
        self.git(repo, "add", ".")
        self.git(repo, "commit", "-m", "fixture")
        (repo / ".android-home/android-sdk").mkdir(parents=True)
        (repo / ".android-home/android-sdk/adb").write_text("sdk")
        (repo / ".android-home/.solofield-sdk-source").write_text("/nix/store/example-sdk\n")
        (repo / ".env.local").write_text("SECRET_FIXTURE=1\n")
        (repo / "node_modules/pkg").mkdir(parents=True)
        (repo / ".devenv/state/postgres").mkdir(parents=True)
        (repo / ".devenv/state/postgres/PG_VERSION").write_text("16")
        (repo / ".devenv/state/runtime.env").write_text(HEADER)
        (repo / ".devenv/profile").write_text("generated")
        return repo

    def age(self, *paths):
        for root in paths:
            for dirpath, dirnames, filenames in os.walk(root):
                for n in dirnames + filenames:
                    os.utime(os.path.join(dirpath, n), (OLD, OLD), follow_symlinks=False)
            os.utime(root, (OLD, OLD))

    def run_clean(self, repos, *extra, check=True):
        manifest = self.home / ".local/state/manifest.json"
        manifest.parent.mkdir(parents=True, exist_ok=True)
        manifest.write_text(json.dumps({"repositories": [{"repo": str(r), "dry_run": {"stdout": ""}} for r in repos]}))
        sha = hashlib.sha256(manifest.read_bytes()).hexdigest()
        r = subprocess.run([sys.executable, "-I", str(SCRIPT), "--manifest", str(manifest), "--manifest-sha256", sha,
                            "--label", "test-run", "--expect-hostname", socket.gethostname(), "--state-dir", str(self.state),
                            "--root", str(self.home / "Sources"), "--workers", "1", *extra],
                           env=self.env, capture_output=True, text=True)
        if check:
            self.assertEqual(r.returncode, 0, r.stderr)
        rows = [json.loads(line) for line in r.stdout.splitlines() if line.startswith("{")]
        return rows

    def result(self, rows, repo):
        return next(x for x in rows if x.get("repo") == str(repo) and "result" in x)

    def test_reproducible_deleted_unique_relocated_and_note_written(self):
        repo = self.repo("project")
        (repo / "tracked.txt").write_text("local change\n")
        self.age(repo)
        rows = self.run_clean([repo])
        res = self.result(rows, repo)
        self.assertEqual(res["result"], "OK", res)
        self.assertFalse((repo / ".android-home").exists())
        self.assertFalse((repo / "node_modules").exists())
        relocated = sorted(x["path"] for x in rows if x.get("event") == "relocated")
        self.assertEqual(relocated, [".devenv/state/postgres", ".env.local"])
        self.assertFalse(any(".android-home" in str(p) for p in self.state.rglob("*")))
        stash = res["stash"]
        self.assertEqual(self.git(repo, "rev-parse", res["stash_ref"]).strip(), stash)
        note = (repo / self.note).read_text()
        self.assertIn(stash, note)
        self.assertIn("expires and is deleted on or after", note)
        self.assertIn(".env.local", note)
        self.assertEqual((self.home / "precious.txt").read_text(), "home data")

    def test_note_is_cumulative_across_runs(self):
        repo = self.repo("project")
        self.age(repo)
        self.run_clean([repo])
        (repo / "node_modules/pkg").mkdir(parents=True)
        self.age(repo)
        rows = self.run_clean([repo])
        self.assertEqual(self.result(rows, repo)["result"], "OK")
        note = (repo / self.note).read_text()
        self.assertEqual(note.count("(test-run)"), 2, note)
        self.assertEqual(note.count("# Disk cleanup evidence"), 1)

    def test_recent_edit_is_work_in_progress(self):
        repo = self.repo("project")
        self.age(repo)
        (repo / "draft.txt").write_text("fresh untracked work")
        rows = self.run_clean([repo])
        self.assertIn("recently edited draft.txt", self.result(rows, repo)["error"])
        self.assertTrue((repo / ".android-home").exists())
        self.assertFalse((repo / self.note).exists())

    def test_merge_in_progress_is_skipped_and_index_untouched(self):
        repo = self.repo("project")
        self.age(repo)
        gitdir = repo / ".git"
        (gitdir / "MERGE_HEAD").write_text(self.git(repo, "rev-parse", "HEAD"))
        os.utime(gitdir / "MERGE_HEAD", (OLD, OLD))
        before = (gitdir / "index").stat().st_mtime
        rows = self.run_clean([repo])
        self.assertIn("MERGE_HEAD", self.result(rows, repo)["error"])
        self.assertEqual((gitdir / "index").stat().st_mtime, before)
        self.assertTrue((repo / ".env.local").exists())

    def test_purge_reproducible_now_and_unique_after_retention(self):
        repo = self.repo("project")
        self.age(repo)
        fresh = self.state / "20991231T000000/recovery/repos/Sources/project"
        old = self.state / "20200101T000000/recovery/repos/Sources/project"
        for tree in (fresh, old):
            (tree / ".android-home/android-sdk").mkdir(parents=True)
            (tree / ".android-home/.solofield-sdk-source").write_text("/nix/store/example-sdk\n")
            (tree / ".env.local").parent.mkdir(parents=True, exist_ok=True)
            (tree / ".env.local").write_text("X=1\n")
            (tree / ".devenv/state").mkdir(parents=True)
            (tree / ".devenv/state/runtime.env").write_text(HEADER)
        (old / ".old-cleanup-note").write_text("x")
        (old / ("." + socket.gethostname() + "-cleanup-20200101.md")).write_text("legacy evidence")
        rows = self.run_clean([repo], "--purge-only")
        self.assertFalse((fresh / ".android-home").exists())
        self.assertFalse((fresh / ".devenv/state/runtime.env").exists())
        self.assertTrue((fresh / ".env.local").exists())
        self.assertFalse((self.state / "20200101T000000/recovery/repos").exists())
        note = (repo / self.note).read_text()
        self.assertIn("expired and was deleted", note)
        self.assertTrue(any(x.get("event") == "purge_finish" for x in rows))

    def test_home_is_never_a_target(self):
        rows = self.run_clean([self.home])
        self.assertTrue(any(x.get("event") == "clean_start" and x["repo_count"] == 0 for x in rows))
        self.assertEqual((self.home / "precious.txt").read_text(), "home data")

    def test_invalid_manifest_cannot_purge_recovery(self):
        sdk = self.state / "20991231T000000/recovery/repos/Sources/missing/.android-home/android-sdk"
        sdk.mkdir(parents=True)
        manifest = self.home / "manifest.json"
        manifest.write_text('{"repositories":[]}')
        result = subprocess.run(
            [sys.executable, "-I", str(SCRIPT), "--manifest", str(manifest),
             "--manifest-sha256", "0" * 64, "--label", "test",
             "--expect-hostname", socket.gethostname(), "--state-dir", str(self.state),
             "--root", str(self.home / "Sources"), "--purge-only"],
            env=self.env, capture_output=True, text=True)
        self.assertNotEqual(result.returncode, 0)
        self.assertTrue(sdk.exists())

    def test_recovery_sdk_without_source_proof_is_preserved(self):
        sdk = self.state / "20991231T000000/recovery/repos/Sources/missing/.android-home/android-sdk"
        sdk.mkdir(parents=True)
        (sdk / "contents").write_text("unclassified data")
        self.run_clean([], "--purge-only")
        self.assertTrue(sdk.exists())
        self.assertTrue((sdk / "contents").exists())

    def test_purge_does_not_touch_active_repository_or_its_note(self):
        repo = self.repo("project")
        self.age(repo)
        (repo / "draft.txt").write_text("work in progress")
        old = self.state / "20200101T000000/recovery/repos/Sources/project"
        (old / ".android-home/android-sdk").mkdir(parents=True)
        (old / ".android-home/android-sdk/contents").write_text("sdk")
        (old / ".env.local").write_text("unique")
        note = repo / self.note
        note.write_text("Existing evidence\n")
        self.run_clean([repo], "--purge-only")
        self.assertTrue((old / ".android-home/android-sdk/contents").exists())
        self.assertTrue((old / ".env.local").exists())
        self.assertEqual(note.read_text(), "Existing evidence\n")


if __name__ == "__main__":
    unittest.main()
