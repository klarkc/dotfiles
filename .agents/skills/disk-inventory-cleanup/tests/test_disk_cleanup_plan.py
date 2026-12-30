"""Read-only plan tests with synthetic repositories."""
import importlib.util
import hashlib
import json
import os
from pathlib import Path
import shutil
from types import SimpleNamespace
from unittest import mock
import subprocess
import sys
import tempfile
import time
import unittest

SCRIPTS = Path(__file__).resolve().parents[1] / "scripts"
sys.path.insert(0, str(SCRIPTS))
spec = importlib.util.spec_from_file_location("disk_cleanup_plan", SCRIPTS / "disk-cleanup.py")
plan = importlib.util.module_from_spec(spec)
spec.loader.exec_module(plan)


class PlanTest(unittest.TestCase):
    def test_legacy_script_is_not_a_cleanup_cli(self):
        result = subprocess.run([sys.executable, "-I", str(SCRIPTS / "clean.py"), "--help"],
                                capture_output=True, text=True)
        self.assertNotEqual(result.returncode, 0)
        self.assertIn("disk-cleanup.py", result.stderr)

    def test_mixed_candidate_classification_and_bytes(self):
        with tempfile.TemporaryDirectory() as temp:
            repo = Path(temp)
            (repo / ".devenv/state/postgres").mkdir(parents=True)
            (repo / ".devenv/state/postgres/data").write_text("unique")
            (repo / ".devenv/profile").write_text("generated")
            result = plan.classify(repo, ".devenv", [repo])
            self.assertEqual([{k: v for k, v in item.items() if k != "fingerprint"} for item in result], [
                {"path": ".devenv/profile", "operation": "relocate", "bytes": 9},
                {"path": ".devenv/state/postgres", "operation": "relocate", "bytes": 6},
            ])
            self.assertEqual((repo / ".devenv/state/postgres/data").read_text(), "unique")

    def test_candidate_fingerprint_detects_same_size_edit(self):
        with tempfile.TemporaryDirectory() as temp:
            repo = Path(temp)
            (repo / "node_modules").mkdir()
            data = repo / "node_modules/data"
            data.write_text("first")
            before = plan.classify(repo, "node_modules", [repo])
            data.write_text("other")
            after = plan.classify(repo, "node_modules", [repo])
            self.assertEqual(before[0]["bytes"], after[0]["bytes"])
            self.assertNotEqual(before[0]["fingerprint"], after[0]["fingerprint"])

    def test_local_properties_is_preserved_as_unique_configuration(self):
        with tempfile.TemporaryDirectory() as temp:
            repo = Path(temp)
            (repo / "local.properties").write_text("user-specific configuration")
            self.assertEqual(plan.classify(repo, "local.properties", [repo])[0]["operation"], "relocate")

    def test_generated_names_and_headers_do_not_prove_contents_reproducible(self):
        with tempfile.TemporaryDirectory() as temp:
            repo = Path(temp)
            for name in ("node_modules", "coverage", ".cache"):
                directory = repo / name
                directory.mkdir()
                (directory / "user-data").write_text("preserve")
                with self.subTest(name=name):
                    self.assertEqual(plan.classify(repo, name, [repo])[0]["operation"], "relocate")
            state = repo / ".devenv/state"
            state.mkdir(parents=True)
            (state / "runtime.env").write_text("# Generated runtime environment\nunique=1\n")
            self.assertEqual(plan.classify(repo, ".devenv/state/runtime.env", [repo])[0]["operation"],
                             "relocate")

    def test_exact_indexed_blob_proves_only_whitelisted_regular_copy(self):
        with tempfile.TemporaryDirectory() as temp:
            repo = Path(temp)
            subprocess.run(["git", "init", "-q", str(repo)], check=True)
            source = repo / "tracked-source"
            source.write_bytes(b"reconstructable fixture\n")
            subprocess.run(["git", "-C", str(repo), "add", "tracked-source"], check=True)
            env = dict(os.environ, GIT_AUTHOR_NAME="Test", GIT_AUTHOR_EMAIL="test@example.invalid",
                       GIT_COMMITTER_NAME="Test", GIT_COMMITTER_EMAIL="test@example.invalid")
            subprocess.run(["git", "-C", str(repo), "commit", "-qm", "fixture"], env=env, check=True)
            candidate = repo / ".devenv.flake.nix"
            candidate.write_bytes(source.read_bytes())
            result = plan.classify(repo, candidate.name, [repo])[0]
            self.assertEqual(result["operation"], "delete_reproducible")
            self.assertEqual(result["evidence"]["tracked_path"], "tracked-source")
            self.assertEqual(result["bytes"], candidate.stat().st_size)
            candidate.write_bytes(b"local changes\n")
            self.assertEqual(plan.classify(repo, candidate.name, [repo])[0]["operation"], "relocate")
            candidate.write_bytes(source.read_bytes())
            candidate.chmod(0o600)
            self.assertEqual(plan.classify(repo, candidate.name, [repo])[0]["operation"], "relocate")
            private = repo / ".env.local"
            private.write_bytes(source.read_bytes())
            self.assertEqual(plan.classify(repo, private.name, [repo])[0]["operation"], "relocate")
            candidate.chmod(0o644)
            alias = repo / "hardlink"
            os.link(candidate, alias)
            self.assertEqual(plan.classify(repo, candidate.name, [repo])[0]["operation"], "relocate")
            alias.unlink()
            source.write_bytes(b"changed tracked source\n")
            subprocess.run(["git", "-C", str(repo), "add", "tracked-source"], check=True)
            self.assertEqual(plan.classify(repo, candidate.name, [repo])[0]["operation"], "relocate")

    def test_classification_blocks_candidate_changed_during_evidence_check(self):
        with tempfile.TemporaryDirectory() as temp:
            repo = Path(temp)
            candidate = repo / ".devenv.flake.nix"
            candidate.write_text("first")
            def change(*args):
                candidate.write_text("changed")
                return {"kind": "fabricated"}
            with mock.patch.object(plan, "indexed_copy_evidence", side_effect=change):
                result = plan.classify(repo, candidate.name, [repo])[0]
            self.assertEqual(result["operation"], "block")
            self.assertIn("changed during classification", result["reason"])

    def test_coverage_tree_requires_proof_for_every_entry(self):
        with tempfile.TemporaryDirectory() as temp:
            repo = Path(temp)
            subprocess.run(["git", "init", "-q", str(repo)], check=True)
            source = repo / "tracked-report"
            source.write_bytes(b"synthetic coverage\n")
            subprocess.run(["git", "-C", str(repo), "add", "tracked-report"], check=True)
            env = dict(os.environ, GIT_AUTHOR_NAME="Test", GIT_AUTHOR_EMAIL="test@example.invalid",
                       GIT_COMMITTER_NAME="Test", GIT_COMMITTER_EMAIL="test@example.invalid")
            subprocess.run(["git", "-C", str(repo), "commit", "-qm", "fixture"], env=env, check=True)
            coverage = repo / "coverage"
            coverage.mkdir(mode=0o755)
            report = coverage / "lcov.info"
            report.write_bytes(source.read_bytes())
            row = plan.classify(repo, "coverage", [repo])[0]
            self.assertEqual(row["operation"], "delete_reproducible")
            self.assertEqual(row["evidence"]["files"][0]["path"], "lcov.info")
            self.assertEqual(row["evidence"]["files"][0]["tracked_path"], "tracked-report")
            report.write_bytes(b"not reproducible")
            self.assertEqual(plan.classify(repo, "coverage", [repo])[0]["operation"], "relocate")
            report.write_bytes(source.read_bytes())
            coverage.chmod(0o700)
            self.assertEqual(plan.classify(repo, "coverage", [repo])[0]["operation"], "relocate")
            coverage.chmod(0o755)
            (coverage / "nested").mkdir()
            self.assertEqual(plan.classify(repo, "coverage", [repo])[0]["operation"], "relocate")
            (coverage / "nested").rmdir()
            (coverage / ".env.local").write_bytes(source.read_bytes())
            self.assertEqual(plan.classify(repo, "coverage", [repo])[0]["operation"], "relocate")
            (coverage / ".env.local").unlink()
            report.unlink()
            report.symlink_to(source)
            self.assertEqual(plan.classify(repo, "coverage", [repo])[0]["operation"], "relocate")

    def test_approved_indexed_copy_is_deleted_in_synthetic_repository(self):
        with tempfile.TemporaryDirectory() as temp:
            home = Path(temp) / "home"
            repo = home / "Sources/project"
            repo.mkdir(parents=True)
            env = dict(os.environ, HOME=str(home), GIT_CONFIG_NOSYSTEM="1",
                       GIT_CONFIG_GLOBAL=os.devnull, GIT_AUTHOR_NAME="Test",
                       GIT_AUTHOR_EMAIL="test@example.invalid", GIT_COMMITTER_NAME="Test",
                       GIT_COMMITTER_EMAIL="test@example.invalid")
            def git(*args):
                subprocess.run(["git", "-C", str(repo), *args], env=env, check=True,
                               stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)
            git("init")
            (repo / ".gitignore").write_text(".devenv.flake.nix\ncoverage\n")
            source = repo / "source.nix"
            source.write_text("synthetic tracked source\n")
            git("add", ".")
            git("commit", "-m", "fixture")
            copy = repo / ".devenv.flake.nix"
            copy.write_text(source.read_text())
            coverage = repo / "coverage"
            coverage.mkdir(mode=0o755)
            report = coverage / "lcov.info"
            report.write_text(source.read_text())
            planfile = home / "plan.json"
            with mock.patch.dict(os.environ, env, clear=True), \
                 mock.patch.object(plan.Path, "home", return_value=home), \
                 mock.patch.object(plan.clean, "H", home), \
                 mock.patch.object(plan.clean, "process_activity", return_value=None), \
                 mock.patch.object(plan.clean, "recent", return_value=None):
                def write_plan():
                    payload = plan.make_plan([home / "Sources"], home / "state")
                    raw = json.dumps(payload).encode()
                    planfile.write_bytes(raw)
                    return payload, hashlib.sha256(raw).hexdigest()
                payload, sha = write_plan()
                self.assertEqual(payload["estimated_removable_logical_bytes"],
                                 copy.stat().st_size + report.stat().st_size)
                candidates = {row["path"]: row for row in payload["repositories"][0]["candidates"]}
                self.assertEqual(candidates[copy.name]["evidence"]["tracked_path"], "source.nix")
                self.assertEqual(candidates["coverage"]["evidence"]["files"][0]["tracked_path"], "source.nix")
                extra = coverage / "private"
                extra.write_text("preserve")
                with self.assertRaisesRegex(ValueError, "changed or became active"):
                    plan.apply_plan(planfile, sha, home / "state")
                self.assertEqual(extra.read_text(), "preserve")
                self.assertTrue(report.exists())
                extra.unlink()
                _, sha = write_plan()
                result = plan.apply_plan(planfile, sha, home / "state")
                self.assertEqual(result[0]["result"], "cleaned")
                self.assertFalse(copy.exists())
                self.assertFalse(coverage.exists())
                self.assertEqual(source.read_text(), "synthetic tracked source\n")

    def test_verify_rejects_hash_and_repository_changes(self):
        with tempfile.TemporaryDirectory() as temp:
            root = Path(temp) / "root"
            root.mkdir()
            manifest = {"roots": [str(root)], "discovery_errors": [],
                        "repositories": [{"repo": str(root / "repo")}]}
            digest = hashlib.sha256(json.dumps(manifest, sort_keys=True, ensure_ascii=True).encode()).hexdigest()
            row = {"repo": str(root / "repo"), "skip_reason": None, "head": "original",
                   "tracked_status": "M  file", "git_candidates": ["node_modules"],
                   "candidates": [{"path": "node_modules", "fingerprint": "original"}]}
            approved = {"version": 1, "hostname": plan.socket.gethostname(), "manifest": manifest,
                        "manifest_sha256": digest, "repositories": [row]}
            file = Path(temp) / "plan.json"
            raw = json.dumps(approved).encode()
            file.write_bytes(raw)
            sha = hashlib.sha256(raw).hexdigest()
            with mock.patch.object(plan.Path, "home", return_value=Path(temp)), \
                 mock.patch.object(plan, "make_plan", return_value={"manifest": manifest, "repositories": [row]}):
                self.assertEqual(plan.verify_plan(file, sha, root), approved)
                with self.assertRaisesRegex(ValueError, "plan SHA"):
                    plan.verify_plan(file, "0" * 64, root)
            for change in ({"head": "changed"}, {"tracked_status": ""},
                           {"git_candidates": ["new"]}, {"skip_reason": "active"},
                           {"candidates": [{"path": "node_modules", "fingerprint": "changed"}]}):
                with self.subTest(change=change), \
                     mock.patch.object(plan.Path, "home", return_value=Path(temp)), \
                     mock.patch.object(plan, "make_plan", return_value={
                         "manifest": manifest, "repositories": [dict(row, **change)]}):
                    with self.assertRaisesRegex(ValueError, "changed or became active"):
                        plan.verify_plan(file, sha, root)

    def test_verify_rejects_previously_skipped_repo_becoming_eligible(self):
        with tempfile.TemporaryDirectory() as temp:
            root = Path(temp) / "root"
            root.mkdir()
            repo = str(root / "repo")
            manifest = {"roots": [str(root)], "discovery_errors": [],
                        "repositories": [{"repo": repo}]}
            digest = hashlib.sha256(json.dumps(manifest, sort_keys=True, ensure_ascii=True).encode()).hexdigest()
            row = {"repo": repo, "skip_reason": "active"}
            approved = {"version": 1, "hostname": plan.socket.gethostname(), "manifest": manifest,
                        "manifest_sha256": digest, "repositories": [row]}
            file = Path(temp) / "plan.json"
            raw = json.dumps(approved).encode()
            file.write_bytes(raw)
            with mock.patch.object(plan.Path, "home", return_value=Path(temp)), \
                 mock.patch.object(plan, "make_plan", return_value={
                     "manifest": manifest, "repositories": [dict(row, skip_reason=None)]}):
                with self.assertRaisesRegex(ValueError, "became eligible"):
                    plan.verify_plan(file, hashlib.sha256(raw).hexdigest(), root)

    def test_embedded_repository_blocks_candidate(self):
        with tempfile.TemporaryDirectory() as temp:
            repo = Path(temp)
            (repo / "node_modules/nested/.git").mkdir(parents=True)
            result = plan.classify(repo, "node_modules", [repo])
            self.assertEqual(result[0]["operation"], "block")

    def test_relocation_journals_and_does_not_overwrite(self):
        with tempfile.TemporaryDirectory() as temp:
            root = Path(temp)
            repo = root / "repo"
            repo.mkdir()
            recovery = root / "recovery"
            recovery.mkdir(mode=0o700)
            source = repo / ".env.local"
            source.write_text("unique")
            journal = plan.Journal(root / "report.jsonl")
            try:
                expected = plan.fingerprint(source)
                (recovery / source.name).write_text("existing")
                with self.assertRaises(FileExistsError):
                    plan.relocate_verified(repo, source.name, recovery, expected, journal, lambda: None)
                self.assertEqual(source.read_text(), "unique")
                self.assertEqual((recovery / source.name).read_text(), "existing")
                (recovery / source.name).unlink()
                plan.relocate_verified(repo, source.name, recovery, expected, journal, lambda: None)
            finally:
                journal.close()
            self.assertFalse(source.exists())
            self.assertEqual((recovery / source.name).read_text(), "unique")
            rows = [json.loads(line) for line in (root / "report.jsonl").read_text().splitlines()]
            self.assertEqual([r["event"] for r in rows],
                             ["relocate_intent", "relocate_intent", "relocated"])
            self.assertEqual((root / "report.jsonl").stat().st_mode & 0o777, 0o600)

    def test_relocation_aborts_if_source_changes_before_move(self):
        with tempfile.TemporaryDirectory() as temp:
            root = Path(temp)
            repo = root / "repo"
            repo.mkdir()
            recovery = root / "recovery"
            recovery.mkdir(mode=0o700)
            source = repo / "unique"
            source.write_text("first")
            expected = plan.fingerprint(source)
            journal = plan.Journal(root / "report.jsonl")
            try:
                with self.assertRaisesRegex(ValueError, "source changed"):
                    plan.relocate_verified(repo, "unique", recovery, expected, journal,
                                           lambda: source.write_text("other"))
            finally:
                journal.close()
            self.assertEqual(source.read_text(), "other")
            self.assertFalse((recovery / "unique").exists())

    def test_relocation_rejects_symlink_parent(self):
        with tempfile.TemporaryDirectory() as temp:
            root = Path(temp)
            repo = root / "repo"
            repo.mkdir()
            outside = root / "outside"
            outside.mkdir()
            (outside / "unique").write_text("preserve")
            (repo / "link").symlink_to(outside, target_is_directory=True)
            recovery = root / "recovery"
            recovery.mkdir(mode=0o700)
            journal = plan.Journal(root / "report.jsonl")
            try:
                with self.assertRaises(OSError):
                    plan.relocate_verified(repo, "link/unique", recovery, "unused", journal, lambda: None)
            finally:
                journal.close()
            self.assertEqual((outside / "unique").read_text(), "preserve")

    def test_note_creation_never_overwrites_concurrent_note(self):
        with tempfile.TemporaryDirectory() as temp:
            home = Path(temp)
            repo = home / "project"
            repo.mkdir()
            note = repo / ("." + plan.socket.gethostname() + "-cleanup.md")
            note.write_text("concurrent evidence")
            journal = plan.Journal(home / "report.jsonl")
            try:
                with mock.patch.object(plan.Path, "home", return_value=home), \
                     self.assertRaises(FileExistsError):
                    plan.write_new_note(repo, {"candidates": []}, [], home, journal)
            finally:
                journal.close()
            self.assertEqual(note.read_text(), "concurrent evidence")
            events = [json.loads(line)["event"] for line in (home / "report.jsonl").read_text().splitlines()]
            self.assertEqual(events, ["note_intent"])

    def test_cumulative_note_keeps_prior_bytes_verbatim(self):
        previous = b"earlier evidence\xff\n"
        result = plan.cumulative_note(previous, b"new section\n")
        self.assertEqual(result, previous + b"\nnew section\n")
        self.assertEqual(plan.cumulative_note(b"no newline", b"new\n"), b"no newline\n\nnew\n")

    def test_create_cumulative_note_preserves_previous_evidence(self):
        with tempfile.TemporaryDirectory() as temp:
            home = Path(temp)
            repo = home / "project"
            repo.mkdir()
            previous = b"previous evidence\xff\n"
            journal = plan.Journal(home / "report.jsonl")
            try:
                with mock.patch.object(plan.Path, "home", return_value=home):
                    plan.write_new_note(repo, {"candidates": []}, [], home, journal, previous=previous)
            finally:
                journal.close()
            note = repo / ("." + plan.socket.gethostname() + "-cleanup.md")
            contents = note.read_bytes()
            self.assertTrue(contents.startswith(previous + b"\n"))
            self.assertIn(b"eligible for deletion after", contents)
            self.assertIn(b"in an approved plan", contents)
            events = [json.loads(line)["event"] for line in (home / "report.jsonl").read_text().splitlines()]
            self.assertEqual(events, ["note_intent", "note_created"])

    def test_existing_notes_detected_without_following_symlinks(self):
        with tempfile.TemporaryDirectory() as temp:
            repo = Path(temp)
            (repo / ".test-host-cleanup.md").write_text("current")
            (repo / ".test-host-cleanup-20200101.md").symlink_to(repo / "missing")
            (repo / ".test-host-cleanup-cache").write_text("not a note")
            self.assertEqual(plan.existing_notes(repo, "test-host"), [
                ".test-host-cleanup-20200101.md", ".test-host-cleanup.md"])

    def test_collectors_run_only_when_planned_and_stop_on_failure(self):
        with tempfile.TemporaryDirectory() as temp:
            root = Path(temp)
            project = root / "project"
            project.mkdir()
            (project / "devenv.nix").write_text("{}")
            run = root / "run"
            run.mkdir()
            journal = plan.Journal(run / "report.jsonl")
            commands = [["devenv", "gc"], ["nix-collect-garbage", "-d"]]
            approved = {"collectors": [], "repositories": [{"repo": str(project)}]}
            try:
                with mock.patch.object(plan, "verify_plan"), \
                     mock.patch.object(plan.clean, "active_builds", return_value=[]), \
                     mock.patch.object(plan.clean, "process_activity", return_value=None), \
                     mock.patch.object(plan, "run_collector_command", return_value=0) as execute:
                    plan.apply_collectors(approved, root / "plan", "hash", root, run, journal)
                    execute.assert_not_called()
                    approved["collectors"] = [{"project": str(project), "commands": commands}]
                    plan.apply_collectors(approved, root / "plan", "hash", root, run, journal)
                    self.assertEqual([call.args[0] for call in execute.call_args_list], commands)
                failure_run = root / "failure"
                failure_run.mkdir()
                with mock.patch.object(plan, "verify_plan"), \
                     mock.patch.object(plan.clean, "active_builds", return_value=[]), \
                     mock.patch.object(plan.clean, "process_activity", return_value=None), \
                     mock.patch.object(plan, "run_collector_command", return_value=1) as execute:
                    with self.assertRaisesRegex(RuntimeError, "collector failed"):
                        plan.apply_collectors(approved, root / "plan", "hash", root, failure_run, journal)
                    execute.assert_called_once()
                active_run = root / "active"
                active_run.mkdir()
                with mock.patch.object(plan, "verify_plan"), \
                     mock.patch.object(plan.clean, "active_builds", return_value=["build"]), \
                     mock.patch.object(plan, "run_collector_command") as execute:
                    with self.assertRaisesRegex(RuntimeError, "active builds"):
                        plan.apply_collectors(approved, root / "plan", "hash", root, active_run, journal)
                    execute.assert_not_called()
            finally:
                journal.close()
            self.assertEqual((run / "collectors.log").stat().st_mode & 0o777, 0o600)

    def test_recovery_plan_lists_fresh_and_blocks_unverifiable_expired_tree(self):
        with tempfile.TemporaryDirectory() as temp:
            state = Path(temp) / "state"
            old = state / "20200101T000000" / "recovery" / "repos" / "unknown"
            fresh = state / "20990101T000000" / "recovery" / "repos" / "unknown"
            for directory in (old, fresh):
                directory.mkdir(parents=True)
                (directory / "data").write_text("preserve")
            ctx = SimpleNamespace(state=state, run=state / "current", now=time.time())
            result = plan.plan_recovery(ctx, [])
            self.assertEqual(len(result["within_retention"]), 1)
            self.assertGreater(result["within_retention"][0]["remaining_seconds"], 0)
            self.assertEqual(len(result["expired_blocked"]), 1)
            self.assertIn("exclusive access", result["expired_blocked"][0]["reason"])
            self.assertEqual(result["expired_in_plan"], [])
            self.assertEqual((old / "data").read_text(), "preserve")
            self.assertEqual((fresh / "data").read_text(), "preserve")
            with mock.patch.object(plan.clean, "recovery_tree_blocker", return_value=None):
                result = plan.plan_recovery(ctx, [])
            self.assertIn("exclusive access", result["expired_blocked"][0]["reason"])
            self.assertEqual(result["expired_in_plan"], [])

    def test_approved_recovery_deletion_fails_closed_without_exclusivity(self):
        with tempfile.TemporaryDirectory() as temp:
            root = Path(temp)
            recovery = root / "recovery"
            recovery.mkdir()
            data = recovery / "data"
            data.write_text("preserve")
            with self.assertRaisesRegex(ValueError, "exclusive access"):
                plan.purge_verified({"path": str(recovery)}, {}, mock.Mock(), root)
            self.assertEqual(data.read_text(), "preserve")

    def test_recovery_expiring_after_planning_is_kept_and_reported(self):
        with tempfile.TemporaryDirectory() as temp:
            root = Path(temp)
            tree = root / "recovery"
            tree.mkdir()
            data = tree / "data"
            data.write_text("preserve")
            approved = {"recovery": {"within_retention": [{
                "path": str(tree), "expires_at": "2000-01-01T00:00:00+00:00"
            }]}}
            journal = mock.Mock()
            result = plan.apply_recovery(approved, root, root, journal)
            self.assertEqual(result[0]["result"], "expired_kept")
            self.assertEqual(data.read_text(), "preserve")

    def test_dry_run_preserves_files_and_apply_fails_closed(self):
        with tempfile.TemporaryDirectory() as temp:
            home = Path(temp) / "home"
            repo = home / "Sources/project"
            repo.mkdir(parents=True)
            env = dict(os.environ, HOME=str(home), GIT_CONFIG_NOSYSTEM="1",
                       GIT_CONFIG_GLOBAL=os.devnull, GIT_AUTHOR_NAME="Test",
                       GIT_AUTHOR_EMAIL="test@example.invalid", GIT_COMMITTER_NAME="Test",
                       GIT_COMMITTER_EMAIL="test@example.invalid")
            env.pop("XDG_STATE_HOME", None)
            def git(*args):
                subprocess.run(["git", "-C", str(repo), *args], env=env, check=True,
                               stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)
            git("init")
            (repo / ".gitignore").write_text("node_modules\n")
            git("add", ".gitignore")
            git("commit", "-m", "fixture")
            (repo / "node_modules").mkdir()
            data = repo / "node_modules/data"
            data.write_text("generated")
            cmd = [sys.executable, "-I", str(SCRIPTS / "disk-cleanup.py")]
            result = subprocess.run([*cmd, "--dry-run", "--root", str(home / "Sources")],
                                    env=env, capture_output=True, text=True, check=True)
            payload = json.loads(result.stdout)
            self.assertEqual(payload["repositories"][0]["candidates"][0]["bytes"], 9)
            self.assertEqual(payload["estimated_removable_logical_bytes"], 0)
            self.assertEqual(data.read_text(), "generated")
            applied = subprocess.run([*cmd, "--apply"], env=env, capture_output=True)
            self.assertNotEqual(applied.returncode, 0)
            self.assertEqual(data.read_text(), "generated")

    def test_apply_revalidates_and_preserves_staged_work(self):
        with tempfile.TemporaryDirectory() as temp:
            home = Path(temp) / "home"
            repo = home / "Sources/project"
            repo.mkdir(parents=True)
            env = dict(os.environ, HOME=str(home), GIT_CONFIG_NOSYSTEM="1",
                       GIT_CONFIG_GLOBAL=os.devnull, GIT_AUTHOR_NAME="Test",
                       GIT_AUTHOR_EMAIL="test@example.invalid", GIT_COMMITTER_NAME="Test",
                       GIT_COMMITTER_EMAIL="test@example.invalid")
            def git(*args):
                return subprocess.run(["git", "-C", str(repo), *args], env=env, check=True,
                                      stdout=subprocess.PIPE, stderr=subprocess.PIPE, text=True).stdout
            git("init")
            (repo / ".gitignore").write_text("node_modules\n.env.local\n")
            (repo / "devenv.nix").write_text("{}")
            (repo / "tracked").write_text("initial")
            git("add", ".")
            git("commit", "-m", "fixture")
            git("branch", "preserve-feature")
            linked_worktree = home / "linked-worktree"
            git("worktree", "add", "--detach", str(linked_worktree))
            (repo / "tracked").write_text("staged work")
            git("add", "tracked")
            (repo / "node_modules").mkdir()
            data = repo / "node_modules/data"
            data.write_text("generated")
            planfile = home / "plan.json"
            with mock.patch.object(plan.Path, "home", return_value=home), \
                 mock.patch.object(plan.clean, "H", home), \
                 mock.patch.object(plan.clean, "process_activity", return_value=None), \
                 mock.patch.object(plan.clean, "recent", return_value=None):
                planned_gc = plan.make_plan([home / "Sources"], home / "state", repo)
                self.assertEqual(planned_gc["collectors"], [{
                    "project": str(repo),
                    "commands": [["devenv", "gc"], ["nix-collect-garbage", "-d"]]}])
                def write_plan():
                    payload = plan.make_plan([home / "Sources"], home / "state")
                    raw = json.dumps(payload).encode()
                    planfile.write_bytes(raw)
                    return hashlib.sha256(raw).hexdigest()
                sha = write_plan()
                with self.assertRaisesRegex(ValueError, "plan SHA"):
                    plan.apply_plan(planfile, "0" * 64, home / "state")
                (repo / "extra").write_text("new candidate")
                with self.assertRaisesRegex(ValueError, "changed or became active"):
                    plan.apply_plan(planfile, sha, home / "state")
                (repo / "extra").unlink()
                data.write_text("different")
                with self.assertRaisesRegex(ValueError, "changed or became active"):
                    plan.apply_plan(planfile, sha, home / "state")
                self.assertTrue(data.exists())
                sha = write_plan()
                note = repo / ("." + plan.socket.gethostname() + "-cleanup.md")
                original_record = plan.Journal.record
                def record_with_concurrent_note(journal, event):
                    original_record(journal, event)
                    if event["event"] == "clean_intent":
                        note.write_text("concurrent evidence")
                with mock.patch.object(plan.Journal, "record", record_with_concurrent_note):
                    with self.assertRaisesRegex(RuntimeError, "changed or became active"):
                        plan.apply_plan(planfile, sha, home / "state")
                self.assertEqual(note.read_text(), "concurrent evidence")
                reports = sorted((home / "state").glob("cleanup-*/report.jsonl"),
                                 key=lambda p: p.stat().st_mtime_ns)
                partial = [json.loads(line) for line in reports[-1].read_text().splitlines()]
                saved = next(item for item in partial if item["event"] == "relocated")
                self.assertEqual((Path(saved["backup"]) / "data").read_text(), "different")
                shutil.copytree(saved["backup"], repo / "node_modules")
                note.unlink()
                sha = write_plan()
                result = plan.apply_plan(planfile, sha, home / "state")
                self.assertEqual(result[0]["result"], "cleaned")
                self.assertFalse(data.exists())
                events = [json.loads(line) for line in Path(result[0]["journal"]).read_text().splitlines()]
                saved = next(item for item in events if item["event"] == "relocated")
                self.assertEqual((Path(saved["backup"]) / "data").read_text(), "different")
                self.assertEqual((repo / "tracked").read_text(), "staged work")
                self.assertIn("M  tracked", git("status", "--porcelain"))
                self.assertIn("preserve-feature", git("branch", "--list"))
                self.assertIn(str(linked_worktree), git("worktree", "list"))
                self.assertTrue((linked_worktree / "tracked").is_file())
                original_note = note.read_text()
                self.assertIn("eligible for deletion after", original_note)
                self.assertIn("in an approved plan", original_note)
                self.assertIn(result[0]["journal"], original_note)

                (repo / "node_modules").mkdir()
                data.write_text("generated")
                (repo / ".env.local").write_text("unique")
                sha = write_plan()
                planned = json.loads(planfile.read_text())["repositories"][0]
                self.assertIn(note.name, planned["existing_notes"])
                self.assertIn("existing evidence note", planned["skip_reason"])
                note_candidate = next(c for c in planned["candidates"] if c["path"] == note.name)
                self.assertEqual(note_candidate["operation"], "block")
                blocked = plan.apply_plan(planfile, sha, home / "state")
                self.assertEqual(blocked[0]["result"], "skipped")
                self.assertEqual(note.read_text(), original_note)
                self.assertTrue(data.exists())
                note.unlink()
                sha = write_plan()
                original_relocate = plan.relocate_verified
                def relocate_then_change(*args):
                    original_relocate(*args)
                    (repo / "unexpected").write_text("new candidate")
                with mock.patch.object(plan, "relocate_verified", side_effect=relocate_then_change):
                    with self.assertRaisesRegex(RuntimeError, "changed or became active"):
                        plan.apply_plan(planfile, sha, home / "state")
                self.assertTrue(data.exists())
                reports = sorted((home / "state").glob("cleanup-*/report.jsonl"),
                                 key=lambda p: p.stat().st_mtime_ns)
                partial = [json.loads(line) for line in reports[-1].read_text().splitlines()]
                saved = next(item for item in partial if item["event"] == "relocated")
                self.assertEqual(Path(saved["backup"]).read_text(), "unique")
                self.assertFalse(any(item["event"] == "clean_intent" for item in partial))
                self.assertEqual(partial[-1]["event"], "failure")
                (repo / "unexpected").unlink()
                (repo / ".env.local").write_text(Path(saved["backup"]).read_text())
                sha = write_plan()
                result = plan.apply_plan(planfile, sha, home / "state")
                self.assertEqual(result[0]["result"], "cleaned")
                self.assertFalse(data.exists())
                self.assertFalse((repo / ".env.local").exists())
                journal = Path(result[0]["journal"])
                events = [json.loads(line) for line in journal.read_text().splitlines()]
                relocated = next(row for row in events if row["event"] == "relocated")
                self.assertEqual(Path(relocated["backup"]).read_text(), "unique")
                self.assertIn(".env.local", note.read_text())
                self.assertIn(str(journal), note.read_text())
                self.assertEqual(git("status", "--porcelain", "--untracked-files=no").strip(), "M  tracked")


if __name__ == "__main__":
    unittest.main()
