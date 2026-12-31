"""Acceptance tests for the explicitly approved cleanup policy."""
import importlib.util
from pathlib import Path
import subprocess
import sys
import tempfile
import unittest
from unittest import mock

SCRIPTS = Path(__file__).resolve().parents[1] / "scripts"
sys.path.insert(0, str(SCRIPTS))
spec = importlib.util.spec_from_file_location("accepted_cleanup", SCRIPTS / "accepted_cleanup.py")
policy = importlib.util.module_from_spec(spec)
spec.loader.exec_module(policy)


class AcceptedCleanupTest(unittest.TestCase):
    def test_preview_only_discovers_repositories(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp) / "root"
            root.mkdir()
            repo = root / "repo"
            with mock.patch.object(policy.inventory, "discover", return_value=([repo], [], [], [])), \
                 mock.patch.object(policy.subprocess, "run") as run:
                result = policy.make_plan([root], [], None)
            self.assertEqual(result["repositories"], [str(repo)])
            run.assert_not_called()

    def test_apply_preserves_nested_env_and_removes_other_files(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            repo = root / "repo"
            repo.mkdir()
            subprocess.run(["git", "init", "-q", str(repo)], check=True)
            nested = repo / "generated"
            nested.mkdir()
            (nested / ".env.local").write_text("fixture")
            (nested / "other").write_text("fixture")
            plan = {"version": 2, "repositories": [str(repo)], "recovery": [], "collectors": []}
            results = policy.apply(plan, root / "state")
            self.assertEqual(results[0]["result"], "cleaned")
            self.assertTrue((nested / ".env.local").exists())
            self.assertFalse((nested / "other").exists())

    def test_failed_repo_is_not_redirected_to_another_directory(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            plan = {"version": 2, "repositories": [str(root / "missing")], "recovery": [], "collectors": []}
            result = policy.apply(plan, root / "state")
            self.assertEqual(result[0]["result"], "failed")

    def test_apply_runs_one_exact_git_command_per_approved_repo(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            repos = [str(root / "one"), str(root / "two")]
            plan = {"version": 2, "repositories": repos, "recovery": [], "collectors": []}
            done = subprocess.CompletedProcess([], 0, "", "")
            with mock.patch.object(policy.subprocess, "run", return_value=done) as run:
                policy.apply(plan, root / "state")
            self.assertEqual(run.call_count, 2)
            for call, repo in zip(run.call_args_list, repos):
                self.assertEqual(call.args[0], ["git", "clean", "-fdx", "-e", ".env.local"])
                self.assertEqual(call.kwargs["cwd"], repo)

    def test_old_plan_does_not_authorize_new_operations(self):
        with tempfile.TemporaryDirectory() as tmp:
            with self.assertRaisesRegex(ValueError, "version"):
                policy.apply({"version": 1}, Path(tmp) / "state")

    def test_recovery_changed_after_plan_is_kept(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            tree = root / "recovery-20200101T000000"
            (tree / "repos").mkdir(parents=True)
            (tree / "repos" / "data").write_text("first")
            row = {**policy.recovery_row(tree, 0), "root": str(root)}
            (tree / "repos" / "data").write_text("changed")
            plan = {"version": 2, "repositories": [], "recovery": [row], "collectors": []}
            result = policy.apply(plan, root / "state")
            self.assertEqual(result[0]["result"], "skipped")
            self.assertTrue(tree.exists())

    def test_recovery_evidence_is_preserved(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            tree = root / "recovery-20200101T000000"
            (tree / "repos").mkdir(parents=True)
            evidence = tree / "repos" / ".fixture-cleanup-20200101.md"
            evidence.write_text("evidence")
            row = {**policy.recovery_row(tree, 0), "root": str(root)}
            result = policy.apply({"version": 2, "repositories": [], "recovery": [row], "collectors": []},
                                  root / "state")
            self.assertEqual(result[0]["result"], "purged")
            self.assertEqual((Path(result[0]["evidence"]) / "repos" / evidence.name).read_text(), "evidence")
            self.assertFalse(tree.exists())

    def test_recovery_not_in_plan_is_untouched(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            tree = root / "recovery-20200101T000000"
            (tree / "repos").mkdir(parents=True)
            (tree / "repos" / "data").write_text("preserve")
            policy.apply({"version": 2, "repositories": [], "recovery": [], "collectors": []}, root / "state")
            self.assertEqual((tree / "repos" / "data").read_text(), "preserve")

    def test_approved_legacy_recovery_includes_env_local(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            tree = root / "recovery-20200101T000000"
            (tree / "repos").mkdir(parents=True)
            (tree / "repos" / ".env.local").write_text("synthetic")
            row = {**policy.recovery_row(tree, 0), "root": str(root)}
            result = policy.apply({"version": 2, "repositories": [], "recovery": [row], "collectors": []},
                                  root / "state")
            self.assertEqual(result[0]["result"], "purged")
            self.assertFalse(tree.exists())
