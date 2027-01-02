"""Acceptance tests for the explicitly approved cleanup policy."""
import importlib.util
import json
import os
import stat
from pathlib import Path
import subprocess
import sys
import tempfile
import time
import unittest
from unittest import mock
from types import SimpleNamespace

SCRIPTS = Path(__file__).resolve().parents[1] / "scripts"
sys.path.insert(0, str(SCRIPTS))
spec = importlib.util.spec_from_file_location("accepted_cleanup", SCRIPTS / "accepted_cleanup.py")
policy = importlib.util.module_from_spec(spec)
spec.loader.exec_module(policy)


def fixture_plan(repositories=(), recovery=(), collectors=None):
    return {"version": 4, "repositories": list(repositories), "skipped_repositories": [],
            "activity": {"window_hours": 24, "include_active": True},
            "recovery": list(recovery), "collectors": collectors or {"projects": [], "nix_gc": False}}


class AcceptedCleanupTest(unittest.TestCase):
    def test_inode_256_requires_btrfs_before_blocking_subvolume(self):
        entry = SimpleNamespace(st_mode=stat.S_IFDIR | 0o700, st_ino=256)
        with mock.patch.object(policy.subprocess, "run") as run:
            run.return_value = subprocess.CompletedProcess([], 0, "tmpfs\n", "")
            self.assertFalse(policy.is_btrfs_subvolume(Path("/fixture"), entry))
            run.return_value = subprocess.CompletedProcess([], 0, "btrfs\n", "")
            self.assertTrue(policy.is_btrfs_subvolume(Path("/fixture"), entry))
            run.side_effect = subprocess.CalledProcessError(1, "stat")
            with self.assertRaises(ValueError):
                policy.is_btrfs_subvolume(Path("/fixture"), entry)

    def test_recent_ignored_file_marks_repository_active(self):
        with tempfile.TemporaryDirectory() as tmp:
            repo = Path(tmp)
            (repo / ".git").mkdir()
            (repo / ".cache").mkdir()
            generated = repo / ".cache" / "generated"
            generated.write_text("fixture")
            future = time.time_ns() + 3 * 24 * 3600 * 1_000_000_000
            os.utime(generated, ns=(future, future))
            with mock.patch.object(policy.clean, "process_activity", return_value=None), \
                 mock.patch.object(policy.clean, "devenv_services", return_value=None), \
                 mock.patch.object(policy.clean, "gitdir", return_value=repo / ".git"), \
                 mock.patch.object(policy.time, "time_ns", return_value=future):
                self.assertEqual(policy.activity_reason(repo, 24), "recent worktree activity")

    def test_plan_reports_active_repositories_and_excludes_them_from_gc(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            active = root / "active"
            idle = root / "idle"
            for repo in (active, idle):
                repo.mkdir()
                (repo / "devenv.nix").write_text("{}")
            with mock.patch.object(policy.inventory, "discover", return_value=([active, idle], [], [], [])), \
                 mock.patch.object(policy, "activity_reason",
                                   side_effect=lambda p, _: "recent" if p == active else None):
                result = policy.make_plan([root], [], None)
            self.assertEqual(result["repositories"], [str(idle)])
            self.assertEqual(result["skipped_repositories"], [{"repo": str(active), "reason": "recent"}])
            self.assertEqual(result["collectors"]["projects"], [str(idle)])

    def test_apply_reports_newly_active_repository_without_running_git(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            repo = str(root / "repo")
            plan = {"version": 4, "repositories": [repo], "skipped_repositories": [],
                    "activity": {"window_hours": 24, "include_active": False},
                    "recovery": [], "collectors": {"projects": [], "nix_gc": False}}
            with mock.patch.object(policy, "activity_reason", return_value="recent activity"), \
                 mock.patch.object(policy.subprocess, "run") as run:
                result = policy.apply(plan, root / "state")
            self.assertEqual(result[0]["result"], "skipped")
            self.assertEqual(result[0]["repo"], repo)
            run.assert_not_called()

    def test_previously_skipped_repository_is_reported_in_apply(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            plan = fixture_plan()
            plan["skipped_repositories"] = [{"repo": str(root / "active"), "reason": "recent"}]
            result = policy.apply(plan, root / "state")
            self.assertEqual(result[0], {"repo": str(root / "active"), "result": "skipped",
                                         "reason": "recent"})
            self.assertIn('"event": "clean_skipped"', Path(result[-1]["path"]).read_text())

    def test_activity_window_is_configurable_and_override_is_explicit(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            repo = root / "repo"
            repo.mkdir()
            with mock.patch.object(policy.inventory, "discover", return_value=([repo], [], [], [])), \
                 mock.patch.object(policy, "activity_reason", return_value="recent") as activity:
                plan = policy.make_plan([root], [], window_hours=3)
                activity.assert_called_once_with(repo, 3)
                self.assertEqual(plan["activity"]["window_hours"], 3)
                activity.reset_mock()
                override = policy.make_plan([root], [], include_active=True)
                activity.assert_not_called()
            self.assertEqual(override["repositories"], [str(repo)])
            self.assertTrue(override["activity"]["include_active"])

    def test_zero_window_still_skips_running_process(self):
        with tempfile.TemporaryDirectory() as tmp:
            with mock.patch.object(policy.clean, "process_activity", return_value="running"):
                self.assertEqual(policy.activity_reason(Path(tmp), 0), "running")

    def test_collectors_default_to_all_projects_and_one_global_gc(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            repos = [root / "one", root / "two", root / "plain"]
            for repo in repos:
                repo.mkdir()
            for repo in repos[:2]:
                (repo / "devenv.nix").write_text("{}")
            with mock.patch.object(policy.inventory, "discover", return_value=(repos, [], [], [])):
                result = policy.make_plan([root], [], None, include_active=True)
            self.assertEqual(result["collectors"], {
                "projects": [str(p) for p in repos[:2]], "nix_gc": True})

    def test_no_gc_project_disables_both_collectors(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            repo = root / "one"
            repo.mkdir()
            (repo / "devenv.nix").write_text("{}")
            with mock.patch.object(policy.inventory, "discover", return_value=([repo], [], [], [])):
                result = policy.make_plan([root], [], None, no_gc_project=True, include_active=True)
            self.assertEqual(result["collectors"], {"projects": [], "nix_gc": False})

    def test_gc_runs_per_project_and_global_once_after_cleanup(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            repos = [str(root / "one"), str(root / "two")]
            plan = fixture_plan(repos, collectors={"projects": repos, "nix_gc": True})
            done = subprocess.CompletedProcess([], 0, "", "")
            with mock.patch.object(policy.subprocess, "run", return_value=done) as run, \
                 mock.patch.object(policy.clean, "active_builds", return_value=[]), \
                 mock.patch.object(policy.clean, "process_activity", return_value=None):
                policy.apply(plan, root / "state")
            commands = [call.args[0] for call in run.call_args_list]
            self.assertEqual(commands, [["git", "clean", "-fdx", "-e", ".env.local"]] * 2
                             + [["devenv", "gc"]] * 2 + [["nix-collect-garbage", "-d"]])

    def test_cli_no_gc_project_omits_collectors(self):
        with tempfile.TemporaryDirectory() as tmp:
            home = Path(tmp) / "home"
            repo = home / "Sources" / "repo"
            repo.mkdir(parents=True)
            subprocess.run(["git", "init", "-q", str(repo)], check=True)
            (repo / "devenv.nix").write_text("{}")
            env = dict(os.environ, HOME=str(home), GIT_CONFIG_NOSYSTEM="1",
                       GIT_CONFIG_GLOBAL=os.devnull)
            result = subprocess.run(
                [sys.executable, "-I", str(SCRIPTS / "disk-cleanup.py"), "--dry-run",
                 "--root", str(home / "Sources"), "--no-gc-project"],
                env=env, capture_output=True, text=True, check=True)
            payload = json.loads(result.stdout)
            self.assertEqual(payload["collectors"], {"projects": [], "nix_gc": False})
            self.assertEqual(payload["skipped_repositories"][0]["repo"], str(repo))
            override = subprocess.run(
                [sys.executable, "-I", str(SCRIPTS / "disk-cleanup.py"), "--dry-run",
                 "--root", str(home / "Sources"), "--no-gc-project", "--active-window-hours", "3",
                 "--include-active"], env=env, capture_output=True, text=True, check=True)
            payload = json.loads(override.stdout)
            self.assertEqual(payload["repositories"], [str(repo)])
            self.assertEqual(payload["activity"], {"window_hours": 3.0, "include_active": True})

    def test_blocked_recovery_does_not_disable_approved_collectors(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            repo = str(root / "repo")
            plan = fixture_plan([repo], [{"path": str(root / "recovery"), "blocked": "unverified"}],
                                {"projects": [repo], "nix_gc": True})
            done = subprocess.CompletedProcess([], 0, "", "")
            with mock.patch.object(policy.subprocess, "run", return_value=done) as run, \
                 mock.patch.object(policy.clean, "active_builds", return_value=[]), \
                 mock.patch.object(policy.clean, "process_activity", return_value=None):
                result = policy.apply(plan, root / "state")
            self.assertTrue(any(row.get("tree") and row["result"] == "skipped" for row in result))
            self.assertEqual(run.call_args_list[-1].args[0], ["nix-collect-garbage", "-d"])

    def test_invalid_collectors_are_rejected_before_cleanup(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            plan = fixture_plan([str(root / "repo")], collectors={
                "projects": [str(root / "other")], "nix_gc": True})
            with mock.patch.object(policy.subprocess, "run") as run:
                with self.assertRaisesRegex(ValueError, "collector"):
                    policy.apply(plan, root / "state")
            run.assert_not_called()

    def test_preview_only_discovers_repositories(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp) / "root"
            root.mkdir()
            repo = root / "repo"
            with mock.patch.object(policy.inventory, "discover", return_value=([repo], [], [], [])), \
                 mock.patch.object(policy.subprocess, "run") as run:
                result = policy.make_plan([root], [], None, include_active=True)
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
            plan = fixture_plan([str(repo)])
            results = policy.apply(plan, root / "state")
            self.assertEqual(results[0]["result"], "cleaned")
            self.assertTrue((nested / ".env.local").exists())
            self.assertFalse((nested / "other").exists())

    def test_failed_repo_is_not_redirected_to_another_directory(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            plan = fixture_plan([str(root / "missing")])
            result = policy.apply(plan, root / "state")
            self.assertEqual(result[0]["result"], "failed")

    def test_apply_runs_one_exact_git_command_per_approved_repo(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            repos = [str(root / "one"), str(root / "two")]
            plan = fixture_plan(repos)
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
            with self.assertRaisesRegex(ValueError, "version"):
                policy.apply({"version": 2}, Path(tmp) / "state")
            with self.assertRaisesRegex(ValueError, "version"):
                policy.apply({"version": 3}, Path(tmp) / "state")

    def test_recovery_changed_after_plan_is_kept(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            tree = root / "recovery-20200101T000000"
            (tree / "repos").mkdir(parents=True)
            (tree / "repos" / "data").write_text("first")
            row = {**policy.recovery_row(tree, 0), "root": str(root)}
            (tree / "repos" / "data").write_text("changed")
            plan = fixture_plan(recovery=[row])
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
            result = policy.apply(fixture_plan(recovery=[row]), root / "state")
            self.assertEqual(result[0]["result"], "purged")
            self.assertEqual((Path(result[0]["evidence"]) / "repos" / evidence.name).read_text(), "evidence")
            self.assertFalse(tree.exists())

    def test_recovery_not_in_plan_is_untouched(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            tree = root / "recovery-20200101T000000"
            (tree / "repos").mkdir(parents=True)
            (tree / "repos" / "data").write_text("preserve")
            policy.apply(fixture_plan(), root / "state")
            self.assertEqual((tree / "repos" / "data").read_text(), "preserve")

    def test_approved_legacy_recovery_includes_env_local(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            tree = root / "recovery-20200101T000000"
            (tree / "repos").mkdir(parents=True)
            (tree / "repos" / ".env.local").write_text("synthetic")
            row = {**policy.recovery_row(tree, 0), "root": str(root)}
            result = policy.apply(fixture_plan(recovery=[row]), root / "state")
            self.assertEqual(result[0]["result"], "purged")
            self.assertFalse(tree.exists())
