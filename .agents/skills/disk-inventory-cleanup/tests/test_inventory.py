"""Synthetic repositories only; no destructive commands or real HOME changes."""
import json
import os
from pathlib import Path
import subprocess
import sys
import tempfile
import unittest

SCRIPT = Path(__file__).resolve().parents[1] / "scripts" / "inventory.py"


class InventoryTest(unittest.TestCase):
    def test_read_only_discovery_and_home_exclusion(self):
        with tempfile.TemporaryDirectory() as tmp:
            home = Path(tmp) / "home"
            home.mkdir()
            env = dict(os.environ, HOME=str(home), GIT_CONFIG_NOSYSTEM="1")
            env.update(GIT_CONFIG_GLOBAL=os.devnull, GIT_AUTHOR_NAME="Test",
                       GIT_AUTHOR_EMAIL="test@example.invalid",
                       GIT_COMMITTER_NAME="Test", GIT_COMMITTER_EMAIL="test@example.invalid")

            def git(path, *args):
                subprocess.run(["git", "-C", str(path), *args], env=env,
                               check=True, stdout=subprocess.DEVNULL,
                               stderr=subprocess.DEVNULL)

            git(home, "init")
            source = home / "Sources"
            source.mkdir()
            repo = source / "project"
            repo.mkdir()
            git(repo, "init")
            (repo / ".gitignore").write_text(".android-home/\n")
            git(repo, "add", ".gitignore")
            git(repo, "commit", "-m", "fixture")
            sdk = repo / ".android-home"
            sdk.mkdir()
            (sdk / "generated").write_text("sdk")
            nested = repo / "nested"
            nested.mkdir()
            git(nested, "init")
            worktree = source / "linked"
            git(repo, "worktree", "add", "--detach", str(worktree))
            outside = home / "outside"
            git(repo, "worktree", "add", "--detach", str(outside))
            (source / "escape").symlink_to(outside, target_is_directory=True)
            (home / "keep").write_text("home")
            result = subprocess.run(
                [sys.executable, str(SCRIPT), "--root", str(source)], env=env,
                check=True, capture_output=True, text=True,
            )
            data = json.loads(result.stdout)
            found = {row["repo"]: row for row in data["repositories"]}
            self.assertEqual(set(found), {str(repo), str(nested), str(worktree)})
            self.assertTrue(data["home_excluded"])
            self.assertIn(str(outside), data["worktrees_outside_scope"])
            self.assertIn(str(sdk), data["pruned_directories"])
            self.assertIn(".android-home", found[str(repo)]["dry_run"]["stdout"])
            self.assertTrue((sdk / "generated").exists())
            self.assertTrue((home / "keep").exists())
            refused = subprocess.run(
                [sys.executable, str(SCRIPT), "--root", str(home)], env=env,
                capture_output=True, text=True,
            )
            self.assertNotEqual(refused.returncode, 0)


if __name__ == "__main__":
    unittest.main()
