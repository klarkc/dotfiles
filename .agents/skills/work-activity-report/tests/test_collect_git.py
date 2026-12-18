"""Synthetic repository only; no network, no writes outside a temp dir."""
import json
import os
from pathlib import Path
import subprocess
import sys
import tempfile
import unittest

SCRIPT = Path(__file__).resolve().parents[1] / "scripts" / "collect_git.py"


def git(repo, *args, who="Alice Author", date="2026-12-10T12:00:00"):
    env = dict(
        os.environ,
        GIT_AUTHOR_NAME=who,
        GIT_AUTHOR_EMAIL="author@example.com",
        GIT_COMMITTER_NAME=who,
        GIT_COMMITTER_EMAIL="author@example.com",
        GIT_AUTHOR_DATE=date,
        GIT_COMMITTER_DATE=date,
        GIT_CONFIG_GLOBAL="/dev/null",
        GIT_CONFIG_SYSTEM="/dev/null",
    )
    return subprocess.run(
        ["git", "-C", repo, *args], check=True, capture_output=True, text=True, env=env
    ).stdout


def commit(repo, name, who):
    Path(repo, name).write_text(name)
    git(repo, "add", name, who=who)
    git(repo, "commit", "-q", "-m", f"add {name}", who=who)


class CollectGitTest(unittest.TestCase):
    def test_merge_attribution_and_counts(self):
        with tempfile.TemporaryDirectory() as tmp:
            git(tmp, "init", "-q", "-b", "main")
            commit(tmp, "base", "Alice Author")
            git(tmp, "checkout", "-q", "-b", "feature/own")
            commit(tmp, "own1", "Alice Author")
            commit(tmp, "own2", "Alice Author")
            git(tmp, "checkout", "-q", "main")
            git(tmp, "merge", "-q", "--no-ff", "feature/own", "-m",
                "Merged in feature/own (pull request #10)")
            git(tmp, "checkout", "-q", "-b", "feature/colleague")
            commit(tmp, "c1", "Bob Builder")
            commit(tmp, "c2", "Bob Builder")
            commit(tmp, "c3", "Alice Author")
            git(tmp, "checkout", "-q", "main")
            git(tmp, "merge", "-q", "--no-ff", "feature/colleague", "-m",
                "Mesclado em feature/colleague (pull request #11)", who="Bob Builder")
            # a cherry-pick of own1 onto a deployment branch must not count twice
            git(tmp, "checkout", "-q", "-b", "deployment/town", "main~2")
            own1 = git(tmp, "rev-parse", "main^1^2~1").strip()
            git(tmp, "cherry-pick", own1, date="2026-12-11T12:00:00")
            git(tmp, "checkout", "-q", "main")

            out = subprocess.run(
                [sys.executable, "-I", str(SCRIPT), "--repo", tmp, "--author", "Alice Author",
                 "--main-ref", "main", "--scope", "all", "--end", "2026-12-18", "--days", "30"],
                check=True, capture_output=True, text=True,
            ).stdout
            data = json.loads(out)

        self.assertEqual(data["window"], {"start": "2026-11-18", "end": "2026-12-18", "days": 30})
        by_pr = {m["pr"]: m for m in data["merges"]}
        self.assertEqual(set(by_pr), {10, 11})
        self.assertEqual(by_pr[10]["role"], "autoria")
        self.assertEqual(by_pr[10]["branch"], "feature/own")
        self.assertEqual(by_pr[11]["role"], "colega")
        self.assertEqual(by_pr[11]["author_commits"], 1)
        self.assertEqual(by_pr[11]["merged_by"], "Bob Builder")
        self.assertEqual(data["merge_summary"], {"total": 2, "autoria": 1, "colega": 1})
        # base + own1 + own2 + merge #10 + c3 + cherry-pick = 6 raw commits by Alice,
        # one merge, and 4 distinct patches (the cherry-pick repeats own1)
        commits = data["author_commits"]
        self.assertEqual(commits["total"], 6)
        self.assertEqual(commits["merge_commits"], 1)
        self.assertEqual(commits["unique_patches"], 4)
        self.assertEqual(commits["on_main_ref"], 5)
        self.assertEqual(commits["days_active"], 2)
        self.assertEqual(commits["by_day"], {"2026-12-10": 5, "2026-12-11": 1})
        self.assertEqual(commits["by_week"], {"2026-W50": 6})

    def test_requires_repo(self):
        proc = subprocess.run(
            [sys.executable, "-I", str(SCRIPT), "--repo", "/nonexistent/path"],
            capture_output=True, text=True, env={**os.environ, "WORK_REPORT_REPO_DIR": ""},
        )
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn("not a git checkout", proc.stderr)


if __name__ == "__main__":
    unittest.main()
