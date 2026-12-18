"""check_report.py behaviour on small synthetic reports."""
from pathlib import Path
import subprocess
import sys
import tempfile
import unittest

SCRIPT = Path(__file__).resolve().parents[1] / "scripts" / "check_report.py"

GOOD = """# Relatório

Entrega da proteção de memória ([#172], [PROJ-690]) e revisão de [#138].

| Data | PR |
|---|---|
| 18/12 | [#172] |

[#172]: https://bitbucket.org/example-workspace/example-repo/pull-requests/172
[#138]: https://bitbucket.org/example-workspace/example-repo/pull-requests/138
[PROJ-690]: https://example.atlassian.net/browse/PROJ-690
"""


def run(text, *args):
    with tempfile.TemporaryDirectory() as tmp:
        path = Path(tmp, "report.md")
        path.write_text(text, encoding="utf-8")
        return subprocess.run(
            [sys.executable, "-I", str(SCRIPT), str(path), *args],
            capture_output=True, text=True,
        )


class CheckReportTest(unittest.TestCase):
    def test_good_report_passes_strict(self):
        proc = run(GOOD, "--strict", "--issue-prefix", "PROJ", "--pages", "4")
        self.assertEqual(proc.returncode, 0, proc.stderr)

    def test_first_person_fails(self):
        proc = run(GOOD + "\nEu fiz isso para mim neste computador.\n", "--strict", "--issue-prefix", "PROJ")
        self.assertEqual(proc.returncode, 1)
        self.assertIn("first-person", proc.stderr)

    def test_unlinked_reference_fails_only_in_strict(self):
        text = GOOD + "\nTambém a PR #999 e a tarefa PROJ-1.\n"
        self.assertEqual(run(text, "--issue-prefix", "PROJ").returncode, 0)
        proc = run(text, "--strict", "--issue-prefix", "PROJ")
        self.assertEqual(proc.returncode, 1)
        self.assertIn("#999", proc.stderr)
        self.assertIn("PROJ-1", proc.stderr)

    def test_secret_and_marker_and_pages(self):
        proc = run(GOOD + "\nPRÉ-VISUALIZAÇÃO\npassword: hunter2hunter2\n", "--pages", "5")
        self.assertEqual(proc.returncode, 1)
        self.assertIn("draft marker", proc.stderr)
        self.assertIn("secret-looking", proc.stderr)
        self.assertIn("5 pages", proc.stderr)
        self.assertNotIn("hunter2", proc.stderr)


if __name__ == "__main__":
    unittest.main()
