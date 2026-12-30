#!/usr/bin/env python3
import json
import os
from pathlib import Path
import subprocess
import sys
import tempfile
import unittest

SCRIPT = Path(__file__).resolve().parents[1] / "scripts" / "ledger.py"


class LedgerTest(unittest.TestCase):
    def setUp(self):
        self.temp = tempfile.TemporaryDirectory()
        self.root = Path(self.temp.name)
        self.env = {**os.environ, "XDG_STATE_HOME": str(self.root / "state")}

    def tearDown(self):
        self.temp.cleanup()

    def file(self, name, value):
        path = self.root / name
        path.write_text(json.dumps(value), encoding="utf-8")
        return str(path)

    def run_ledger(self, *args, ok=True):
        result = subprocess.run(
            [sys.executable, "-B", str(SCRIPT), *args],
            env=self.env, capture_output=True, text=True, check=False,
        )
        self.assertEqual(result.returncode == 0, ok, result.stderr)
        return result.stdout

    def pending(self, items):
        path = self.file("inventory.json", items)
        return json.loads(self.run_ledger("pending", "--inventory", path))

    def record(self, item, coverage="complete", ok=True):
        result = {**item, "coverage": coverage, "reviewed_at": "2026-01-01",
                  "findings": []}
        self.run_ledger("record", "--result", self.file("result.json", result), ok=ok)

    def test_incremental_late_and_interrupted(self):
        old = {"source": "opencode", "item": "conversation-1", "revision": "v1"}
        other = {"source": "zeroclaw", "item": "conversation-2", "revision": "v1"}
        self.assertEqual(self.pending([old, other]), [old, other])
        self.record(old)
        self.record(other, "partial", ok=False)
        self.assertEqual(self.pending([old, other]), [other])
        self.record(other)
        self.assertEqual(self.pending([old, other]), [])
        changed = {**old, "revision": "v2"}
        late = {"source": "chatgpt", "item": "old-conversation", "revision": "v1"}
        self.assertEqual(self.pending([old, other, changed, late, late]), [changed, late])
        self.assertEqual(len(json.loads(self.run_ledger("results"))), 2)
        state = self.root / "state" / "optmem-review"
        self.assertEqual(state.stat().st_mode & 0o777, 0o700)
        self.assertEqual((state / "ledger.json").stat().st_mode & 0o777, 0o600)

    def test_conflicting_results_do_not_overwrite(self):
        item = {"source": "opencode", "item": "a", "revision": "1"}
        self.record(item)
        result = {**item, "coverage": "complete", "reviewed_at": "2026-01-02",
                  "findings": [{"reference": "different"}]}
        self.run_ledger("record", "--result", self.file("conflict.json", result), ok=False)
        saved = json.loads(self.run_ledger("results"))
        self.assertEqual(saved[0]["findings"], [])


if __name__ == "__main__":
    unittest.main()
