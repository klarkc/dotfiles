#!/usr/bin/env python3
"""Offline tests for the operator nap diagnostic; no model, no live memory."""
import os
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

import optmem_nap as nap

PROMPT = (
    "Compress memories #16-31 into one line of at most 280 bytes.\n"
    "Keep what has lasting effect, drop what does not. Invent nothing.\n\n"
    "  #16 2026-10-15 fact one\n  #17 2026-10-15 fact two\n\n"
    "6 compressions remain after this one.\n"
    "Run: ~/.local/state/optmem-prototype-2026-10-08/memo nap 16-31 \"<your line>\"\n"
)


class RemainingTests(unittest.TestCase):
    def test_remaining(self):
        self.assertEqual(nap.remaining(PROMPT), 7)
        self.assertEqual(nap.remaining(PROMPT.replace("6 compressions remain", "1 compression remains")), 2)
        self.assertEqual(nap.remaining(PROMPT.replace("6 compressions remain after this one.\n", "")), 1)
        self.assertEqual(nap.remaining("Nothing left to compress.\n"), 0)


class CheckTests(unittest.TestCase):
    """Run the diagnostic against a disposable memo memory; it must never write."""

    def setUp(self):
        if not nap.MEMO.is_file():
            self.skipTest("pinned memo tool unavailable")
        self.temp = tempfile.TemporaryDirectory(prefix="optmem-nap-test-")
        self.addCleanup(self.temp.cleanup)
        self.memory = Path(self.temp.name) / "memory"
        self.env = {**os.environ, "MEMORY_DIR": str(self.memory), "PYTHONDONTWRITEBYTECODE": "1"}
        self.memo("init")
        self.addCleanup(setattr, nap, "MEMORY", nap.MEMORY)
        nap.MEMORY = self.memory

    def memo(self, *args):
        return subprocess.run([sys.executable, "-B", str(nap.MEMO), *args], env=self.env, check=True,
                              capture_output=True, text=True, timeout=30).stdout

    def snapshot(self):
        return {p.relative_to(self.memory): p.read_bytes() for p in self.memory.rglob("*") if p.is_file()}

    def test_reports_pending_without_writing(self):
        for i in range(4):
            self.memo("note", "Synthetic memory %d" % i)
        before = self.snapshot()
        lines = []
        self.assertEqual(nap.check(out=lines.append, gate=lambda: "SYNTHETIC"), 2)
        self.assertRegex(lines[0], r"^gate=SYNTHETIC wake_bytes=\d+ wake_lines=\d+ pending_compressions=3$")
        self.assertEqual(self.snapshot(), before)

    def test_reports_zero_when_settled(self):
        self.memo("note", "Synthetic memory a")
        self.memo("note", "Synthetic memory b")
        self.memo("nap", "0-1", "Synthetic pair")
        lines = []
        self.assertEqual(nap.check(out=lines.append, gate=lambda: "SYNTHETIC"), 0)
        self.assertTrue(lines[0].endswith("pending_compressions=0"))


if __name__ == "__main__":
    unittest.main(verbosity=2)
