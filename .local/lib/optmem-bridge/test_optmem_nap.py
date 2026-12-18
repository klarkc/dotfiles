#!/usr/bin/env python3
"""Offline tests for the operator nap routine; no model, no live memory."""
import json
import os
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path
from unittest.mock import patch

import optmem_nap as nap

PROMPT = (
    "Compress memories #16-31 into one line of at most 280 bytes.\n"
    "Keep what has lasting effect, drop what does not. Invent nothing.\n\n"
    "  #16 2026-10-15 fact one\n  #17 2026-10-15 fact two\n\n"
    "6 compressions remain after this one.\n"
    "Run: ~/.local/state/optmem-prototype-2026-10-08/memo nap 16-31 \"<your line>\"\n"
)


class NapParsingTests(unittest.TestCase):
    def test_pending_block_and_remaining(self):
        self.assertEqual(nap.pending_block(PROMPT), (16, 31))
        self.assertEqual(nap.remaining(PROMPT), 7)
        self.assertIsNone(nap.pending_block("Nothing left to compress.\n"))
        self.assertEqual(nap.remaining("Nothing left to compress.\n"), 0)
        with self.assertRaises(RuntimeError):
            nap.pending_block("unexpected output")

    def test_answer_text_takes_last_text_part(self):
        events = "\n".join(json.dumps(e) for e in [
            {"type": "step_start", "part": {}},
            {"type": "text", "part": {"text": "draft"}},
            {"type": "text", "part": {"text": "  final line  "}},
            {"type": "step_finish", "part": {}},
        ])
        self.assertEqual(nap.answer_text(events), "final line")
        self.assertEqual(nap.answer_text("not json"), "")

    def test_clean_and_validate(self):
        self.assertEqual(nap.clean_line('"Prefere  commits\n menores."'), "Prefere commits menores.")
        self.assertEqual(nap.clean_line("diz “oi”"), "diz 'oi'")
        self.assertIsNone(nap.validate_line("Prefere commits menores."))
        self.assertIn("bytes", nap.validate_line("é" * 141))
        self.assertIsNotNone(nap.validate_line(""))
        self.assertIn("credential", nap.validate_line("usa token=abc"))

    def test_isolated_config_denies_everything(self):
        config = nap.isolated_config("claude-agent/opus")
        deny = {"action": "*", "resource": "*", "effect": "deny"}
        self.assertEqual(config["permissions"], [deny])
        self.assertEqual(config["agents"]["optmem_nap"]["permissions"], [deny])
        self.assertEqual(config["agents"]["optmem_nap"]["steps"], 1)
        self.assertEqual(config["policies"], [
            {"action": "plugin.use", "resource": "*", "effect": "deny"},
            {"action": "mcp.use", "resource": "*", "effect": "deny"},
        ])
        self.assertEqual(config["experimental"], {"subagent_depth": 0})

    def test_writer_sends_memory_only_on_stdin(self):
        instructions = "Synthetic memory prompt"
        events = json.dumps({"type": "text", "part": {"text": "Resumo sintético."}})
        writer = nap.OpenCodeWriter("claude-agent/opus")
        self.addCleanup(writer.tmp.cleanup)
        with patch.object(subprocess, "run", return_value=subprocess.CompletedProcess([], 0, events, "")) as run:
            self.assertEqual(writer(instructions), "Resumo sintético.")
        self.assertNotIn(instructions, run.call_args.args[0])
        self.assertEqual(run.call_args.kwargs["input"], instructions)


class CompressLoopTests(unittest.TestCase):
    """Drive compress_all against a disposable memo memory, with a scripted model."""

    def setUp(self):
        if not nap.MEMO.is_file():
            self.skipTest("pinned memo tool unavailable")
        self.temp = tempfile.TemporaryDirectory(prefix="optmem-nap-test-")
        self.addCleanup(self.temp.cleanup)
        memory = Path(self.temp.name) / "memory"
        env = {**os.environ, "MEMORY_DIR": str(memory), "PYTHONDONTWRITEBYTECODE": "1"}
        subprocess.run([sys.executable, "-B", str(nap.MEMO), "init"], env=env, check=True,
                       capture_output=True, timeout=30)
        for i in range(20):
            subprocess.run([sys.executable, "-B", str(nap.MEMO), "note", "Synthetic memory %d" % i],
                           env=env, check=True, capture_output=True, timeout=30)
        self.original_memory = nap.MEMORY
        nap.MEMORY = memory
        self.addCleanup(setattr, nap, "MEMORY", self.original_memory)

    def test_scripted_model_settles_every_block_and_retries_long_lines(self):
        answers = iter(["x" * 300, '"Resumo sintético do bloco."'] + ["Resumo sintético."] * 20)
        asked = []

        def write(instructions):
            asked.append(instructions)
            return next(answers)

        messages = []
        done = nap.compress_all(write, out=messages.append)
        self.assertGreaterEqual(done, 1)
        self.assertTrue(any("rejected: 300 bytes" in m for m in messages))
        self.assertIn("rejected", asked[1])
        self.assertIsNone(nap.pending_block(nap.memo("nap")))
        self.assertEqual(nap.compress_all(write, out=messages.append), 0)

    def test_gives_up_after_max_attempts(self):
        with self.assertRaises(RuntimeError):
            nap.compress_all(lambda _: "y" * 400, out=lambda _: None, max_attempts=2)


if __name__ == "__main__":
    unittest.main(verbosity=2)
