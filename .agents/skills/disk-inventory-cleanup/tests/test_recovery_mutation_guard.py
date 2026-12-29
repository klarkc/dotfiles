"""Recovery mutations remain blocked even if a caller bypasses purge()."""
import importlib.util
import os
from pathlib import Path
import tempfile
from types import SimpleNamespace
import unittest
from unittest import mock


SCRIPT = Path(__file__).resolve().parents[1] / "scripts" / "clean.py"
spec = importlib.util.spec_from_file_location("recovery_guard_clean", SCRIPT)
clean = importlib.util.module_from_spec(spec)
spec.loader.exec_module(clean)


class RecoveryMutationGuardTest(unittest.TestCase):
    def test_snapshot_rejects_note_replaced_during_read(self):
        with tempfile.TemporaryDirectory() as directory:
            note = Path(directory) / "note"
            note.write_text("original")
            replacement = Path(directory) / "replacement"
            replacement.write_text("different evidence")
            original_read = os.read

            def replace_during_read(fd, size):
                data = original_read(fd, size)
                if data and replacement.exists():
                    os.replace(replacement, note)
                return data

            with mock.patch.object(clean.os, "read", side_effect=replace_during_read):
                with self.assertRaises(ValueError):
                    clean.stable_note_snapshot(note)

    def test_renaming_does_not_stop_existing_writer(self):
        with tempfile.TemporaryDirectory() as directory:
            original = Path(directory) / "note"
            claimed = Path(directory) / "claimed"
            original.write_text("original")
            with original.open("a") as writer:
                original.rename(claimed)
                self.assertEqual(clean.stable_note_snapshot(claimed), "original")
                writer.write(" concurrent evidence")
                writer.flush()
            self.assertEqual(claimed.read_text(), "original concurrent evidence")

    def test_stable_note_snapshot_rejects_concurrent_write(self):
        with tempfile.TemporaryDirectory() as directory:
            note = Path(directory) / "note"
            note.write_text("original evidence")
            original_read = os.read

            def modify_during_read(fd, size):
                data = original_read(fd, size)
                if data:
                    note.write_text("concurrently replaced evidence")
                return data

            with mock.patch.object(clean.os, "read", side_effect=modify_during_read):
                with self.assertRaises(ValueError):
                    clean.stable_note_snapshot(note)

    def test_stable_note_snapshot_rejects_link_and_accepts_file(self):
        with tempfile.TemporaryDirectory() as directory:
            note = Path(directory) / "note"
            note.write_text("evidence")
            link = Path(directory) / "link"
            link.symlink_to(note)
            self.assertEqual(clean.stable_note_snapshot(note), "evidence")
            with self.assertRaises((OSError, ValueError)):
                clean.stable_note_snapshot(link)

    def test_direct_purge_entry_cannot_remove_file(self):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            candidate = root / "candidate"
            candidate.write_text("preserve")
            rows = []
            ctx = SimpleNamespace(a=SimpleNamespace(simulate_recovery=False), emit=rows.append)
            clean.purge_entry(ctx, root, candidate, "reproducible")
            self.assertEqual(candidate.read_text(), "preserve")
            self.assertEqual(rows[0]["event"], "purge_disabled")

    def test_direct_note_migration_cannot_modify_destination(self):
        with tempfile.TemporaryDirectory() as directory:
            repo = Path(directory) / "repo"
            (repo / ".git").mkdir(parents=True)
            legacy = Path(directory) / "legacy"
            legacy.write_text("old evidence")
            note = repo / ".host-cleanup.md"
            note.write_text("current evidence")
            ctx = SimpleNamespace(note_name=note.name, host="host")
            self.assertFalse(clean.merge_legacy_note(ctx, repo, legacy))
            self.assertEqual(note.read_text(), "current evidence")
            self.assertEqual(legacy.read_text(), "old evidence")


if __name__ == "__main__":
    unittest.main()
