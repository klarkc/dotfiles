"""The historical recovery inventory must not follow links or modify data."""

import json
import hashlib
import pathlib
import subprocess
import sys
import tempfile
import unittest

SCRIPT = pathlib.Path(__file__).resolve().parents[1] / "scripts/recovery_inventory.py"


class RecoveryInventoryTest(unittest.TestCase):
    def test_classifies_links_and_refuses_escape(self):
        with tempfile.TemporaryDirectory() as tmp:
            base = pathlib.Path(tmp)
            root = base / "recovery"
            root.mkdir()
            (root / "note").write_text("evidence")
            (root / "link").symlink_to(base / "missing")
            journal = base / "report.jsonl"
            rows = [{"event": "relocated", "repo": "/repo", "backup": str(root / name)}
                    for name in ("note", "link")]
            journal.write_text("".join(json.dumps(row) + "\n" for row in rows))
            args = [sys.executable, "-I", str(SCRIPT), "--recovery-root", str(root),
                    "--journal", str(journal)]
            result = subprocess.run(args, capture_output=True, text=True, check=True)
            entries = json.loads(result.stdout)["entries"]
            self.assertEqual([entry["kind"] for entry in entries], ["file", "symlink"])
            self.assertTrue(all(entry["decision"] == "preserve_pending_verification" for entry in entries))
            self.assertEqual((root / "note").read_text(), "evidence")
            self.assertTrue((root / "link").is_symlink())
            rows.append({"event": "relocated", "backup": str(base / "outside")})
            journal.write_text("".join(json.dumps(row) + "\n" for row in rows))
            self.assertNotEqual(subprocess.run(args, capture_output=True).returncode, 0)

    def test_rejects_symlink_root(self):
        with tempfile.TemporaryDirectory() as tmp:
            base = pathlib.Path(tmp)
            root = base / "root"
            root.mkdir()
            link = base / "alias"
            link.symlink_to(root)
            journal = base / "report.jsonl"
            journal.write_text("")
            result = subprocess.run([sys.executable, "-I", str(SCRIPT), "--recovery-root",
                                     str(link), "--journal", str(journal)], capture_output=True)
            self.assertNotEqual(result.returncode, 0)

    def test_manifest_simulation_is_read_only_and_fails_closed(self):
        with tempfile.TemporaryDirectory() as tmp:
            base = pathlib.Path(tmp)
            root = base / "recovery"
            root.mkdir()
            item = root / "note"
            item.write_text("evidence")
            journal = base / "report.jsonl"
            journal.write_text(json.dumps({"event": "relocated", "repo": "/unknown",
                                           "backup": str(item)}) + "\n")
            manifest = base / "manifest.json"
            manifest.write_text(json.dumps({"repositories": []}))
            sha = hashlib.sha256(manifest.read_bytes()).hexdigest()
            args = [sys.executable, "-I", str(SCRIPT), "--recovery-root", str(root),
                    "--journal", str(journal), "--manifest", str(manifest),
                    "--manifest-sha256", sha]
            result = subprocess.run(args, capture_output=True, text=True, check=True)
            entry = json.loads(result.stdout)["entries"][0]
            self.assertEqual(entry["decision"], "preserve_pending_verification")
            self.assertEqual(entry["owner_status"], "not_in_manifest")
            self.assertEqual(item.read_text(), "evidence")
            args[-1] = "0" * 64
            self.assertNotEqual(subprocess.run(args, capture_output=True).returncode, 0)
            self.assertEqual(item.read_text(), "evidence")


if __name__ == "__main__":
    unittest.main()
