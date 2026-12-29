"""Fail-closed process inspection without relying on the host's /proc."""
import importlib.util
from pathlib import Path
import tempfile
import unittest
from unittest import mock


SCRIPT = Path(__file__).resolve().parents[1] / "scripts" / "clean.py"
spec = importlib.util.spec_from_file_location("disk_cleanup_clean", SCRIPT)
clean = importlib.util.module_from_spec(spec)
spec.loader.exec_module(clean)


class ProcessActivityTest(unittest.TestCase):
    def test_unavailable_proc_is_uncertain(self):
        with mock.patch.object(clean.os, "scandir", side_effect=PermissionError):
            self.assertIn("visibility incomplete", clean.process_activity(Path("/repo")))

    def test_inaccessible_live_process_is_uncertain(self):
        with tempfile.TemporaryDirectory() as directory:
            pid = Path(directory) / "123456789"
            pid.mkdir()
            entry = mock.Mock(name=pid.name, path=str(pid))
            entry.name = pid.name
            scanner = mock.MagicMock()
            scanner.__enter__.return_value = iter([entry])
            with mock.patch.object(clean.os, "scandir", return_value=scanner), \
                 mock.patch.object(clean.os, "readlink", side_effect=PermissionError):
                self.assertIn("visibility incomplete", clean.process_activity(Path("/repo")))

    def test_disappeared_process_is_not_activity(self):
        entry = mock.Mock(path="/nonexistent-process-test/123456789")
        entry.name = "123456789"
        scanner = mock.MagicMock()
        scanner.__enter__.return_value = iter([entry])
        with mock.patch.object(clean.os, "scandir", return_value=scanner), \
             mock.patch.object(clean.os, "readlink", side_effect=FileNotFoundError):
            self.assertIsNone(clean.process_activity(Path("/repo")))


if __name__ == "__main__":
    unittest.main()
