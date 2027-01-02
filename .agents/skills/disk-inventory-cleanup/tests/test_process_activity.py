"""Fail-closed process inspection without relying on the host's /proc."""
import importlib.util
import os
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
            uid = os.geteuid()
            (pid / "status").write_text(f"Uid:\t{uid}\t{uid}\t{uid}\t{uid}\n")
            entry = mock.Mock(name=pid.name, path=str(pid))
            entry.name = pid.name
            scanner = mock.MagicMock()
            scanner.__enter__.return_value = iter([entry])
            with mock.patch.object(clean.os, "scandir", return_value=scanner), \
                 mock.patch.object(clean.os, "readlink", side_effect=PermissionError):
                self.assertIn("visibility incomplete", clean.process_activity(Path("/repo")))

    def test_other_user_inaccessible_does_not_hide_own_active_process(self):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            other, own = root / "100001", root / "100002"
            for pid, uid in ((other, os.geteuid() + 1), (own, os.geteuid())):
                pid.mkdir()
                (pid / "status").write_text(f"Uid:\t{uid}\t{uid}\t{uid}\t{uid}\n")
            entries = [mock.Mock(name=p.name, path=str(p)) for p in (other, own)]
            for entry, pid in zip(entries, (other, own)):
                entry.name = pid.name
            scanner = mock.MagicMock()
            scanner.__enter__.return_value = iter(entries)
            def readlink(path):
                if Path(path).parent == other:
                    raise PermissionError
                return "/repo/working"
            with mock.patch.object(clean.os, "scandir", return_value=scanner), \
                 mock.patch.object(clean.os, "readlink", side_effect=readlink):
                self.assertEqual(clean.process_activity(Path("/repo")), "process cwd 100002")

    def test_unknown_owner_remains_uncertain(self):
        with tempfile.TemporaryDirectory() as directory:
            pid = Path(directory) / "100003"
            pid.mkdir()
            (pid / "status").write_text("Name:\tfixture\n")
            entry = mock.Mock(path=str(pid))
            entry.name = pid.name
            scanner = mock.MagicMock()
            scanner.__enter__.return_value = iter([entry])
            with mock.patch.object(clean.os, "scandir", return_value=scanner):
                self.assertIn("visibility incomplete", clean.process_activity(Path("/repo")))

    def test_accessible_other_user_process_is_still_detected(self):
        with tempfile.TemporaryDirectory() as directory:
            pid = Path(directory) / "100004"
            pid.mkdir()
            uid = os.geteuid() + 1
            (pid / "status").write_text(f"Uid:\t{uid}\t{uid}\t{uid}\t{uid}\n")
            entry = mock.Mock(path=str(pid))
            entry.name = pid.name
            scanner = mock.MagicMock()
            scanner.__enter__.return_value = iter([entry])
            with mock.patch.object(clean.os, "scandir", return_value=scanner), \
                 mock.patch.object(clean.os, "readlink", return_value="/repo"):
                self.assertEqual(clean.process_activity(Path("/repo")), "process cwd 100004")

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
