"""Recovery discovery must not traverse links or mount points."""
import importlib.util
from pathlib import Path
import tempfile
from types import SimpleNamespace
import unittest
from unittest import mock


SCRIPT = Path(__file__).resolve().parents[1] / "scripts" / "clean.py"
spec = importlib.util.spec_from_file_location("recovery_discovery_clean", SCRIPT)
clean = importlib.util.module_from_spec(spec)
spec.loader.exec_module(clean)


class RecoveryDiscoveryTest(unittest.TestCase):
    def test_scan_error_is_not_silently_ignored(self):
        with tempfile.TemporaryDirectory() as directory:
            state = Path(directory)
            ctx = SimpleNamespace(state=state, run=state / "current")

            def broken_walk(path, *, topdown, followlinks, onerror):
                onerror(PermissionError("cannot inspect recovery"))
                yield

            with mock.patch.object(clean.os, "walk", side_effect=broken_walk):
                with self.assertRaises(PermissionError):
                    clean.recovery_trees(ctx)

    def test_does_not_discover_through_mount_or_symlink(self):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            state = root / "state"
            state.mkdir()
            good = state / "20200101T000000/recovery"
            (good / "repos").mkdir(parents=True)
            mount = state / "mounted"
            (mount / "20200101T000000/recovery/repos").mkdir(parents=True)
            external = root / "external"
            (external / "20200101T000000/recovery/repos").mkdir(parents=True)
            (state / "link").symlink_to(external)
            ctx = SimpleNamespace(state=state, run=state / "current")
            with mock.patch.object(clean.os.path, "ismount", side_effect=lambda p: Path(p) == mount):
                found = [p for p, _ in clean.recovery_trees(ctx)]
            self.assertEqual(found, [good])


if __name__ == "__main__":
    unittest.main()
