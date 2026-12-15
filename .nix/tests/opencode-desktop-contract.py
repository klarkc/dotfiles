"""No real X11 display or external service is accessed by these tests."""
import importlib.util
import json
import contextlib
import io
import os
from pathlib import Path
import struct
import sys
import tempfile
import time
import unittest
from unittest.mock import patch
import zlib

SOURCE = Path(sys.argv.pop(1))
CONFIG = Path(sys.argv.pop(1))
spec = importlib.util.spec_from_file_location("desktop_cli", SOURCE)
m = importlib.util.module_from_spec(spec)
spec.loader.exec_module(m)


class FakeX11:
    def __init__(self):
        self.context = {
            "window": "123", "desktop": "0", "size": [10, 10],
            "identity": "test", "pointer": "pointer-fingerprint", "last_input_ms": 100,
        }
        self.hash = "pixels"
        self.actions = []
        self.fail = False
        self.calls = 0

    def sample(self):
        return self.context.copy()

    def screenshot(self, size, directory):
        self.calls += 1
        return m.png_rgb(size, bytes(size[0] * size[1] * 3)), self.hash

    def click(self, x, y):
        self.actions.append(("click", x, y))
        if self.fail:
            raise m.Refused("uncertain")

    def key(self, key):
        self.actions.append(("key", key))

    def type_text(self, text):
        self.actions.append(("type", text))


class Contract(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory()
        self.addCleanup(self.tmp.cleanup)
        self.root = Path(self.tmp.name)
        self.store = m.LeaseStore(self.root)
        self.auth = self.root / "authority"
        self.auth.touch(mode=0o600)
        s = self.auth.stat()
        self.socket = patch.object(m, "socket_identity", return_value=[1, 2])
        self.socket.start()
        self.addCleanup(self.socket.stop)
        self.x = FakeX11()
        self.session = "synthetic-session"
        self.desktop = self.new_desktop()
        self.lease = {
            "uid": os.getuid(), "id": "test", "scope": "desktop-cli", "session": self.session,
            "display": ":123", "authority": str(self.auth),
            "authority_identity": [s.st_dev, s.st_ino],
            "socket_identity": [1, 2], "expires": time.monotonic() + 300,
            "snapshot": None,
        }

    def new_desktop(self, session=None):
        return m.Desktop(self.store, session or self.session, backend=lambda lease: self.x)

    def grant(self):
        with self.store.locked():
            self.store.write(self.lease)

    def capture(self):
        r = self.desktop.capture()
        self.image = Path(r["image"])
        self.assertEqual(self.image.parent, self.store.root)
        self.assertEqual(self.image.stat().st_mode & 0o777, 0o600)
        self.assertEqual(self.image.read_bytes()[:8], b"\x89PNG\r\n\x1a\n")
        self.assertEqual((r["width"], r["height"]), (10, 10))
        return r["snapshot"]

    def click(self, snapshot, x=5, y=5):
        return self.desktop.action("click", {"snapshot": snapshot, "x": x, "y": y})

    def test_no_lease_no_access(self):
        self.assertEqual(self.desktop.status(), {"authorized": False})
        with self.assertRaises(m.Refused):
            self.desktop.capture()
        self.assertEqual(self.x.calls, 0)

    def test_capture_and_single_click(self):
        self.grant()
        sid = self.capture()
        self.assertEqual(self.store.path.stat().st_mode & 0o777, 0o600)
        self.desktop = self.new_desktop()
        self.assertEqual(self.click(sid), {"performed": True, "recapture_required": True})
        self.assertFalse(self.image.exists())
        with self.assertRaises(m.Refused):
            self.click(sid)
        self.assertEqual(self.x.actions, [("click", 5, 5)])

    def test_other_instance_denied(self):
        self.grant()
        sid = self.capture()
        other = self.new_desktop("other-session")
        with self.assertRaises(m.Refused):
            other.capture()
        with self.assertRaises(m.Refused):
            other.action("click", {"snapshot": sid, "x": 5, "y": 5})
        with self.assertRaises(m.Refused):
            other.discard_image(sid)
        self.assertEqual(other.status(), {"authorized": False})
        self.assertTrue(self.image.exists())
        self.assertTrue(self.click(sid)["performed"])

    def test_revoke_denies_snapshot(self):
        self.grant()
        sid = self.capture()
        with self.store.locked():
            self.store.revoke()
        self.assertFalse(self.image.exists())
        with self.assertRaises(m.Refused):
            self.click(sid)
        self.assertFalse(self.x.actions)

    def test_expired_lease_denied(self):
        self.lease["expires"] = time.monotonic() - 1
        self.grant()
        with self.assertRaises(m.Refused):
            self.capture()

    def test_expired_snapshot_denied(self):
        self.grant()
        sid = self.capture()
        self.desktop.clock = lambda: time.monotonic() + m.SNAPSHOT_SECONDS + 2
        self.assertTrue(self.desktop.status()["authorized"])
        self.assertFalse(self.image.exists())
        with self.assertRaises(m.Refused):
            self.click(sid)
        self.assertFalse(self.x.actions)

    def test_identity_change_denied(self):
        self.grant()
        sid = self.capture()
        self.x.context["identity"] = "changed"
        with self.assertRaises(m.Refused):
            self.click(sid)
        self.assertFalse(self.x.actions)

    def test_input_activity_denied(self):
        self.grant()
        sid = self.capture()
        self.x.context["last_input_ms"] += m.INPUT_TOLERANCE_MS + 1
        with self.assertRaises(m.Refused):
            self.click(sid)
        self.assertFalse(self.x.actions)

    def test_changed_pixels_denied(self):
        self.grant()
        sid = self.capture()
        self.x.hash = "changed"
        with self.assertRaises(m.Refused):
            self.click(sid)
        self.assertFalse(self.x.actions)

    def test_invalid_coordinates_and_snapshot(self):
        self.grant()
        sid = self.capture()
        with self.assertRaises(m.Refused):
            self.click(sid, x=10)
        sid = self.capture()
        with self.assertRaises(m.Refused):
            self.click("0"*32)
        self.assertFalse(self.x.actions)

    def test_uncertain_input_cannot_replay(self):
        self.grant()
        sid = self.capture()
        self.x.fail = True
        with self.assertRaises(m.Refused):
            self.click(sid)
        with self.assertRaises(m.Refused):
            self.click(sid)
        self.assertEqual(len(self.x.actions), 1)

    def test_authority_replacement_denied(self):
        self.grant()
        self.auth.rename(self.auth.with_suffix(".previous"))
        self.auth.touch(mode=0o600)
        with self.assertRaises(m.Refused):
            self.capture()

    def test_socket_replacement_denied(self):
        self.grant()
        self.socket.stop()
        with patch.object(m, "socket_identity", return_value=[1, 3]):
            with self.assertRaises(m.Refused):
                self.capture()

    def test_unsafe_file_mode_denied(self):
        self.grant()
        self.auth.chmod(0o644)
        with self.assertRaises(m.Refused):
            self.capture()

    def test_key_allowlist_and_literal_text(self):
        self.grant()
        sid = self.capture()
        self.desktop.action("key", {"snapshot": sid, "key": "Tab"})
        sid = self.capture()
        with self.assertRaises(m.Refused):
            self.desktop.action("key", {"snapshot": sid, "key": "alt+F4"})
        sid = self.capture()
        self.desktop.action("type_text", {"snapshot": sid, "text": "synthetic"})
        sid = self.capture()
        with self.assertRaises(m.Refused):
            self.desktop.action("type_text", {"snapshot": sid, "text": "test\n"})
        self.assertEqual(self.x.actions, [("key", "Tab"), ("type", "synthetic")])

    def test_discard_image_retains_snapshot(self):
        self.grant()
        sid = self.capture()
        self.desktop = self.new_desktop()
        self.assertEqual(self.desktop.discard_image(sid), {"image_removed": True})
        self.assertFalse(self.image.exists())
        self.assertTrue(self.click(sid)["performed"])

    def test_recapture_removes_previous_image(self):
        self.grant()
        self.capture()
        old = self.image
        self.capture()
        self.assertFalse(old.exists())
        self.assertTrue(self.image.exists())

    def test_concurrent_operation_refused(self):
        self.grant()
        with self.store.locked():
            with self.assertRaises(m.Refused):
                self.desktop.capture()
        self.assertEqual(self.x.calls, 0)

    def test_lease_bound_before_first_capture(self):
        self.grant()
        with self.assertRaises(m.Refused):
            self.new_desktop("other-session").capture()
        self.assertEqual(self.x.calls, 0)

    def test_noninteractive_authorize_refused(self):
        with patch.object(m.sys.stdin, "isatty", return_value=False):
            with self.assertRaises(m.Refused):
                m.authorize(self.store, self.session, 300)
        self.assertIsNone(self.store.read())

    def test_cli_status_and_no_serve(self):
        output = io.StringIO()
        with contextlib.redirect_stdout(output):
            m.main(["status"], store=self.store)
        self.assertEqual(json.loads(output.getvalue()), {"authorized": False})
        with contextlib.redirect_stderr(io.StringIO()):
            with self.assertRaises(SystemExit) as e:
                m.main(["serve"], store=self.store)
        self.assertEqual(e.exception.code, 2)
        self.assertEqual(self.x.calls, 0)

    def test_orphaned_private_image_removed(self):
        self.grant()
        orphan = self.store.image_path("a" * 32)
        orphan.touch(mode=0o600)
        self.assertTrue(self.desktop.status()["authorized"])
        self.assertFalse(orphan.exists())

    def test_expiry_removes_private_image_and_lease(self):
        self.grant()
        self.capture()
        self.desktop.clock = lambda: time.monotonic() + 301
        self.assertEqual(self.desktop.status(), {"authorized": False})
        self.assertFalse(self.store.path.exists())
        self.assertFalse(self.image.exists())

    def test_png_pixels_preserved(self):
        rgb = bytes(range(12))
        b = m.png_rgb((2, 2), rgb)
        self.assertEqual(struct.unpack(">IIBBBBB", b[16:29]), (2, 2, 8, 2, 0, 0, 0))
        i = 8
        chunks = []
        while i < len(b):
            n = struct.unpack(">I", b[i:i+4])[0]
            kind, data = b[i+4:i+8], b[i+8:i+8+n]
            crc = struct.unpack(">I", b[i+8+n:i+12+n])[0]
            self.assertEqual(zlib.crc32(kind+data)&0xffffffff, crc)
            chunks.append((kind, data))
            i += n+12
        self.assertEqual([k for k, _ in chunks], [b"IHDR", b"IDAT", b"IEND"])
        self.assertEqual(zlib.decompress(chunks[1][1]), b"\0"+rgb[:6]+b"\0"+rgb[6:])

    def test_no_desktop_mcp_registration(self):
        c = json.loads(CONFIG.read_text())
        self.assertNotIn("desktop_local", c["mcp"])
        self.assertFalse(any(k.startswith("desktop_local_") for k in c["permission"]))
        self.assertFalse(c["mcp"]["playwright"]["enabled"])
        self.assertEqual(c["update"], "disable")


if __name__ == "__main__":
    unittest.main()
