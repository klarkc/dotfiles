"""No real X11 display or external service is accessed by these tests."""
import base64
import importlib.util
import json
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
spec = importlib.util.spec_from_file_location("desktop_mcp", SOURCE)
m = importlib.util.module_from_spec(spec)
spec.loader.exec_module(m)


class FakeX11:
    def __init__(self):
        self.context = {
            "window": "123", "desktop": "0", "size": (10, 10),
            "identity": "test", "pointer": b"x=3 y=4", "last_input_ms": 100,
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
        self.desktop = m.Desktop(self.store, backend=lambda lease: self.x)
        self.lease = {
            "uid": os.getuid(), "id": "test", "scope": "desktop",
            "display": ":123", "authority": str(self.auth),
            "authority_identity": [s.st_dev, s.st_ino],
            "socket_identity": [1, 2], "expires": time.monotonic() + 300,
            "consumer": None,
        }

    def grant(self):
        with self.store.locked():
            self.store.write(self.lease)

    def capture(self):
        r = self.desktop.capture()
        self.assertEqual(r["content"][1]["type"], "image")
        self.assertEqual(r["content"][1]["mimeType"], "image/png")
        b = base64.b64decode(r["content"][1]["data"], validate=True)
        self.assertEqual(b[:8], b"\x89PNG\r\n\x1a\n")
        return json.loads(r["content"][0]["text"])["snapshot"]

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
        self.assertEqual(self.click(sid), {"performed": True, "recapture_required": True})
        with self.assertRaises(m.Refused):
            self.click(sid)
        self.assertEqual(self.x.actions, [("click", 5, 5)])

    def test_other_instance_denied(self):
        self.grant()
        self.capture()
        other = m.Desktop(self.store, backend=lambda lease: self.x)
        with self.assertRaises(m.Refused):
            other.capture()
        self.assertEqual(other.status(), {"authorized": False})

    def test_revoke_denies_snapshot(self):
        self.grant()
        sid = self.capture()
        with self.store.locked():
            self.store.revoke()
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

    def test_protocol_discovery_without_lease(self):
        init = m.dispatch(self.desktop, "initialize", {"protocolVersion": "2025-03-26"})
        self.assertEqual(init["protocolVersion"], "2025-03-26")
        tools = m.dispatch(self.desktop, "tools/list", {})["tools"]
        self.assertEqual({t["name"] for t in tools},
                         {"status", "capture", "click", "key", "type_text"})
        self.assertEqual(self.x.calls, 0)
        with self.assertRaises(NotImplementedError):
            m.dispatch(self.desktop, "unknown", {})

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

    def test_default_configuration_disabled_and_asks(self):
        c = json.loads(CONFIG.read_text())
        s = c["mcp"]["desktop_local"]
        self.assertEqual(s["command"], ["opencode-desktop-mcp", "serve"])
        self.assertIs(s["enabled"], False)
        self.assertIs(s["codemode"], False)
        for name in ("capture", "click", "key", "type_text"):
            self.assertEqual(c["permission"]["desktop_local_"+name], "ask")


if __name__ == "__main__":
    unittest.main()
