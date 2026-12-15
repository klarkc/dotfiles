"""Supervised local desktop CLI. Explicit operator lease for one session.

This coordinates a single trusted Unix account, not a sandbox against other
processes with the same UID. No server, network listener or MCP registration.
"""

import argparse
import contextlib
import ctypes as C
import fcntl
import hashlib
import json
import os
from pathlib import Path
import re
import secrets
import stat
import subprocess
import struct
import sys
import tempfile
import time
import zlib

MAX_LEASE_SECONDS = 600
SNAPSHOT_SECONDS = 90
QUIET_MS = 1500
INPUT_TOLERANCE_MS = 250
MAX_PIXELS = 8_500_000
MAX_PNG_BYTES = 5_000_000
SESSION_PATTERN = r"[A-Za-z0-9_-]{8,64}"
SNAPSHOT_PATTERN = r"[a-f0-9]{32}"
KEYS = (
    "Return", "Tab", "Escape", "BackSpace", "Delete", "space",
    "Left", "Right", "Up", "Down", "Home", "End", "Page_Up", "Page_Down",
    "ctrl+a", "ctrl+f", "ctrl+l",
)


class Refused(Exception):
    """A safe operational failure; never return arbitrary subprocess output."""


def require(condition, message):
    if not condition:
        raise Refused(message)


def private_path(path, *, directory=False):
    s = path.lstat()
    kind = stat.S_ISDIR if directory else stat.S_ISREG
    require(kind(s.st_mode) and s.st_uid == os.getuid() and not s.st_mode & 0o077,
            "Expected an owner-only local runtime path")
    return s


class LeaseStore:
    def __init__(self, root=None):
        parent = Path("/run/user") / str(os.getuid()) if root is None else Path(root)
        private_path(parent, directory=True)
        self.root = parent / "opencode-desktop"
        self.root.mkdir(mode=0o700, exist_ok=True)
        private_path(self.root, directory=True)
        self.path = self.root / "lease.json"

    @contextlib.contextmanager
    def locked(self):
        fd = os.open(self.root / "lock", os.O_RDWR | os.O_CREAT | os.O_NOFOLLOW, 0o600)
        try:
            s = os.fstat(fd)
            require(stat.S_ISREG(s.st_mode) and s.st_uid == os.getuid()
                    and not s.st_mode & 0o077, "Invalid desktop lock")
            try:
                fcntl.flock(fd, fcntl.LOCK_EX | fcntl.LOCK_NB)
            except BlockingIOError:
                raise Refused("Desktop operation in progress; do not compete") from None
            yield
        finally:
            os.close(fd)

    def read(self):
        if not self.path.exists():
            return None
        private_path(self.path)
        try:
            return json.loads(self.path.read_text())
        except (ValueError, OSError):
            raise Refused("Invalid desktop lease; revoke and authorize again") from None

    def write(self, lease):
        fd, name = tempfile.mkstemp(dir=self.root, prefix="lease.")
        try:
            with os.fdopen(fd, "w") as f:
                json.dump(lease, f)
                f.flush()
                os.fsync(f.fileno())
            os.replace(name, self.path)
        finally:
            Path(name).unlink(missing_ok=True)

    def image_path(self, sid):
        require(isinstance(sid, str) and re.fullmatch(SNAPSHOT_PATTERN, sid),
                "Invalid snapshot identifier")
        return self.root / f"capture-{sid}.png"

    def purge_images(self):
        # Only our generated filenames in the private runtime directory.
        # Unlink, never follow a symlink or traverse another directory.
        for p in self.root.glob("capture-*.png"):
            if re.fullmatch(r"capture-[a-f0-9]{32}\.png", p.name):
                p.unlink(missing_ok=True)

    def clear_snapshot(self, lease):
        # Persist consumption before any physical input is possible.
        lease["snapshot"] = None
        self.write(lease)
        self.purge_images()

    def current(self, clock=time.monotonic):
        lease = self.read()
        if lease is None:
            self.purge_images()
            return None
        require(isinstance(lease, dict), "Invalid desktop lease")
        if isinstance(lease.get("expires"), (float, int)) and lease["expires"] <= clock():
            self.revoke()
            return None
        snapshot = lease.get("snapshot")
        if isinstance(snapshot, dict) and clock() - snapshot["captured"] > SNAPSHOT_SECONDS:
            self.clear_snapshot(lease)
        elif snapshot is None:
            # Recover an abandoned PNG if capture was interrupted before
            # its metadata was committed, or cleanup was interrupted.
            self.purge_images()
        return lease

    def revoke(self):
        self.path.unlink(missing_ok=True)
        self.purge_images()


def socket_identity(display):
    path = Path("/tmp/.X11-unix") / ("X" + str(int(display[1:].split(".")[0])))
    s = path.lstat()
    require(stat.S_ISSOCK(s.st_mode) and s.st_uid in (0, os.getuid()),
            "Selected X11 socket is not local to this account")
    return [s.st_dev, s.st_ino]


def valid_lease(lease):
    require(isinstance(lease, dict) and lease.get("uid") == os.getuid(),
            "No operator-authorized desktop lease")
    require(lease.get("scope") == "desktop-cli" and
            re.fullmatch(SESSION_PATTERN, str(lease.get("session", ""))) and
            isinstance(lease.get("expires"), (int, float)) and
            time.monotonic() < lease["expires"],
            "Desktop authorization expired or absent")
    require(re.fullmatch(r":\d+(?:\.0)?", str(lease.get("display", ""))),
            "Only an explicitly selected local X11 display is supported")
    auth = Path(lease["authority"])
    s = private_path(auth)
    require([s.st_dev, s.st_ino] == lease["authority_identity"],
            "X11 authorization changed; obtain a new desktop lease")
    require(socket_identity(lease["display"]) == lease["socket_identity"],
            "The X11 session was replaced; authorize again")
    return lease


def png_rgb(size, pixels):
    width, height = size
    require(len(pixels) == width * height * 3, "Invalid RGB screenshot")
    def chunk(kind, data):
        return (struct.pack(">I", len(data)) + kind + data +
                struct.pack(">I", zlib.crc32(kind + data) & 0xffffffff))
    raw = b"".join(b"\0" + pixels[y*width*3:(y+1)*width*3] for y in range(height))
    return (b"\x89PNG\r\n\x1a\n" +
            chunk(b"IHDR", struct.pack(">IIBBBBB", width, height, 8, 2, 0, 0, 0)) +
            chunk(b"IDAT", zlib.compress(raw)) + chunk(b"IEND", b""))


class X11:
    def __init__(self, lease):
        self.lease = valid_lease(lease)
        self.env = {k: os.environ[k] for k in ("PATH", "LANG", "LC_ALL")
                    if k in os.environ}
        self.env.update(DISPLAY=lease["display"], XAUTHORITY=lease["authority"],
                        HOME=str(Path.home()), LC_ALL="C")

    def run(self, *args, data=None, timeout=8):
        try:
            stdin = {"stdin": subprocess.DEVNULL} if data is None else {"input": data}
            r = subprocess.run(args, **stdin, env=self.env, capture_output=True,
                               timeout=timeout, check=True)
            return r.stdout
        except (OSError, subprocess.SubprocessError):
            raise Refused("X11 operation failed; inspect the desktop locally") from None

    def no_held_input(self):
        # Query actual key/button state rather than clearing the operator's modifiers.
        lib = C.CDLL(os.environ.get("OPENCODE_DESKTOP_X11_LIB", "libX11.so.6"))
        def bind(name, args, ret=C.c_int):
            fn = getattr(lib, name)
            fn.argtypes, fn.restype = args, ret
            return fn
        pointer, integer, ulong = C.c_void_p, C.c_int, C.c_ulong
        old = os.environ.get("XAUTHORITY")
        os.environ["XAUTHORITY"] = self.lease["authority"]
        try:
            d = bind("XOpenDisplay", [C.c_char_p], pointer)(self.lease["display"].encode())
        finally:
            if old is None:
                os.environ.pop("XAUTHORITY", None)
            else:
                os.environ["XAUTHORITY"] = old
        require(d, "Cannot query physical input state")
        try:
            keys = (C.c_char * 32)()
            bind("XQueryKeymap", [pointer, C.c_void_p])(d, C.byref(keys))
            require(not any(bytes(keys)), "A keyboard key is held; do not compete")
            root = bind("XDefaultRootWindow", [pointer], ulong)(d)
            rr, child = ulong(), ulong()
            x, y, wx, wy, mask = integer(), integer(), integer(), integer(), C.c_uint()
            ok = bind("XQueryPointer", [pointer, ulong, C.POINTER(ulong), C.POINTER(ulong),
                       *([C.POINTER(integer)] * 4), C.POINTER(C.c_uint)])(
                d, root, C.byref(rr), C.byref(child), C.byref(x), C.byref(y),
                C.byref(wx), C.byref(wy), C.byref(mask))
            require(ok and not mask.value & 0x1f00,
                    "A mouse button is held or pointer state is unavailable")
        finally:
            bind("XCloseDisplay", [pointer])(d)

    def sample(self):
        # All queries are read-only. Do not change focus or workspace.
        window = self.run("xdotool", "getactivewindow").decode().strip()
        require(window.isdigit() and int(window) > 0, "No active X11 window")
        desktop = self.run("xdotool", "get_desktop").decode().strip()
        dimensions = self.run("xdotool", "getdisplaygeometry").decode().split()
        require(desktop.isdigit() and len(dimensions) == 2 and
                all(x.isdigit() for x in dimensions), "Invalid X11 geometry")
        width, height = map(int, dimensions)
        require(0 < width * height <= MAX_PIXELS, "Unsupported desktop dimensions")
        geometry = self.run("xdotool", "getwindowgeometry", "--shell", window)
        identity = self.run("xprop", "-id", window, "_NET_WM_PID", "WM_CLASS")
        require(b"not found" not in identity.lower() and b"no such" not in identity.lower()
                and b"_NET_WM_PID(CARDINAL)" in identity and b"WM_CLASS(STRING)" in identity,
                "Active window identity cannot be verified")
        pointer = self.run("xdotool", "getmouselocation", "--shell")
        self.no_held_input()
        before = time.monotonic()
        idle = self.run("xprintidle").decode().strip()
        after = time.monotonic()
        require(idle.isdigit(), "Unable to verify desktop input activity")
        idle_ms = int(idle)
        require(idle_ms >= QUIET_MS, "Desktop is in use; no concurrent input is allowed")
        return {"window": window, "desktop": desktop, "size": [width, height],
                "identity": hashlib.sha256(identity + geometry).hexdigest(),
                "pointer": hashlib.sha256(pointer).hexdigest(), "last_input_ms": (before + after) * 500 - idle_ms}

    def screenshot(self, size, directory):
        from PIL import Image
        # The file is private and removed even on decoding/capture failure.
        fd, name = tempfile.mkstemp(suffix=".png", dir=directory)
        os.close(fd)
        f = Path(name)
        try:
            self.run("scrot", "-D", self.lease["display"], "-z", "-o", str(f))
            with Image.open(f) as raw:
                require(raw.size == tuple(size) and raw.width * raw.height <= MAX_PIXELS,
                        "Desktop geometry changed during capture")
                pixels = raw.convert("RGB").tobytes()
            pixel_hash = hashlib.sha256(pixels).hexdigest()
            png = png_rgb(size, pixels)
            require(0 < len(png) <= MAX_PNG_BYTES, "Screenshot exceeds the private transport limit")
            return png, pixel_hash
        finally:
            f.unlink(missing_ok=True)

    def click(self, x, y):
        self.run("xdotool", "mousemove", str(x), str(y), "click", "1")

    def key(self, key):
        self.run("xdotool", "key", "--delay", "20", key)

    def type_text(self, text):
        # No clipboard and no literal text in process arguments.
        self.run("xdotool", "type", "--delay", "20", "--file", "-", data=text.encode(),
                 timeout=20)


def same_context(a, b):
    return (all(a[k] == b[k] for k in ("window", "desktop", "size", "identity", "pointer"))
            and abs(a["last_input_ms"] - b["last_input_ms"]) <= INPUT_TOLERANCE_MS)


class Desktop:
    def __init__(self, store, session=None, backend=X11, clock=time.monotonic):
        self.store = store
        self.session = session
        self.backend = backend
        self.clock = clock

    def lease(self):
        lease = valid_lease(self.store.current(self.clock))
        require(self.session == lease["session"],
                "Desktop lease belongs to another execution; ask the operator")
        return lease

    def status(self):
        with self.store.locked():
            try:
                lease = valid_lease(self.store.current(self.clock))
                if self.session is not None:
                    require(self.session == lease["session"], "Another session holds the lease")
            except (Refused, OSError, KeyError, TypeError, ValueError):
                return {"authorized": False}
            return {"authorized": True, "scope": "desktop-cli",
                    "remaining_seconds": max(0, int(lease["expires"] - self.clock()))}

    def capture(self):
        with self.store.locked():
            lease = self.lease()
            self.store.clear_snapshot(lease)
            x = self.backend(lease)
            before = x.sample()
            png, pixel_hash = x.screenshot(before["size"], self.store.root)
            after = x.sample()
            require(same_context(before, after), "Desktop changed during capture")
            valid_lease(lease)
            sid = secrets.token_hex(16)
            path = self.store.image_path(sid)
            snapshot = {"id": sid, "lease_id": lease["id"], "context": after,
                        "pixel_hash": pixel_hash, "captured": self.clock()}
            fd = os.open(path, os.O_WRONLY | os.O_CREAT | os.O_EXCL | os.O_NOFOLLOW, 0o600)
            try:
                with os.fdopen(fd, "wb") as f:
                    f.write(png)
                    f.flush()
                    os.fsync(f.fileno())
                valid_lease(lease)
                lease["snapshot"] = snapshot
                self.store.write(lease)
            except BaseException:
                path.unlink(missing_ok=True)
                raise
            w, h = after["size"]
            return {"snapshot": sid, "image": str(path), "width": w, "height": h,
                    "expires_in": min(SNAPSHOT_SECONDS,
                                      max(0, int(lease["expires"] - self.clock())))}

    def discard_image(self, sid):
        with self.store.locked():
            lease = self.lease()
            snapshot = lease.get("snapshot")
            require(isinstance(snapshot, dict) and snapshot["id"] == sid,
                    "Screenshot is stale or belongs to another capture")
            self.store.image_path(sid).unlink(missing_ok=True)
            return {"image_removed": True}

    def action(self, name, args):
        with self.store.locked():
            lease = self.lease()
            snapshot = lease.get("snapshot")
            # Consume before validation and before input. A different session
            # cannot reach this point; a failed or uncertain action cannot replay.
            self.store.clear_snapshot(lease)
            require(isinstance(snapshot, dict), "Capture the desktop before each input operation")
            require(args.get("snapshot") == snapshot["id"] and
                    self.clock() - snapshot["captured"] <= SNAPSHOT_SECONDS and
                    lease["id"] == snapshot["lease_id"],
                    "Screenshot is stale or does not belong to this authorization")
            x = self.backend(lease)
            before = x.sample()
            require(same_context(snapshot["context"], before),
                    "Focus, workspace, pointer, or operator input changed; capture again")
            _, current_hash = x.screenshot(before["size"], self.store.root)
            after = x.sample()
            require(current_hash == snapshot["pixel_hash"] and same_context(before, after),
                    "Desktop contents or input changed; capture again")
            valid_lease(lease)
            require(self.clock() - snapshot["captured"] <= SNAPSHOT_SECONDS,
                    "Screenshot expired during validation; capture again")
            if name == "click":
                xx, yy = args.get("x"), args.get("y")
                w, h = before["size"]
                require(set(args) == {"snapshot", "x", "y"} and type(xx) is int and
                        type(yy) is int and 0 <= xx < w and 0 <= yy < h,
                        "Invalid screenshot coordinates")
                x.click(xx, yy)
            elif name == "key":
                require(set(args) == {"snapshot", "key"} and args["key"] in KEYS,
                        "Unsupported key or shortcut")
                x.key(args["key"])
            elif name == "type_text":
                text = args.get("text")
                require(set(args) == {"snapshot", "text"} and isinstance(text, str)
                        and re.fullmatch(r"[ -~]{1,512}", text),
                        "Only short printable ASCII non-secret text is supported")
                x.type_text(text)
            else:
                raise Refused("Unknown desktop input operation")
            return {"performed": True, "recapture_required": True}


def authorize(store, session, seconds):
    require(sys.stdin.isatty() and sys.stdout.isatty() and
            os.tcgetpgrp(sys.stdin.fileno()) == os.getpgrp(),
            "Authorize only from your own foreground interactive terminal")
    require(re.fullmatch(SESSION_PATTERN, session), "Invalid execution session identifier")
    require(1 <= seconds <= MAX_LEASE_SECONDS, "Invalid authorization duration")
    display = os.environ.get("DISPLAY", "")
    require(re.fullmatch(r":\d+(?:\.0)?", display), "Run from the intended local X11 session")
    auth = Path(os.environ.get("XAUTHORITY") or Path.home() / ".Xauthority").absolute()
    s = private_path(auth)
    print("Authorize capture of the ENTIRE selected desktop and supervised input for up to",
          seconds, "seconds for execution", session + "?")
    print("Images may be sent to the individually authorized model.")
    require(input("Type AUTHORIZE DESKTOP to continue: ") == "AUTHORIZE DESKTOP",
            "Authorization cancelled")
    with store.locked():
        old = store.current()
        require(not old or old.get("expires", 0) <= time.monotonic(),
                "A desktop lease already exists; revoke it before authorizing again")
        lease = {"id": secrets.token_hex(16), "uid": os.getuid(), "scope": "desktop-cli", "session": session,
                 "display": display, "authority": str(auth),
                 "authority_identity": [s.st_dev, s.st_ino],
                 "socket_identity": socket_identity(display),
                 "expires": time.monotonic() + seconds, "snapshot": None}
        # Confirm Xauthority and a genuine local connection without capturing anything.
        X11(lease).run("xdotool", "getdisplaygeometry")
        store.write(lease)
    print("Desktop lease created. Return to the intended window and stop using input. Revoke when finished.")


def main(argv=None, *, store=None):
    os.umask(0o077)
    parser = argparse.ArgumentParser(description=__doc__)
    commands = parser.add_subparsers(dest="command", required=True)
    for name in ("authorize", "capture", "discard-image", "click", "key", "type-text"):
        sub = commands.add_parser(name)
        sub.add_argument("--session", required=True)
        if name == "authorize":
            sub.add_argument("--seconds", type=int, default=300)
        if name in ("discard-image", "click", "key", "type-text"):
            sub.add_argument("--snapshot", required=True)
        if name == "click":
            sub.add_argument("--x", type=int, required=True)
            sub.add_argument("--y", type=int, required=True)
        if name == "key":
            sub.add_argument("--key", required=True)
    commands.add_parser("status")
    commands.add_parser("revoke")
    args = parser.parse_args(argv)
    try:
        store = LeaseStore() if store is None else store
        session = getattr(args, "session", None)
        if session is not None:
            require(re.fullmatch(SESSION_PATTERN, session), "Invalid execution session identifier")
        desktop = Desktop(store, session)
        if args.command == "authorize":
            authorize(store, session, args.seconds)
            return
        if args.command == "status":
            value = desktop.status()
        elif args.command == "revoke":
            with store.locked():
                store.revoke()
            value = {"revoked": True}
        elif args.command == "capture":
            value = desktop.capture()
        elif args.command == "discard-image":
            value = desktop.discard_image(args.snapshot)
        else:
            payload = {"snapshot": args.snapshot}
            if args.command == "click":
                payload.update(x=args.x, y=args.y)
            elif args.command == "key":
                payload["key"] = args.key
            else:
                # Bounded non-secret input from stdin, not argv.
                # Invalid text still consumes the previous snapshot.
                data = sys.stdin.buffer.read(513)
                payload["text"] = data.decode("ascii", errors="replace")
            value = desktop.action(args.command.replace("-", "_"), payload)
        print(json.dumps(value))
    except (Refused, OSError, KeyError, TypeError, ValueError) as exc:
        print(str(exc) if isinstance(exc, Refused) else "Desktop runtime unavailable; do not replay uncertain input", file=sys.stderr)
        raise SystemExit(1) from None


if __name__ == "__main__":
    main()
