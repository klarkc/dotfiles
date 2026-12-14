"""Real X11 smoke, strictly inside an authenticated disposable Xvfb.

Arguments: server source, pinned Xvfb executable. No model or network call.
The test lease lives under a private temporary root, never the operator's lease.
"""
import base64
import ctypes as C
import importlib.util
import json
import os
from pathlib import Path
import secrets
import select
import struct
import subprocess
import sys
import tempfile
import time


def fixture(root):
    lib = C.CDLL(os.environ["OPENCODE_DESKTOP_X11_LIB"])
    P, I, UL, UI = C.c_void_p, C.c_int, C.c_ulong, C.c_uint
    def bind(name, args, ret=I):
        fn = getattr(lib, name)
        fn.argtypes, fn.restype = args, ret
        return fn
    assert 200 <= int(os.environ["DISPLAY"][1:]) < 400
    d = bind("XOpenDisplay", [C.c_char_p], P)(None)
    assert d
    rw = bind("XDefaultRootWindow", [P], UL)(d)
    w = bind("XCreateSimpleWindow", [P, UL, I, I, UI, UI, UI, UL, UL], UL)(
        d, rw, 0, 0, 800, 450, 0, 0, 0xffffff)
    atom = bind("XInternAtom", [P, C.c_char_p, I], UL)
    prop = bind("XChangeProperty", [P, UL, UL, UL, I, I, P, I])
    def set32(window, name, kind, value):
        v = UL(value)
        prop(d, window, atom(d, name, 0), atom(d, kind, 0), 32, 0, C.byref(v), 1)
    # A tiny EWMH fixture, not a real window manager.
    supported = (UL * 3)(*(atom(d, n, 0) for n in
                         (b"_NET_ACTIVE_WINDOW", b"_NET_CURRENT_DESKTOP", b"_NET_WM_PID")))
    prop(d, rw, atom(d, b"_NET_SUPPORTED", 0), atom(d, b"ATOM", 0),
         32, 0, C.cast(supported, P), len(supported))
    set32(rw, b"_NET_ACTIVE_WINDOW", b"WINDOW", w)
    set32(rw, b"_NET_CURRENT_DESKTOP", b"CARDINAL", 0)
    set32(w, b"_NET_WM_PID", b"CARDINAL", os.getpid())
    cls = C.create_string_buffer(b"fixture\0Fixture\0")
    prop(d, w, atom(d, b"WM_CLASS", 0), atom(d, b"STRING", 0), 8, 0,
         C.cast(cls, P), len(cls)-1)
    bind("XSelectInput", [P, UL, C.c_long])(d, w, (1<<15)|(1<<0)|(1<<3))
    bind("XMapRaised", [P, UL])(d, w)
    bind("XSetInputFocus", [P, UL, I, UL])(d, w, 1, 0)
    gc = bind("XCreateGC", [P, UL, UL, P], P)(d, w, 0, None)
    sync = bind("XSync", [P, I])
    def draw():
        fg = bind("XSetForeground", [P, P, UL])
        fill = bind("XFillRectangle", [P, UL, P, I, I, UI, UI])
        fg(d, gc, 0xffffff); fill(d, w, gc, 0, 0, 800, 450)
        fg(d, gc, 0x087c45); fill(d, w, gc, 100, 100, 260, 100)
        sync(d, 0)
    draw()
    (root/"ready").touch()
    class Event(C.Structure):
        _fields_ = [("type", I), ("serial", UL), ("send_event", I),
                    ("display", P), ("window", UL), ("root", UL),
                    ("subwindow", UL), ("time", UL), ("x", I), ("y", I),
                    ("x_root", I), ("y_root", I), ("state", UI),
                    ("button", UI), ("same_screen", I)]
    e = (C.c_long * 24)()
    next_ev = bind("XNextEvent", [P, P])
    lookup = bind("XLookupString", [P, P, I, C.POINTER(UL), P])
    try:
        while True:
            next_ev(d, C.byref(e))
            ev = C.cast(C.byref(e), C.POINTER(Event)).contents
            record = None
            if ev.type == 12:
                draw()
            elif ev.type == 5 and ev.button == 1:
                record = {"click": [ev.x, ev.y]}
            elif ev.type == 2:
                b = C.create_string_buffer(128); k = UL()
                n = lookup(C.byref(e), C.cast(b, P), 127, C.byref(k), None)
                # Store only synthetic keystrokes, never the real desktop.
                record = {"key": b.raw[:n].decode("ascii", errors="replace"),
                          "keysym": k.value}
            if record is not None:
                with (root/"events.jsonl").open("a") as f:
                    f.write(json.dumps(record)+"\n")
    finally:
        bind("XCloseDisplay", [P])(d)


def load_server(source):
    spec = importlib.util.spec_from_file_location("desktop_mcp", source)
    m = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(m)
    return m


def serve_fixture(source, root):
    # Exercise the production stdio handler with a test-only lease store.
    # Never read or write the operator's actual desktop lease.
    assert root.stat().st_uid == os.getuid() and not root.stat().st_mode & 0o077
    m = load_server(source)
    store = m.LeaseStore(root)
    with store.locked():
        lease = m.valid_lease(store.read())
        assert 200 <= int(lease["display"][1:]) < 400
        assert Path(lease["authority"]).parent == root
    m.serve(m.Desktop(store))


class Stdio:
    def __init__(self, process):
        self.p = process
        self.i = 0
        self.pending = bytearray()

    def call(self, method, params=None):
        self.i += 1
        req = {"jsonrpc": "2.0", "id": self.i, "method": method,
               "params": params or {}}
        self.p.stdin.write((json.dumps(req) + "\n").encode())
        self.p.stdin.flush()
        deadline = time.monotonic() + 15
        while b"\n" not in self.pending:
            remaining = deadline - time.monotonic()
            assert remaining > 0 and select.select([self.p.stdout], [], [], remaining)[0], "MCP response timeout"
            data = os.read(self.p.stdout.fileno(), 65536)
            assert data, "MCP server closed stdio"
            self.pending.extend(data)
            assert len(self.pending) <= 8_000_000, "Oversized fixture response"
        line, _, rest = self.pending.partition(b"\n")
        self.pending = bytearray(rest)
        response = json.loads(line)
        assert response["id"] == self.i and response["jsonrpc"] == "2.0"
        assert "result" in response, "Unexpected protocol error"
        return response["result"]

    def tool(self, name, args=None):
        return self.call("tools/call", {"name": name, "arguments": args or {}})


def smoke(source, xvfb):
    m = load_server(source)
    with tempfile.TemporaryDirectory(prefix="desktop-x11-smoke-") as name:
        root = Path(name)
        choices = [n for n in range(200, 400)
                   if not Path(f"/tmp/.X{n}-lock").exists()
                   and not Path(f"/tmp/.X11-unix/X{n}").exists()]
        assert choices
        n = secrets.choice(choices); display = f":{n}"
        auth = root/"Xauthority"
        def field(b):return struct.pack(">H", len(b))+b
        auth.write_bytes(struct.pack(">H", 65535)+field(b"")+field(str(n).encode())+
                         field(b"MIT-MAGIC-COOKIE-1")+field(secrets.token_bytes(16)))
        auth.chmod(0o600)
        env = {k: os.environ[k] for k in ("PATH", "OPENCODE_DESKTOP_X11_LIB")
               if k in os.environ}
        env.update(DISPLAY=display, XAUTHORITY=str(auth), HOME=name, LC_ALL="C")
        x = ui = server = None
        try:
            x = subprocess.Popen([xvfb, display, "-screen", "0", "800x450x24",
                                  "-nolisten", "tcp", "-auth", str(auth), "-noreset"],
                                 env=env, stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)
            for _ in range(80):
                assert x.poll() is None
                if subprocess.run(["xdotool", "getdisplaygeometry"], env=env,
                                  stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL).returncode == 0:
                    break
                time.sleep(.1)
            else:raise RuntimeError("Private X11 display unavailable")
            ui = subprocess.Popen([sys.executable, __file__, "--fixture", name], env=env,
                                  stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)
            for _ in range(80):
                assert ui.poll() is None
                if (root/"ready").is_file():break
                time.sleep(.1)
            else:raise RuntimeError("Synthetic X11 application unavailable")
            # All state below is created for this test-only display and root.
            store = m.LeaseStore(root)
            authstat = auth.stat()
            lease = {"id": "synthetic", "uid": os.getuid(), "scope": "desktop",
                     "display": display, "authority": str(auth),
                     "authority_identity": [authstat.st_dev, authstat.st_ino],
                     "socket_identity": m.socket_identity(display),
                     "expires": time.monotonic()+120, "consumer": None}
            with store.locked():store.write(lease)
            server = subprocess.Popen([sys.executable, __file__, "--serve-fixture",
                                       str(source.resolve()), name], env=env,
                                      stdin=subprocess.PIPE, stdout=subprocess.PIPE,
                                      stderr=subprocess.DEVNULL)
            client = Stdio(server)
            init = client.call("initialize", {"protocolVersion": "2025-03-26"})
            assert init["protocolVersion"] == "2025-03-26"
            assert {t["name"] for t in client.call("tools/list")["tools"]} == {
                "status", "capture", "click", "key", "type_text"}
            assert json.loads(client.tool("status")["content"][0]["text"])["authorized"]
            # Independent expected pixels for the synthetic X11 fixture.
            rgb = bytearray(b"\xff" * (800 * 450 * 3))
            for y in range(100, 200):
                rgb[(y*800+100)*3:(y*800+360)*3] = bytes.fromhex("087c45") * 260
            expected_png = m.png_rgb((800, 450), rgb)

            def capture():
                time.sleep((m.QUIET_MS+200)/1000)
                r = client.tool("capture")
                assert not r.get("isError"), "Capture was refused"
                assert [p["type"] for p in r["content"]] == ["text", "image"]
                assert r["content"][1]["mimeType"] == "image/png"
                png = base64.b64decode(r["content"][1]["data"], validate=True)
                assert png == expected_png, "Stdio capture differs from reference PNG"
                meta = json.loads(r["content"][0]["text"])
                assert (meta["width"], meta["height"]) == (800, 450)
                return meta["snapshot"]

            def action(tool, args):
                r = client.tool(tool, args)
                assert not r.get("isError"), "Synthetic action was refused"
                assert json.loads(r["content"][0]["text"]) == {
                    "performed": True, "recapture_required": True}
            def events():
                p = root/"events.jsonl"
                return [json.loads(l) for l in p.read_text().splitlines()] if p.exists() else []
            sid = capture()
            action("click", {"snapshot": sid, "x": 230, "y": 150})
            time.sleep(.2)
            assert {"click": [230, 150]} in events(), "Click not independently observed"
            print("Real normalized screenshot and X11 click: PASS", flush=True)
            sid = capture()
            action("key", {"snapshot": sid, "key": "Tab"})
            time.sleep(.2)
            assert any(e.get("keysym") == 0xff09 for e in events()), "Tab not observed"
            print("Allowlisted keyboard input: PASS", flush=True)
            sid = capture()
            before = len(events())
            action("type_text", {"snapshot": sid, "text": "Synthetic 42!"})
            # XSync/xdotool completion does not guarantee the application
            # has consumed its asynchronous event queue yet.
            deadline = time.monotonic() + 3
            while True:
                typed = "".join(e.get("key", "") for e in events()[before:])
                if len(typed) >= len("Synthetic 42!") or time.monotonic() >= deadline:
                    break
                time.sleep(.05)
            assert typed == "Synthetic 42!", "Synthetic text differs: " + repr(typed)
            print("Literal text via stdin, no clipboard: PASS", flush=True)
            sid = capture()
            subprocess.run(["xdotool", "mousemove", "30", "30"], env=env, check=True,
                           stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)
            count = len(events())
            refused = client.tool("click", {"snapshot": sid, "x": 230, "y": 150})
            assert refused.get("isError") is True, "Concurrent input was accepted"
            assert "refused" in json.loads(refused["content"][0]["text"])
            assert len(events()) == count
            # The rejected action consumes the snapshot. No replay.
            replay = client.tool("click", {"snapshot": sid, "x": 230, "y": 150})
            assert replay.get("isError") is True
            assert len(events()) == count
            print("Concurrent input, error response and replay rejection: PASS", flush=True)
            with store.locked():store.revoke()
            assert not json.loads(client.tool("status")["content"][0]["text"])["authorized"]
            revoked = client.tool("capture")
            assert revoked.get("isError") is True
            assert all(p["type"] != "image" for p in revoked["content"])
            print("Stdio MCP handshake, exact PNG bytes, revocation: PASS", flush=True)
            print("X11_DESKTOP_CONTRACT: PASS", flush=True)
        finally:
            for p in (server, ui, x):
                if p and p.poll() is None:
                    p.terminate()
                    try:p.wait(timeout=5)
                    except subprocess.TimeoutExpired:p.kill();p.wait(timeout=5)


if __name__ == "__main__":
    os.umask(0o077)
    if sys.argv[1] == "--fixture":
        fixture(Path(sys.argv[2]))
    elif sys.argv[1] == "--serve-fixture":
        serve_fixture(Path(sys.argv[2]), Path(sys.argv[3]))
    else:
        smoke(Path(sys.argv[1]), sys.argv[2])
