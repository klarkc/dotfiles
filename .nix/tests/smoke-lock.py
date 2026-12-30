#!/usr/bin/env python3
"""Exercise the real smoke target with concurrent, offline fixture suites."""

import os
from pathlib import Path
import select
import shutil
import signal
import subprocess
import tempfile
import time

ROOT = Path(__file__).resolve().parents[2]


def wait_for(path, process):
    deadline = time.monotonic() + 15
    while not path.exists():
        if process.poll() is not None:
            raise AssertionError(f"fixture exited early: {process.communicate()}")
        if time.monotonic() > deadline:
            raise AssertionError(f"timed out waiting for {path.name}")
        time.sleep(0.02)


def main():
    with tempfile.TemporaryDirectory(prefix="smoke-lock-test-") as tmp:
        root = Path(tmp)
        runtime = root / "runtime"
        runtime.mkdir()
        procs = []
        try:
            for name in ("first", "second"):
                repo = root / name
                scripts = repo / ".local/bin"
                scripts.mkdir(parents=True)
                shutil.copyfile(ROOT / "Makefile", repo / "Makefile")
                script = scripts / "fixture-smoke-test"
                script.write_text(
                    "#!/bin/sh\n"
                    'if [ "$1" = api-token ]; then\n'
                    '  touch "$MARKER"\n'
                    '  while [ ! -e "$RELEASE" ]; do sleep 0.02; done\n'
                    "fi\n"
                )
                script.chmod(0o755)
                env = os.environ.copy()
                env.update(
                    XDG_RUNTIME_DIR=str(runtime),
                    SMOKE_TESTS_ENABLED="true",
                    MARKER=str(root / f"{name}-entered"),
                    RELEASE=str(root / f"{name}-release"),
                )
                for key in (
                    "SKIP_SMOKE", "MAKEFLAGS", "MFLAGS", "GNUMAKEFLAGS",
                    "MAKEFILES", "MAKELEVEL", "MAKEOVERRIDES",
                ):
                    env.pop(key, None)
                proc = subprocess.Popen(
                    ["make", "smoke"], cwd=repo, env=env,
                    stdout=subprocess.PIPE, stderr=subprocess.STDOUT, text=True,
                    start_new_session=True,
                )
                procs.append(proc)
                if name == "first":
                    wait_for(root / "first-entered", proc)
            # flock -n fails immediately only if the first suite holds the lock.
            assert select.select([procs[1].stdout], [], [], 15)[0], "no lock wait message"
            line = procs[1].stdout.readline()
            assert "another suite is running" in line, line
            assert not (root / "second-entered").exists()
            (root / "first-release").touch()
            assert procs[0].wait(timeout=15) == 0, procs[0].communicate()
            wait_for(root / "second-entered", procs[1])
            (root / "second-release").touch()
            assert procs[1].wait(timeout=15) == 0, procs[1].communicate()

            # Fail closed when a shared runtime directory is unavailable.
            bad_env = env.copy()
            bad_env.pop("XDG_RUNTIME_DIR")
            result = subprocess.run(
                ["make", "smoke"], cwd=repo, env=bad_env,
                capture_output=True, text=True, timeout=15,
            )
            assert result.returncode != 0 and "XDG_RUNTIME_DIR" in result.stderr

            # A failing smoke must fail the target and release the lock.
            script.write_text("#!/bin/sh\nexit 7\n")
            result = subprocess.run(
                ["make", "smoke"], cwd=repo, env=env,
                capture_output=True, text=True, timeout=15,
            )
            assert result.returncode != 0 and "FAILED" in result.stderr

            # A terminated suite must not leave the advisory lock held.
            script.write_text(
                '#!/bin/sh\ntouch "$MARKER"\nwhile :; do sleep 1; done\n'
            )
            env["MARKER"] = str(root / "interrupted-entered")
            interrupted = subprocess.Popen(
                ["make", "smoke"], cwd=repo, env=env,
                stdout=subprocess.PIPE, stderr=subprocess.STDOUT, text=True,
                start_new_session=True,
            )
            procs.append(interrupted)
            wait_for(root / "interrupted-entered", interrupted)
            os.killpg(interrupted.pid, signal.SIGKILL)
            interrupted.wait(timeout=15)
            script.write_text("#!/bin/sh\nexit 0\n")
            result = subprocess.run(
                ["make", "smoke"], cwd=repo, env=env,
                capture_output=True, text=True, timeout=15,
            )
            assert result.returncode == 0, result.stderr
        finally:
            for proc in procs:
                if proc.poll() is None:
                    os.killpg(proc.pid, signal.SIGKILL)
                proc.communicate()
    print("smoke-lock: PASS serialization, failure propagation and lock release")


if __name__ == "__main__":
    main()
