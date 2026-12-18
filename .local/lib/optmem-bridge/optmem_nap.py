#!/usr/bin/env python3
"""Operator diagnostic for OptMem's wake size and pending compressions.

Compressions follow the upstream OptMem contract: the primary agent session
settles each pending block itself, through the optmem_nap MCP tool, before its
next action. This command only reports; it never compresses or writes.
"""
from __future__ import annotations

import argparse
import json
import os
import re
import subprocess
import sys
from pathlib import Path

HOME = Path.home()
MEMO = HOME / ".local/state/optmem-prototype-2026-10-08/memo"
MEMORY = HOME / ".optmem/memory"
BRIDGE = Path(__file__).resolve().parent
NONE_LEFT = "Nothing left to compress."


def memo(*args: str) -> str:
    env = {**os.environ, "PYTHONDONTWRITEBYTECODE": "1", "MEMORY_DIR": str(MEMORY)}
    result = subprocess.run([sys.executable, "-B", str(MEMO), *args], env=env,
                            capture_output=True, text=True, timeout=30)
    if result.returncode != 0:
        raise RuntimeError("memo %s failed: %s" % (args[0], result.stderr.strip()[-300:]))
    return result.stdout


def remaining(prompt: str) -> int:
    """Pending compressions announced by a `memo nap` prompt."""
    if NONE_LEFT in prompt:
        return 0
    match = re.search(r"(\d+) compressions? remains? after this one", prompt)
    return int(match.group(1)) + 1 if match else 1


def preflight() -> str:
    result = subprocess.run([sys.executable, "-B", str(BRIDGE / "production_preflight.py")],
                            capture_output=True, text=True, timeout=60)
    try:
        return json.loads(result.stdout)["status"]
    except (ValueError, KeyError):
        return "UNKNOWN"


def check(out=print, gate=preflight) -> int:
    wake = memo("wake")
    pending = remaining(memo("nap"))
    out("gate=%s wake_bytes=%d wake_lines=%d pending_compressions=%d"
        % (gate(), len(wake.encode()), wake.count("\n"), pending))
    return 0 if pending == 0 else 2


def main() -> int:
    cli = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    cli.add_argument("--check", action="store_true", help="accepted for compatibility; checking is the only mode")
    cli.parse_args()
    return check()


if __name__ == "__main__":
    raise SystemExit(main())
