#!/usr/bin/env python3
"""Operator routine for OptMem's pending compressions (memo naps).

Agents never run `memo nap` themselves: the wake plugin hands them the memory
as reference data only. This routine is the deliberate, operator-triggered
path. It asks the pinned memo tool for the next pending block, lets an
isolated OpenCode run (no tools, no plugins, one step) write the single
compressed line, validates the byte budget and stores it through memo. The
canonical LOG is never touched; naps only write the TREE summaries.
"""
from __future__ import annotations

import argparse
import hashlib
import json
import os
import re
import subprocess
import sys
import tempfile
from pathlib import Path

HOME = Path.home()
MEMO = HOME / ".local/state/optmem-prototype-2026-10-08/memo"
MEMORY = HOME / ".optmem/memory"
BRIDGE = Path(__file__).resolve().parent
SNAPSHOTS = HOME / ".local/state/optmem-production/snapshots"
MAX_LINE_BYTES = 280
MODEL = "claude-agent/opus"
RUN_RE = re.compile(r"\bnap (\d+)-(\d+) \"<your line>\"")
NONE_LEFT = "Nothing left to compress."


def memo(*args: str) -> str:
    env = {**os.environ, "PYTHONDONTWRITEBYTECODE": "1", "MEMORY_DIR": str(MEMORY)}
    result = subprocess.run([sys.executable, "-B", str(MEMO), *args], env=env,
                            capture_output=True, text=True, timeout=30)
    if result.returncode != 0:
        raise RuntimeError("memo %s failed: %s" % (args[0], result.stderr.strip()[-300:]))
    return result.stdout


def pending_block(prompt: str) -> tuple[int, int] | None:
    """The block memo asks for next, or None when nothing is pending."""
    if NONE_LEFT in prompt:
        return None
    match = RUN_RE.search(prompt)
    if not match:
        raise RuntimeError("Unrecognized memo nap prompt")
    return int(match.group(1)), int(match.group(2))


def remaining(prompt: str) -> int:
    match = re.search(r"(\d+) compressions? remains? after this one", prompt)
    return int(match.group(1)) + 1 if match else (0 if NONE_LEFT in prompt else 1)


def answer_text(events: str) -> str:
    """Last text part of an `opencode run --format json` stream."""
    texts = []
    for line in events.splitlines():
        try:
            event = json.loads(line)
        except ValueError:
            continue
        if event.get("type") == "text" and isinstance(event.get("part"), dict):
            texts.append(str(event["part"].get("text", "")))
    return texts[-1].strip() if texts else ""


def clean_line(text: str) -> str:
    line = " ".join(text.replace("“", '"').replace("”", '"').split())
    if line.startswith('"') and line.endswith('"') and len(line) > 1:
        line = line[1:-1].strip()
    return line.replace('"', "'")


def validate_line(line: str) -> str | None:
    if not line or "\n" in line:
        return "empty or multi-line"
    if len(line.encode("utf-8")) > MAX_LINE_BYTES:
        return "%d bytes, limit %d" % (len(line.encode("utf-8")), MAX_LINE_BYTES)
    if re.search(r"(?i)(password|secret|api.key|bearer|token=|sk-[A-Za-z0-9]{10,})", line):
        return "looks like it contains a credential"
    return None


def compose_instructions(prompt: str, retry_note: str = "") -> str:
    return (
        "You compress agent memories for OptMem. Reply with exactly ONE line and nothing else: "
        "no quotes, no preamble, no markdown, no newline. The line must be at most 280 UTF-8 bytes "
        "(accented characters cost 2 bytes), in Portuguese (pt-BR), third person about the user "
        "or neutral facts. Keep what has lasting effect: preferences, standing decisions, durable "
        "project facts, current designs. Drop status chatter and transient detail. When a later "
        "memory supersedes an earlier one keep the later. Invent nothing. Never include secrets, "
        "tokens, IPs, emails or credentials. When topics differ, join the durable parts with ';'.\n\n"
        + retry_note + prompt
    )


def isolated_config(model: str) -> dict:
    deny_all = {"action": "*", "resource": "*", "effect": "deny"}
    return {
        "$schema": "https://opencode.ai/config.json",
        "model": model,
        "small_model": model,
        "policies": [
            {"action": "plugin.use", "resource": "*", "effect": "deny"},
            {"action": "mcp.use", "resource": "*", "effect": "deny"},
        ],
        "permissions": [deny_all],
        "agents": {"optmem_nap": {
            "description": "Writes one OptMem compression line; no tools.",
            "mode": "primary",
            "model": model,
            "permissions": [deny_all],
            "steps": 1,
        }},
        "default_agent": "optmem_nap",
        "experimental": {"subagent_depth": 0},
    }


class OpenCodeWriter:
    def __init__(self, model: str, opencode: str = "opencode"):
        self.model = model
        self.opencode = opencode
        self.tmp = tempfile.TemporaryDirectory(prefix="optmem-nap-")
        os.chmod(self.tmp.name, 0o700)
        self.config = Path(self.tmp.name) / "opencode.json"
        self.config.write_text(json.dumps(isolated_config(model)) + "\n")
        self.config.chmod(0o600)

    def __call__(self, instructions: str) -> str:
        env = {**os.environ, "OPENCODE_CONFIG": str(self.config), "NO_COLOR": "1"}
        result = subprocess.run(
            [self.opencode, "run", "--standalone", "--archived", "--format", "json",
             "--agent", "optmem_nap", "-m", self.model, "--title", "OptMem nap"],
            cwd=self.tmp.name, env=env, input=instructions, capture_output=True, text=True, timeout=600,
        )
        if result.returncode != 0:
            raise RuntimeError(f"opencode run failed (exit {result.returncode})")
        return answer_text(result.stdout)


def compress_all(write, out=print, max_attempts: int = 4) -> int:
    """Settle every pending block; `write(instructions) -> line` is the model."""
    done = 0
    while True:
        prompt = memo("nap")
        block = pending_block(prompt)
        if block is None:
            return done
        lo, hi = block
        note = ""
        for attempt in range(1, max_attempts + 1):
            line = clean_line(write(compose_instructions(prompt, note)))
            problem = validate_line(line)
            if problem is None:
                break
            note = ("Your previous answer was rejected (%s). Shorten it and answer again "
                    "with one line of at most 280 bytes.\n\n" % problem)
            out("block %d-%d attempt %d rejected: %s" % (lo, hi, attempt, problem))
        else:
            raise RuntimeError("block %d-%d: no valid line after %d attempts" % (lo, hi, max_attempts))
        saved = memo("nap", "%d-%d" % (lo, hi), line)
        if "saved." not in saved:
            raise RuntimeError("memo refused block %d-%d: %s" % (lo, hi, saved.strip()[:200]))
        done += 1
        out("block %d-%d saved (%d bytes); %d remaining" % (lo, hi, len(line.encode()), remaining(prompt) - 1))


def digest(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()


def preflight() -> str:
    result = subprocess.run([sys.executable, "-B", str(BRIDGE / "production_preflight.py")],
                            capture_output=True, text=True, timeout=60)
    try:
        return json.loads(result.stdout)["status"]
    except (ValueError, KeyError):
        return "UNKNOWN"


def snapshot(name: str) -> None:
    subprocess.run([sys.executable, "-B", str(BRIDGE / "production_snapshot.py"), "seal",
                    "--snapshot", str(SNAPSHOTS / name)], check=True, timeout=300,
                   stdout=subprocess.DEVNULL)


def check(out=print) -> int:
    wake = memo("wake")
    pending = remaining(memo("nap"))
    out("gate=%s wake_bytes=%d wake_lines=%d pending_compressions=%d"
        % (preflight(), len(wake.encode()), wake.count("\n"), pending))
    return 0 if pending == 0 else 2


def main() -> int:
    cli = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    cli.add_argument("--check", action="store_true", help="report gate, wake size and pending compressions")
    cli.add_argument("--model", default=MODEL)
    cli.add_argument("--no-sync", action="store_true", help="skip the private Git backup after compressing")
    args = cli.parse_args()
    if args.check:
        return check()
    status = preflight()
    if status != "READY":
        raise SystemExit("OptMem production gate is %s; refusing to compress" % status)
    if pending_block(memo("nap")) is None:
        print(NONE_LEFT)
        return 0
    stamp = __import__("datetime").datetime.now().strftime("%Y%m%dT%H%M%S")
    before = digest(MEMORY / "LOG.txt")
    snapshot("pre-nap-" + stamp)
    done = compress_all(OpenCodeWriter(args.model))
    if digest(MEMORY / "LOG.txt") != before:
        raise SystemExit("Canonical LOG changed during naps; inspect before continuing")
    snapshot("post-nap-" + stamp)
    if not args.no_sync:
        subprocess.run([sys.executable, "-B", str(BRIDGE / "git_sync.py"), "sync"], check=True, timeout=300)
    print("compressions=%d" % done)
    return check()


if __name__ == "__main__":
    raise SystemExit(main())
