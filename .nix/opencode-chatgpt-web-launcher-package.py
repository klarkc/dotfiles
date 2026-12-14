#!/usr/bin/env python3
"""Check the launcher archive's minimal source delta and fail-closed AppRun."""

from pathlib import Path
import sys


def guard(path):
    source = path.read_text()
    trap = """if [ -z "$APPIMAGE_EXIT_AFTER_INSTALL" ] ; then
  trap atexit EXIT
fi

"""
    if source.count(trap) != 1:
        raise ValueError("Upstream launcher trap contract changed")
    source = source.replace(trap, "", 1)
    start = source.index("HAVE_NO_SANDBOX=0\n")
    end = source.index("\natexit()", start)
    prior = source[start:end]
    if "NO_SANDBOX=(--no-sandbox)" not in prior:
        raise ValueError("Upstream sandbox fallback contract changed")
    replacement = """# Require the Chromium sandbox. No automatic or explicit no-sandbox
# fallback; refuse before registering the exit trap that launches Electron.
for arg in "${args[@]}" ; do
  case "$arg" in
    --no-sandbox|--no-sandbox=*|--disable-setuid-sandbox|--disable-namespace-sandbox|--disable-seccomp-filter-sandbox|--disable-web-security)
      echo "Sandbox-disabling arguments are not supported." >&2
      exit 1
      ;;
  esac
done
if [ "$(id -u)" -eq 0 ] || ! unshare -Ur true 2>/dev/null ; then
  echo "Chromium sandbox prerequisites are not satisfied." >&2
  exit 1
fi
NO_SANDBOX=()
""" + trap
    path.write_text(source[:start] + replacement + source[end:])
    print("AppRun sandbox guard: fail closed")


def verify(original, rebuilt):
    def files(root):
        return {str(p.relative_to(root)): p for p in root.rglob("*") if p.is_file()}

    before, after = files(original), files(rebuilt)
    if before.keys() != after.keys():
        raise ValueError("Launcher archive inventory changed")
    changed = {name for name in before if before[name].read_bytes() != after[name].read_bytes()}
    expected = {"electron/runtime-supervisor.cjs", "electron/runtime.cjs"}
    if changed != expected:
        raise ValueError("Unexpected launcher archive source delta")
    print(f"Launcher archive: {len(before)} files, exactly {len(changed)} source modules changed")


if __name__ == "__main__":
    action = sys.argv[1]
    if action == "guard":
        guard(Path(sys.argv[2]))
    elif action == "verify":
        verify(Path(sys.argv[2]), Path(sys.argv[3]))
    else:
        raise SystemExit("Expected guard or verify")
