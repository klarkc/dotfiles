"""Explicit human setup: register only the approved signed extension's native host."""
import json
import os
from pathlib import Path
import sys
import tempfile


def main():
    if len(sys.argv) != 2:
        raise SystemExit("Usage: firefox-bridge-setup (run by the operator)")
    # Stable profile path survives Nix upgrades. Never change Firefox prefs or
    # install an unsigned add-on, restart Firefox, or touch profile data.
    native = Path.home() / ".nix-profile/bin/firefox-bridge-native"
    if not native.is_file() or not os.access(native, os.X_OK):
        raise SystemExit("Install the dotfiles profile first")
    folder = Path.home() / ".mozilla/native-messaging-hosts"
    folder.mkdir(parents=True, exist_ok=True, mode=0o700)
    target = folder / "firefox_bridge_native_host.json"
    manifest = {
        "name": "firefox_bridge_native_host",
        "description": "Managed Firefox Bridge",
        "path": str(native),
        "type": "stdio",
        "allowed_extensions": ["firefox-bridge@firefox-bridge.local"],
    }
    if target.exists() or target.is_symlink():
        if target.is_symlink() or json.loads(target.read_text()) != manifest:
            raise SystemExit("Existing native host differs; manual reconciliation required")
    else:
        with tempfile.NamedTemporaryFile(dir=folder, mode="w", delete=False) as f:
            path = Path(f.name)
            json.dump(manifest, f)
        try:
            os.link(path, target)  # refuse an overlapping install, never overwrite
        finally:
            path.unlink()
    print("Native host registered. Install the reviewed signed XPI manually.")


if __name__ == "__main__":
    main()
