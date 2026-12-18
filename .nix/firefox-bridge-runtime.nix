{ pkgs, firefox-bridge-src }:
let
  # Bump note: use the upstream npm lock with the locked source, refresh
  # npmDepsHash, review the native host and adapter, and match the signed XPI.
  bridge = pkgs.buildNpmPackage {
    pname = "firefox-bridge";
    version = "0.3.25";
    src = firefox-bridge-src;
    npmDepsHash = "sha256-09Q3dFn2y159d3eyHeWrVAFGHjuoSpUbi2Vht1WN0O8=";
    npmFlags = [ "--ignore-scripts" ];
    dontNpmBuild = true;
    installPhase = ''
      runHook preInstall
      mkdir -p "$out/lib/firefox-bridge"
      cp -a native-host mcp-server firefox-bridge-bot node_modules package.json "$out/lib/firefox-bridge/"
      cp ${./firefox-bridge-session.mjs} "$out/lib/firefox-bridge/mcp-server/src/managed-session.mjs"
      runHook postInstall
    '';
  };
  native = pkgs.writeShellApplication {
    name = "firefox-bridge-native";
    runtimeInputs = [
      pkgs.nodejs
      pkgs.util-linux
    ];
    text = ''
      umask 077
      XDG_RUNTIME_DIR="/run/user/$(id -u)"
      export XDG_RUNTIME_DIR
      test -d "$XDG_RUNTIME_DIR"
      test -O "$XDG_RUNTIME_DIR"
      exec flock -n "$XDG_RUNTIME_DIR/firefox-bridge-native.lock" node ${bridge}/lib/firefox-bridge/native-host/src/index.js
    '';
  };
  server = pkgs.writeShellApplication {
    name = "firefox-bridge-session";
    runtimeInputs = [
      pkgs.nodejs
      pkgs.coreutils
    ];
    text = ''
      umask 077
      XDG_RUNTIME_DIR="/run/user/$(id -u)"
      export XDG_RUNTIME_DIR
      test -d "$XDG_RUNTIME_DIR"
      test -O "$XDG_RUNTIME_DIR"
      tmp=$(mktemp -d "$XDG_RUNTIME_DIR/firefox-bridge-client.XXXXXXXX")
      trap 'rm -rf -- "$tmp"' EXIT
      export TMPDIR="$tmp"
      node ${bridge}/lib/firefox-bridge/mcp-server/src/managed-session.mjs "$@"
    '';
  };
  setup = pkgs.writeShellApplication {
    name = "firefox-bridge-setup";
    runtimeInputs = [ pkgs.python3 ];
    text = ''
      umask 077
      exec python3 ${./firefox-bridge-setup.py} ${native}/bin/firefox-bridge-native "$@"
    '';
  };
  cli = pkgs.writeShellApplication {
    name = "browser-session";
    runtimeInputs = [
      pkgs.python3
      pkgs.mcporter
      server
    ];
    text = ''
      umask 077
      exec python3 ${./firefox-bridge-cli.py} "$@"
    '';
  };
  # Deliberate operator recovery after a crash or reboot. MCPorter refuses to
  # start while the metadata of a dead daemon remains, and browser-session
  # never restarts the shared daemon by design.
  recover = pkgs.writeShellApplication {
    name = "browser-session-recover";
    runtimeInputs = [
      pkgs.coreutils
      pkgs.jq
      pkgs.mcporter
      pkgs.procps
      cli
    ];
    text = ''
      umask 077
      check_only=0
      [ "''${1:-}" = "--check" ] && check_only=1
      daemon_dir="$HOME/.mcporter/daemon"
      metadata="$daemon_dir/user.json"
      if mcporter daemon status --json 2>/dev/null | jq -e '.pid? // empty' >/dev/null 2>&1; then
        echo "MCPorter daemon is running; nothing to recover."
        exit 0
      fi
      if pgrep -f "mcporter/dist/daemon|firefox-bridge-session|managed-session.mjs" >/dev/null; then
        echo "Live MCPorter transports exist; refusing automatic recovery. Inspect: pgrep -af mcporter" >&2
        exit 1
      fi
      if [ -e "$metadata" ]; then
        pid=$(jq -r '.pid // empty' "$metadata" 2>/dev/null || true)
        if [ -n "$pid" ] && kill -0 "$pid" 2>/dev/null; then
          echo "Recorded daemon pid $pid is still alive; refusing recovery." >&2
          exit 1
        fi
        if [ "$check_only" = 1 ]; then
          echo "Stale daemon metadata found (pid ''${pid:-unknown} is gone); run without --check to retire it."
          exit 2
        fi
        retired="$daemon_dir/retired-generation-$(date -u +%Y%m%dT%H%M%SZ)-recover"
        mkdir -m 700 "$retired"
        mv "$metadata" "$retired/user.json"
        [ -S "$daemon_dir/user.sock" ] && mv "$daemon_dir/user.sock" "$retired/user.sock"
        echo "Retired stale daemon metadata into $(basename "$retired")."
      elif [ "$check_only" = 1 ]; then
        echo "No daemon and no stale metadata; run without --check to start it."
        exit 2
      fi
      mcporter daemon start
      run=$(browser-session new)
      browser-session call "$run" list_tabs '{}'
    '';
  };
in
pkgs.buildEnv {
  name = "firefox-bridge-runtime";
  paths = [
    native
    server
    setup
    cli
    recover
  ];
}
