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
in
pkgs.buildEnv {
  name = "firefox-bridge-runtime";
  paths = [
    native
    server
    setup
    cli
  ];
}
