{
  pkgs,
  opencodePackage ? pkgs.opencode,
}:

let
  opencodeCodexAuthImport = pkgs.callPackage ./opencode-codex-auth-tools.nix { };

  loadAnthropicAuth = pkgs.writeText "opencode-load-anthropic-auth.sh" ''
    if [ -z "''${ANTHROPIC_API_KEY:-}" ] && [ -r "$HOME/.profile_override" ]; then
      ANTHROPIC_API_KEY="$(
        set +x
        . "$HOME/.profile_override" >/dev/null 2>&1 || exit 1
        printf '%s' "''${ANTHROPIC_API_KEY:-''${SOLO098_CLAUDE_API_KEY:-''${CLAUDE_API_KEY:-}}}"
      )" || unset ANTHROPIC_API_KEY
      if [ -n "''${ANTHROPIC_API_KEY:-}" ]; then
        export ANTHROPIC_API_KEY
      fi
    fi
  '';

  syncCodexAuth = pkgs.writeText "opencode-sync-codex-auth.sh" ''
    codex_auth="''${CODEX_HOME:-$HOME/.codex}/auth.json"
    data_home="''${XDG_DATA_HOME:-$HOME/.local/share}"
    opencode_auth="''${OPENCODE_AUTH_FILE:-$data_home/opencode/auth.json}"

    if [ -f "$codex_auth" ] && { [ ! -f "$opencode_auth" ] || [ "$codex_auth" -nt "$opencode_auth" ]; }; then
      ${pkgs.lib.getExe opencodeCodexAuthImport} >/dev/null 2>&1 || true
    fi
  '';
in
pkgs.symlinkJoin {
  name = "${opencodePackage.name}-with-codex-auth";
  paths = [ opencodePackage ];
  nativeBuildInputs = [ pkgs.makeWrapper ];

  postBuild = ''
    wrapProgram $out/bin/opencode \
      --run '. ${loadAnthropicAuth}' \
      --run '. ${syncCodexAuth}'
  '';
}
