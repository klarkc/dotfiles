{
  pkgs,
  opencodePackage ? pkgs.opencode,
}:

let
  opencodeCodexAuthImport = pkgs.callPackage ./opencode-codex-auth-tools.nix { };

  # Claude runs only through Claude Max (claude-agent); the billed Anthropic
  # API route is retired. Clear BASH_ENV and every API credential variable so
  # the Claude shell wrapper can never fall back to API billing.
  claudeMax = pkgs.writeShellScript "opencode-claude-max" ''
    set -euo pipefail
    unset BASH_ENV ENV ANTHROPIC_API_KEY ANTHROPIC_AUTH_TOKEN ANTHROPIC_BASE_URL
    unset CLAUDE_API_KEY SOLO098_CLAUDE_API_KEY CLAUDE_CODE_OAUTH_TOKEN
    unset CLAUDE_CODE_USE_BEDROCK CLAUDE_CODE_USE_VERTEX CLAUDE_CODE_USE_FOUNDRY
    unset ANTHROPIC_CUSTOM_HEADERS CLAUDE_CODE_SIMPLE
    if ! ${pkgs.lib.getExe pkgs.claude-code} auth status 2>/dev/null |
      ${pkgs.lib.getExe pkgs.jq} -e '.loggedIn == true and .authMethod == "claude.ai" and .subscriptionType == "max"' >/dev/null; then
      echo 'Claude Agent requires a Claude Max subscription login; refusing API fallback.' >&2
      exit 1
    fi
    exec ${pkgs.lib.getExe pkgs.claude-code} "$@"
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
      --run '. ${syncCodexAuth}' \
      --set OPENCODE_CLAUDE_PATH ${claudeMax}
  '';
}
