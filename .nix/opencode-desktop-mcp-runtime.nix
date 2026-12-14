{ pkgs }:
let
  python = pkgs.python3.withPackages (ps: [ ps.pillow ]);
  runtimeInputs = [
    python
    pkgs.xdotool
    pkgs.xprintidle
    pkgs.xprop
    pkgs.scrot
  ];
  x11Library = "${pkgs.libx11}/lib/libX11.so.6";
  runtime = pkgs.writeShellApplication {
    name = "opencode-desktop-mcp";
    inherit runtimeInputs;
    text = ''
      umask 077
      export OPENCODE_DESKTOP_X11_LIB="${x11Library}"
      exec ${python}/bin/python3 ${./opencode-desktop-mcp.py} "$@"
    '';
  };
in
# Bump note: on nixpkgs changes verify xdotool stdin typing, xprintidle,
# scrot capture, Xauthority handling, PNG normalization and the real X11 smoke.
runtime.overrideAttrs (old: {
  passthru = (old.passthru or { }) // {
    x11Contract =
      pkgs.runCommand "opencode-desktop-mcp-x11-contract"
        { nativeBuildInputs = runtimeInputs ++ [ pkgs.xorg-server ]; }
        ''
          export HOME="$TMPDIR"
          export OPENCODE_DESKTOP_X11_LIB="${x11Library}"
          python3 -B ${./tests/opencode-desktop-mcp-x11-smoke.py} ${./opencode-desktop-mcp.py} ${pkgs.xorg-server}/bin/Xvfb
          touch "$out"
        '';
  };
})
