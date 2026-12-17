{
  runCommand,
  bubblewrap,
  slirp4netns,
  xorg-server,
  mcp-proxy,
  cloudflared,
  python3,
  tigervnc,
  xprop,
  makeFontsConf,
  dejavu_fonts,
}:
# Private launcher dependencies, pinned through the existing nixpkgs input.
# This package has no entrypoint or listener. The legacy experimental
# controller needs a separately reviewed isolated runner: merely binding
# a proxy to host loopback is not sufficient local access isolation.
# Bump note: verify the exact mcp-proxy CLI, namespace/network lifecycle,
# Chromium sandbox, and private ingress contract when updating nixpkgs.
# TigerVNC, xprop and the DejaVu fontconfig are consumed by
# .local/bin/opencode-chatgpt-web-private-launcher; recheck its x0vncserver
# and vncpasswd flags when TigerVNC changes.
let
  fontsConf = makeFontsConf { fontDirectories = [ dejavu_fonts ]; };
in
runCommand "opencode-chatgpt-web-isolation-runtime"
  {
    nativeBuildInputs = [
      mcp-proxy
    ];
  }
  ''
    export HOME="$TMPDIR/home"
    mkdir -p "$HOME" "$out/libexec/opencode-chatgpt-web-isolation/bin"
    bin="$out/libexec/opencode-chatgpt-web-isolation/bin"
    ln -s ${bubblewrap}/bin/bwrap "$bin/bwrap"
    ln -s ${slirp4netns}/bin/slirp4netns "$bin/slirp4netns"
    ln -s ${xorg-server}/bin/Xvfb "$bin/Xvfb"
    ln -s ${mcp-proxy}/bin/mcp-proxy "$bin/mcp-proxy"
    ln -s ${cloudflared}/bin/cloudflared "$bin/cloudflared"
    ln -s ${python3}/bin/python3 "$bin/python3"
    ln -s ${tigervnc}/bin/x0vncserver "$bin/x0vncserver"
    ln -s ${tigervnc}/bin/vncpasswd "$bin/vncpasswd"
    ln -s ${tigervnc}/bin/vncviewer "$bin/vncviewer"
    ln -s ${xprop}/bin/xprop "$bin/xprop"
    mkdir -p "$out/share/opencode-chatgpt-web-isolation"
    ln -s ${fontsConf} "$out/share/opencode-chatgpt-web-isolation/fonts.conf"
    for command in "$bin"/*; do
      test -x "$command"
    done

    # A help-only compatibility check; never start the proxy.
    "$bin/mcp-proxy" --help > "$TMPDIR/mcp-proxy-help"
    for flag in --host --port --stateless --log-level --no-pass-environment; do
      grep -Fq -- "$flag" "$TMPDIR/mcp-proxy-help"
    done
  ''
