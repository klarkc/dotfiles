{
  lib,
  appimageTools,
  makeFontsConf,
  dejavu_fonts,
  runCommand,
  asar,
  python3,
  opencode-chatgpt-web-launcher-src,
  opencode-chatgpt-web-src,
  opencodeChatgptWebRuntime,
}:
let
  pname = "opencode-chatgpt-web-launcher";
  version = "6.1.18-rc3.oc.2";
  # Bump note: keep this AppImage, its public source, the CLI runtime,
  # asar layout and private-ingress patch on the same upstream release.
  # Recheck the exact source files, the Chromium sandbox guard and
  # all runtime/asar files before updating. No private configuration is
  # copied, installed or launched during this build.
  # Upgrade only from an OpenCode fork release, never through the launcher's
  # "Update" button (Codex-only original); see opencode-chatgpt-web-runtime.nix.
  # The FHS wrapper can hide host fonts and /etc/fonts on non-NixOS.
  # Supply a store-backed config instead of relying on the desktop's fonts.
  fontsConf = makeFontsConf {
    fontDirectories = [ dejavu_fonts ];
    impureFontDirectories = [ ];
    includes = [ ];
  };
  upstream = appimageTools.extract {
    inherit pname version;
    src = opencode-chatgpt-web-launcher-src;
  };
  contents =
    runCommand "${pname}-${version}-appdir"
      {
        nativeBuildInputs = [
          asar
          python3
        ];
      }
      ''
        export HOME="$TMPDIR/home"
        mkdir -p "$HOME" "$out" app-original app-modified
        cp -a ${upstream}/. "$out/"
        chmod -R u+w "$out"
        asar extract "$out/resources/app.asar" app-original
        cp -a app-original/. app-modified/
        for file in electron/runtime-supervisor.cjs electron/runtime.cjs; do
          cmp "app-original/$file" "${opencode-chatgpt-web-src}/launcher/$file"
        done
        patch --batch --fuzz=0 -p1 -d app-modified < ${./opencode-chatgpt-web-launcher-private-ingress.patch}
        python3 ${./opencode-chatgpt-web-launcher-package.py} guard "$out/AppRun"

        # Upstream explicitly unpacks only this shell asset. Preserve the
        # original asset and compare all other unpacked/archived file bytes.
        asar pack app-modified repacked.asar --unpack 'linux-appimage-runner.sh'
        mkdir -p app-verified
        asar extract repacked.asar app-verified
        python3 ${./opencode-chatgpt-web-launcher-package.py} verify app-original app-verified
        diff -qr app-modified app-verified
        diff -qr "$out/resources/app.asar.unpacked" repacked.asar.unpacked
        cp repacked.asar "$out/resources/app.asar"

        # The launcher verifies and copies its own embedded runtime.
        # Use the same manifest-verified bundle as the CLI package.
        mv "$out/resources/runtime" "$TMPDIR/upstream-runtime"
        cp -a ${opencodeChatgptWebRuntime}/libexec/opencode-chatgpt-web "$out/resources/runtime"
        python3 ${./opencode-chatgpt-web-runtime-manifest.py} verify \
          "$out/resources/runtime" "$out/resources/runtime/app/package.json"
        bash -n "$out/AppRun"
      '';
in
appimageTools.wrapAppImage {
  inherit pname version contents;
  # The private controller also needs its interpreter inside the FHS
  # environment when it is started by the launcher.
  extraPkgs = pkgs: [
    pkgs.util-linux
    pkgs.python3
  ];
  profile = ''
    export FONTCONFIG_FILE="${fontsConf}"
  '';
  meta = {
    description = "Pinned OpenCode ChatGPT Web graphical launcher with private ingress and required sandbox";
    homepage = "https://github.com/ristiisa/opencode-chatgpt-web";
    license = lib.licenses.mit;
    platforms = [ "x86_64-linux" ];
    mainProgram = pname;
  };
}
