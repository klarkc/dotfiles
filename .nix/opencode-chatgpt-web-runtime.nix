{
  lib,
  stdenv,
  patchelf,
  python3,
  opencode-chatgpt-web-src,
  opencode-chatgpt-web-release,
}:
# Rebuild the three JS bundles from the locked source against the exact
# production dependencies in the official standalone runtime. No npm/Bun
# resolution, setup, authentication, browser launch, or listener at build time.
# Bump note: update the source tag and matching runtime archive together.
# Recheck the upstream manifest, Bun ABI, strict model routes, locked Instant
# picker evidence, identity plugin, private ingress contract, and isolated
# tests before updating this package.
# Upgrade source: only an OpenCode fork release (ristiisa or its parent
# phishbacon/opencode-chatgpt-web). The launcher's "Update to v6.x" button and
# the newer miuuyy/codex-chatgpt-web releases (6.1.19-6.2.2 as of 2026-12-21)
# are the Codex-only original: they lack the native OpenCode passthrough and
# identity plugin, so taking them breaks the GPT Web Instant route. Never use
# that button; wait for a fork release rebased on the newer original.
stdenv.mkDerivation {
  pname = "opencode-chatgpt-web-runtime";
  version = "6.1.18-rc3.oc.2";
  src = opencode-chatgpt-web-src;
  patches = [
    ./opencode-chatgpt-web-strict-models.patch
    ./opencode-chatgpt-web-existing-private-install.patch
    ./opencode-chatgpt-web-image-catalog.patch
    ./opencode-chatgpt-web-manual-approval.patch
    # ChatGPT usage-limit picker: disabled one-position 6.2 Instant track.
    ./opencode-chatgpt-web-locked-instant.patch
  ];
  nativeBuildInputs = [
    patchelf
    python3
  ];
  dontConfigure = true;
  dontBuild = true;
  # The runtime manifest includes hashes of the executable and launch script.
  # Patch those explicitly before regenerating it, not during generic fixup.
  dontFixup = true;
  installPhase = ''
    runHook preInstall
    export HOME="$TMPDIR/home"
    bundle="$out/libexec/opencode-chatgpt-web"
    mkdir -p "$HOME" "$bundle" "$out/bin"
    python3 ${./opencode-chatgpt-web-runtime-manifest.py} verify \
      ${opencode-chatgpt-web-release} "$PWD/package.json"
    cp -a ${opencode-chatgpt-web-release}/. "$bundle/"
    chmod -R u+w "$bundle"
    # This release's Bun segfaults if its RPATH is rewritten. The
    # Nix glibc interpreter alone resolves its libc dependencies.
    patchelf --set-interpreter "$(cat ${stdenv.cc}/nix-support/dynamic-linker)" "$bundle/runtime/bun"
    test "$("$bundle/runtime/bun" --version)" = 1.4.0
    ln -s "$bundle/app/node_modules" node_modules
    # Exercise the patched production implementation against synthetic approval
    # cards before bundling; no browser, credentials or external network.
    "$bundle/runtime/bun" test tests/manual-approval-budget.test.ts tests/chatgpt-locked-instant.test.ts
    "$bundle/runtime/bun" build src/cli.ts \
      --target=bun --minify --packages=external --external=playwright-core \
      --outfile="$bundle/app/cli.js"
    "$bundle/runtime/bun" build src/adapters/chatgpt-web/browser-helper-main.ts \
      --target=node --format=cjs --minify --packages=external --external=playwright-core \
      --outfile="$bundle/app/browser-helper.cjs"
    "$bundle/runtime/bun" build src/opencode/identity-plugin-entry.ts \
      --target=node --format=esm --outfile="$bundle/app/opencode-identity-plugin.js"
    patchShebangs "$bundle/bin"
    python3 ${./opencode-chatgpt-web-runtime-manifest.py} refresh "$bundle" "$PWD/package.json"
    python3 ${./opencode-chatgpt-web-runtime-manifest.py} verify "$bundle" "$PWD/package.json"
    ln -s ../libexec/opencode-chatgpt-web/bin/codex-chatgpt-web "$out/bin/codex-chatgpt-web"
    test "$("$out/bin/codex-chatgpt-web" --version)" = "$version"
    runHook postInstall
  '';
  meta = {
    description = "Pinned OpenCode ChatGPT Web runtime with strict model and private ingress contracts";
    homepage = "https://github.com/ristiisa/opencode-chatgpt-web";
    license = lib.licenses.mit;
    platforms = [ "x86_64-linux" ];
    mainProgram = "codex-chatgpt-web";
  };
}
