{
  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixpkgs-unstable";
    # Bump note: the upstream OpenCode source, its locked Bun/node_modules
    # build, the inventory/catalog readiness patches, provider/permission compatibility,
    # version contract and wrapped profile/dev-shell smoke must move together.
    # Includes the upstream MCP first-request registration fix (#60490).
    # Since v2.6.6 (#71261) the explicit-tool-inventory patch hooks the
    # `tools` lowering in openai-responses.ts and OpenResponses.fromRequestWithAdapter;
    # re-check both, and the patch's two provider tests, on every bump.
    # The run catalog-readiness patch relies on the plugin inventory being
    # published after the whole activation batch and on MCP "pending" status
    # (core/src/plugin.ts, core/src/mcp/lifecycle.ts); re-check both, plus
    # MCP STARTUP_GRACE_MS, and run cli/test/run/process.test.ts on every bump.
    opencode-upstream.url = "github:anomalyco/opencode/v2.7.0";
    # Use the upstream release's exact Nixpkgs toolchain (Bun 1.4.4).
    opencode-native-nixpkgs.url = "github:NixOS/nixpkgs/e21fec321d73511849707a7585e4ea155ee4bf40";
    opencode-upstream.inputs.nixpkgs.follows = "opencode-native-nixpkgs";
    # Bump note: source and standalone dependency/runtime archive are one
    # upstream release. See .nix/opencode-chatgpt-web-runtime.nix.
    opencode-chatgpt-web-src = {
      url = "github:ristiisa/opencode-chatgpt-web/v6.1.18-rc3.oc.2";
      flake = false;
    };
    opencode-chatgpt-web-release = {
      url = "tarball+https://github.com/ristiisa/opencode-chatgpt-web/releases/download/v6.1.18-rc3.oc.2/codex-chatgpt-web-linux-amd64.tar.gz";
      flake = false;
    };
    opencode-chatgpt-web-launcher-src = {
      url = "file+https://github.com/ristiisa/opencode-chatgpt-web/releases/download/v6.1.18-rc3.oc.2/codex-web-gpt-6.1.18-rc3.oc.2-linux-x64.AppImage";
      flake = false;
    };
    utils.url = "github:ursi/flake-utils";
    nix-fast-build.url = "github:Mic92/nix-fast-build";
    nix-fast-build.inputs.nixpkgs.follows = "nixpkgs";
    nix-fast-build.inputs.treefmt-nix.follows = "treefmt-nix";
    git-hooks.url = "github:klarkc/git-hooks.nix/add-flake-follows-hook";
    git-hooks.inputs.nixpkgs.follows = "nixpkgs";
    treefmt-nix.url = "github:numtide/treefmt-nix";
    treefmt-nix.inputs.nixpkgs.follows = "nixpkgs";
    kolu.url = "github:juspay/kolu";
    herdr.url = "github:ogulcancelik/herdr";
    herdr.inputs.nixpkgs.follows = "nixpkgs";
    # ZeroClaw is pinned upstream because nixpkgs can lag behind releases.
    # Build the pinned source with this flake's current rustPlatform rather
    # than upstream's own Nix package, so the toolchain follows our nixpkgs.
    # Bump note: run heavy builds one at a time in a systemd scope with MemoryMax,
    # CARGO_BUILD_JOBS=1, debug info disabled, nice 19, and Nix max-jobs 1
    # and cores 2; do not run them alongside make test. When bumping, also update
    # `version`/`ZEROCLAW_BUILD_ID` in `zeroclawWithLandlock`, run
    # `nix flake update zeroclaw-src`, and rebase every `.nix/zeroclaw-*.patch`
    # (re-check that `allowed_roots_read_only` still reaches the policy and
    # that non-test `RiskProfileConfig` literals carry the field). If the
    # config `schema_version` moves, migrate `.zeroclaw/config.toml` with the
    # PATCHED binary (`zeroclaw config migrate` on a scratch copy), keep
    # `allowed_roots_read_only` and the keys rewritten by
    # `.nix/zeroclaw-private-config.py`, and rerun
    # `.nix/tests/zeroclaw-private-config.py` and
    # `.nix/tests/public-config-contract.py`. Re-check that the provider
    # `timeout_secs` in the template is still honored (0 is ignored upstream).
    # Verify with `nix build .#zeroclaw -L` and the patch-local cargo tests.
    zeroclaw-src = {
      url = "github:zeroclaw-labs/zeroclaw/v0.9.1";
      flake = false;
    };
    # Bump note: Ledgeur source. When bumping, refresh both the Cargo and pnpm
    # dependency hashes in `.nix/ledgeur-runtime.nix`, reapply the local patch,
    # and verify the native PT transcription + vLLM note path.
    ledgeur-src = {
      url = "github:maxbeech/ledgeur";
      flake = false;
    };
    # Bump note: sherpa-rs 0.6 is built with download-binaries disabled, so the
    # matching sherpa-onnx shared runtime is a locked flake input instead of a
    # network fetch during the Nix build. Review this together with Ledgeur's
    # sherpa-rs version when either side changes.
    sherpa-onnx-bin = {
      url = "https://github.com/k2-fsa/sherpa-onnx/releases/download/v1.12.9/sherpa-onnx-v1.12.9-linux-x64-shared.tar.bz2";
      flake = false;
    };
    alacritty-ligatures-src = {
      url = "github:ink-splatters/alacritty-ligatures/ligature";
      flake = false;
    };
    nixGL = {
      url = "git+https://github.com/nix-community/nixGL?ref=refs/pull/223/head";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    # Bump note: `mcp-remote` source. Used by
    # `.local/bin/atlassian-smoke-test oauth` as the OAuth bridge for the
    # Atlassian Rovo MCP integration. The upstream project does not publish
    # stable tags, so the rev is pinned to a commit hash. To bump:
    #   1) update this `url` to the new commit hash, and
    #   2) rerun `nix build .#mcp-remote-runtime`; the initial build will
    #      print the expected `pnpmDeps.hash`; commit it in
    #      `.nix/mcp-remote-runtime.nix` together with the rev bump so the
    #      source, the lockfile hash, and the build reference stay together.
    mcp-remote-src = {
      url = "github:punkpeye/mcp-remote/77bbcfcd7892d339c27b5a14818b63cb5c4d3293";
      flake = false;
    };
    # Desktop Commander Remote is pinned because it is a long-lived local
    # service, not an ephemeral npx invocation. Keep this rev aligned with the
    # package version in .nix/desktop-commander-runtime.nix.
    desktop-commander-src = {
      url = "github:wonderwhy-er/DesktopCommanderMCP/ea3ed35a7be9f2a3ea3e89185ff9bbb03fe5ab57";
      flake = false;
    };
    # Bump note: update the Firefox Bridge source, npm dependency hash, signed
    # XPI version/checksum and session adapter contract together.
    firefox-bridge-src = {
      url = "github:raychao-oao/firefox-bridge/v0.3.25";
      flake = false;
    };
  };

  outputs =
    { self, utils, ... }@inputs:
    utils.apply-systems
      {
        inherit inputs;
        systems = [ "x86_64-linux" ];
        overlays = [ inputs.herdr ];
        make-pkgs =
          system:
          import inputs.nixpkgs {
            inherit system;
            # Claude Code is a proprietary runtime selected explicitly for subscription authentication.
            config.allowUnfreePredicate = pkg: (pkg.pname or "") == "claude-code";
            #config.contentAddressedByDefault = true;
          };
      }
      (
        {
          pkgs,
          system,
          ...
        }@ctx:
        let
          nvidiaVersion = "610.57.04";
          nvidiaHash = "sha256-suk1xmuDuwDAyFe8jg7g/VLekoa0DJzB7sKafOfrEW0=";

          alacrittyDeps = {
            nativeBuildInputs = with pkgs; [
              cmake
              fontconfig
              freetype
              makeWrapper
              pkg-config
              python3
            ];
            buildInputs = with pkgs; [
              expat
              fontconfig
              freetype
              libGL
              libxkbcommon
              wayland
              libx11
              libxcb
              libxcursor
              libxi
              libxrandr
            ];
            runtimeLibs = with pkgs; [
              libglvnd
              libxkbcommon
              wayland
              libx11
              libxcursor
              libxi
              libxrandr
            ];
          };

          alacrittyWithLigatures = pkgs.callPackage ./.nix/alacritty-ligatures.nix {
            alacritty-ligatures-src = inputs.alacritty-ligatures-src;
            alacrittyDeps = alacrittyDeps;
          };

          nixGLPkgs = import inputs.nixGL {
            pkgs = import inputs.nixpkgs {
              inherit system;
              config.allowUnfree = true;
            };
            inherit nvidiaVersion nvidiaHash;
          };

          nixGLNvidiaDrv = nixGLPkgs.nixGLNvidia;

          alacrittyWithHostGL = pkgs.writeShellApplication {
            name = "alacritty";
            text = ''
              # Guardrail: check host NVIDIA driver version matches the pinned nixGL version
              if [[ -f /proc/modules ]]; then
                host_version=$(modinfo -F version nvidia 2>/dev/null || true)
                if [[ -z "$host_version" ]]; then
                  host_version=$(nvidia-smi --query-gpu=driver_version --format=csv,noheader 2>/dev/null || true)
                  host_version="''${host_version// /}"
                fi
                if [[ -z "$host_version" ]]; then
                  echo "[alacritty] WARNING: unable to detect NVIDIA driver version (modinfo and nvidia-smi both failed)."
                  echo "[alacritty] Proceeding anyway — if Alacritty crashes with a GLX error, check your NVIDIA driver."
                elif [[ "$host_version" != "${nvidiaVersion}" ]]; then
                  echo "[alacritty] ERROR: NVIDIA driver version mismatch!"
                  echo ""
                  echo "  Expected (pinned): ${nvidiaVersion}"
                  echo "  Detected (host):   $host_version"
                  echo ""
                  echo "Alacritty will likely crash with a cryptic GLX error."
                  echo "Fix one of:"
                  echo "  1. Upgrade your host driver to ${nvidiaVersion}:"
                  echo "     yay -S nvidia-open"
                  echo "  2. Pin nixGL to your current host driver version:"
                  echo "     nix store prefetch-file --hash-type sha256 --json \"https://us.download.nvidia.com/XFree86/Linux-x86_64/$host_version/NVIDIA-Linux-x86_64-$host_version.run\""
                  echo ""
                  echo "After changing either side, rebuild the dotfiles profile from your home checkout."
                  exit 1
                fi
              fi

              exec "${nixGLNvidiaDrv}/bin/nixGLNvidia-${nvidiaVersion}" "${alacrittyWithLigatures}/bin/alacritty" "$@"
            '';
          };
          opencodeUpstream = inputs.opencode-upstream.packages.${system}.opencode;
          opencodeNative =
            (opencodeUpstream.override {
              # Bump note: v2.7.0 matches upstream nix/hashes.json nodeModules
              # (x86_64-linux; v2.4.4 needed a local recompute). Recompute with a fake
              # hash and the upstream nixpkgs/Bun pin when upgrading; do not reuse
              # this hash for a different source or architecture.
              node_modules = opencodeUpstream.node_modules.override {
                hash = "sha256-9CszY6RA5YdjsyziL94ul8xabGUEaS/1MNjHub4s2pQ=";
              };
            }).overrideAttrs
              (old: {
                patches = (old.patches or [ ]) ++ [
                  ./.nix/opencode-explicit-tool-inventory.patch
                  ./.nix/opencode-run-catalog-readiness.patch
                  ./.nix/opencode-local-provider-policy.patch
                  # Bump note: recheck compaction request policy and portable
                  # reasoning lowering on OpenCode upgrades, then rerun the
                  # session-compaction and configuration normalization tests.
                  ./.nix/opencode-compaction-disable-reasoning.patch
                  # Bump note: recheck the bounded output-length retry and its
                  # accounting tests against upstream compaction on upgrades.
                  ./.nix/opencode-compaction-output-retry.patch
                  # Bump note: upstream PR #69553 commit 51616d5c only (lets
                  # `opencode acp` reuse the background service instead of a
                  # private server per client); drop once #69553 is merged.
                  ./.nix/opencode-acp-background-service.patch
                ];
                # Bump note: the native discovery regression exercises the
                # pinned Effect policy/refresh implementation, with loopback
                # fixtures only, before building the production executable.
                postConfigure = (old.postConfigure or "") + ''
                  (cd packages/core; bun test test/plugin/provider-vllm.test.ts --test-name-pattern 'provider.use policy')
                  (cd packages/core; bun test test/session-compaction.test.ts test/config/normalization.test.ts)
                '';
              });
          opencodePackage = opencodeNative;
          opencodeWithCodexAuth = pkgs.callPackage ./.nix/opencode-with-codex-auth.nix {
            inherit opencodePackage;
          };
          opencodeCodexAuthTools = pkgs.callPackage ./.nix/opencode-codex-auth-tools.nix { };
          opencodeChatgptWebRuntime = pkgs.callPackage ./.nix/opencode-chatgpt-web-runtime.nix {
            inherit (inputs) opencode-chatgpt-web-src opencode-chatgpt-web-release;
          };
          opencodeChatgptWebLauncher = pkgs.callPackage ./.nix/opencode-chatgpt-web-launcher-runtime.nix {
            inherit (inputs) opencode-chatgpt-web-src opencode-chatgpt-web-launcher-src;
            inherit opencodeChatgptWebRuntime;
          };
          opencodeChatgptWebIsolation =
            pkgs.callPackage ./.nix/opencode-chatgpt-web-isolation-runtime.nix
              { };
          zeroclawWithLandlock = pkgs.rustPlatform.buildRustPackage {
            pname = "zeroclaw";
            version = "0.9.1";
            src = inputs.zeroclaw-src;
            # Rebase the local Landlock read-only roots, typed context-overflow,
            # Nix approval and Discord dedupe patches whenever the pinned
            # upstream version changes (see the zeroclaw-src bump note).
            patches = [
              ./.nix/zeroclaw-readonly-roots.patch
              ./.nix/zeroclaw-context-overflow.patch
              # Keep safe Nix builds automatic, but elevate Nix/Git effects.
              ./.nix/zeroclaw-nix-approvals.patch
              # At-most-once Discord MESSAGE_CREATE handling across Gateway replays.
              ./.nix/zeroclaw-discord-dedupe.patch
              # OpenCode over ACP as a model provider, its permission requests
              # forwarded to ZeroClaw approvals, the opencode_sessions tool and
              # the loopback /api/notify route. Local; drop once upstream ships
              # an equivalent (see the header of the patch).
              ./.nix/zeroclaw-opencode-acp.patch
              # The CLI uses a separate turn loop; inject the same native wake.
              ./.nix/zeroclaw-cli-session-context.patch
            ];
            cargoDeps = pkgs.rustPlatform.importCargoLock {
              lockFile = "${inputs.zeroclaw-src}/Cargo.lock";
            };
            cargoBuildFlags = [
              "-p"
              "zeroclaw"
              "--no-default-features"
              "--features"
              "agent-runtime,channel-discord,channel-webhook,gateway,sandbox-landlock"
            ];
            buildInputs = [ pkgs.stdenv.cc.cc ];
            # Reported by `zeroclaw --version`; keep in sync with the tag.
            ZEROCLAW_BUILD_ID = "v0.9.1";
            doCheck = false;
          };
          backupTools = pkgs.callPackage ./.nix/backup-tools.nix { };
          vllmRuntime = pkgs.callPackage ./.nix/vllm-runtime.nix {
            # Bump note: vLLM runtime label (version + CUDA variant). Coupled bumps: see `.nix/vllm-runtime.nix`.
            version = "0.24.0-cu130";
          };
          ledgeurRuntime = pkgs.callPackage ./.nix/ledgeur-runtime.nix {
            ledgeur-src = inputs.ledgeur-src;
            sherpa-onnx-bin = inputs.sherpa-onnx-bin;
          };
          mcpRemoteRuntime = pkgs.callPackage ./.nix/mcp-remote-runtime.nix {
            # Bump note: `mcp-remote` runtime. Coupled bumps: see
            # `.nix/mcp-remote-runtime.nix`. The source rev and
            # `pnpmDeps.hash` in that derivation must move together.
            mcp-remote-src = inputs.mcp-remote-src;
          };
          desktopCommanderRuntime = pkgs.callPackage ./.nix/desktop-commander-runtime.nix {
            desktop-commander-src = inputs.desktop-commander-src;
          };
          desktopCommanderMcpRuntime = pkgs.callPackage ./.nix/desktop-commander-mcp-runtime.nix {
            inherit desktopCommanderRuntime;
          };
          opencodeDesktopRuntime = pkgs.callPackage ./.nix/opencode-desktop-runtime.nix { };
          firefoxBridgeRuntime = pkgs.callPackage ./.nix/firefox-bridge-runtime.nix {
            firefox-bridge-src = inputs.firefox-bridge-src;
          };
          nixProfile = pkgs.writeText "nix-profile" ''
            export NIX_PATH="nixpkgs=flake:${inputs.nixpkgs}"
          '';
          profileCommonPaths =
            with pkgs;
            with ctx;
            [
              (pkgs.runCommand "profile" { } ''
                mkdir -p $out/etc/profile.d
                cp ${nixProfile} $out/etc/profile.d/nix.sh
              '')
              # GCE CPU-only: keep the NVIDIA wrapper defined above, but do not evaluate it in the default profile.
              alacrittyWithLigatures
              direnv
              nixos-rebuild
              nix-output-monitor
              nix-fast-build
              flake-edit
              uv
              gh
              gitleaks
              # Authentication helper only: Codex CLI refreshes ChatGPT OAuth,
              # which opencode-with-codex-auth imports when newer. Not a coding agent.
              codex
              claude-code
              opencodeWithCodexAuth
              (pkgs.writeShellScriptBin "vast-emergency" ''
                exec ${pkgs.python3}/bin/python3 ${./.local/bin/vast-emergency} "$@"
              '')
              opencodeCodexAuthTools
              opencodeChatgptWebRuntime
              opencodeChatgptWebLauncher
              opencodeChatgptWebIsolation
              backupTools.packScript
              backupTools.testScript
              kolu
              herdr
              ledgeurRuntime
              mcpRemoteRuntime
              firefoxBridgeRuntime
              desktopCommanderRuntime
              desktopCommanderMcpRuntime
              opencodeDesktopRuntime
              zeroclawWithLandlock
            ];
          treefmtEval = inputs.treefmt-nix.lib.evalModule pkgs {
            projectRootFile = "flake.nix";

            programs.nixfmt.enable = true;
            programs.ormolu.enable = true;
            programs.prettier.enable = true;
            programs.shfmt.enable = true;
            programs.taplo.enable = true;

            # This tracked JSON is intentionally updated by llm-config and
            # opencode-model-policy at runtime. JSON serialization can differ
            # from Prettier while remaining semantically valid, so do not
            # gate commits on incidental runtime formatting drift. Dedicated
            # opencode-mcp-atlassian-config and vllm-opencode-contract checks
            # continue to validate its structure and effective model policy.
            settings.formatter.prettier.excludes = [
              ".github/workflows/dependency-monitor.yml"
              ".config/opencode/opencode.json"
            ];

            settings.formatter.shfmt.includes = [
              "*.sh"
              ".bash_profile"
              ".bashrc"
              ".profile"
              ".local/bin/atlassian-smoke-test"
              ".local/bin/bench-vllm"
              ".local/bin/cleanup"
              ".local/bin/home-cleanup"
              ".local/bin/home-cleanup-post"
              ".local/bin/pacman-clean"
              ".local/bin/pacman-paccache"
              ".local/bin/pacman-pacreport"
              ".local/bin/pacman-report"
            ];

            settings.formatter.taplo.includes = [
              "*.toml"
              ".*.toml"
            ];
          };
          gitleaksDefaultConfig = pkgs.writeText "gitleaks-default.toml" ''
            [extend]
            useDefault = true
          '';
          gitleaksEmptyIgnore = pkgs.writeText "gitleaks-empty.ignore" "";
          pre-commit-check = inputs.git-hooks.lib.${system}.run {
            src = ./.;
            hooks.flake-follows.enable = true;
            hooks.treefmt = {
              enable = true;
              package = treefmtEval.config.build.wrapper;
            };
            hooks.gitleaks = {
              enable = true;
              name = "Gitleaks staged secrets";
              entry = "${pkgs.gitleaks}/bin/gitleaks git --pre-commit --staged --redact=100 --no-banner --log-level=warn --ignore-gitleaks-allow --config ${gitleaksDefaultConfig} --gitleaks-ignore-path ${gitleaksEmptyIgnore}";
              pass_filenames = false;
              always_run = true;
              require_serial = true;
              before = [ "make-test" ];
            };
            # Every human commit must run make test (all deterministic checks).
            # Live network smokes are opt-in and must not stall Git commits.
            # The nix flake check sandbox avoids recursive invocation.
            hooks.make-test = {
              enable = true;
              name = "Mandatory make test";
              entry = "bash .local/bin/git-hook-make-test";
              pass_filenames = false;
              always_run = true;
              require_serial = true;
              after = [
                "treefmt"
                "flake-follows"
              ];
            };
          };
        in
        {
          formatter = treefmtEval.config.build.wrapper;
          checks = {
            firefox-bridge-session =
              pkgs.runCommand "firefox-bridge-session"
                {
                  nativeBuildInputs = [ pkgs.nodejs ];
                }
                ''
                  node --test ${./.}/.nix/tests/firefox-bridge-session.test.mjs
                  touch "$out"
                '';

            # Guard against reintroducing the OpenCode 2.2.5 MCP first-step race.
            opencode-mcp-version = pkgs.runCommand "opencode-mcp-version" { } ''
              # The OpenCode binary initializes its user log directory even
              # for --version; redirect it into the writable Nix build tree.
              export HOME="$TMPDIR"
              export XDG_DATA_HOME="$TMPDIR/opencode-data"
              export XDG_CONFIG_HOME="$TMPDIR/opencode-config"
              actual="$(${opencodePackage}/bin/opencode --version)"
              if [ "$actual" != "opencode v2.7.0+0bca64a" ]; then
                echo "Unexpected pinned OpenCode version: $actual" >&2
                exit 1
              fi
              touch "$out"
            '';
            formatting = treefmtEval.config.build.check self;
            pre-commit-check = pre-commit-check;
            private-runtime-config =
              pkgs.runCommand "private-runtime-config"
                {
                  nativeBuildInputs = [
                    pkgs.python3
                    pkgs.bash
                  ];
                }
                ''
                  python3 -B ${./.}/.nix/tests/zeroclaw-private-config.py
                  python3 -B ${./.}/.nix/tests/public-config-contract.py
                  touch $out
                '';
            # ZeroClaw MCP servers: auto_approve matches the real tools, and the
            # read-only OpenCode sessions MCP works against a fake CLI.
            zeroclaw-mcp =
              pkgs.runCommand "zeroclaw-mcp"
                {
                  nativeBuildInputs = [ pkgs.python3 ];
                }
                ''
                  python3 -B ${./.}/.nix/tests/zeroclaw-mcp-contract.py
                  python3 -B ${./.}/.local/lib/opencode-sessions-mcp/test_server.py
                  touch $out
                '';
            solo098-preflight-contract =
              pkgs.runCommand "solo098-preflight-contract"
                {
                  nativeBuildInputs = [
                    pkgs.bash
                    pkgs.python3
                    pkgs.gnupg
                    pkgs.gawk
                    pkgs.gnumake
                  ];
                }
                ''
                  bash ${./.nix/tests/solo098-make-profile-test.sh} ${./.}
                  bash ${./.nix/tests/locale-contract.sh} ${./.}
                  bash ${./.nix/tests/terminal-fallback-test.sh} ${./.}
                  python3 -B ${./.nix/tests/firefox-chatqueue-contract.py} ${./.}
                  bash -n ${./.nix/firefox/setup.sh}
                  bash -n ${./.nix/configure-locale-arch.sh}
                  bash -n ${./.nix/servidor-hj-mesmo/preflight.sh}
                  bash -n ${./.nix/servidor-hj-mesmo/provision-gce.sh}
                  bash -n ${./.nix/servidor-hj-mesmo/guest-bootstrap.sh}
                  bash -n ${./.nix/servidor-hj-mesmo/host-packages.sh}
                  bash -n ${./.nix/servidor-hj-mesmo/enpass-x11/PKGBUILD}
                  bash -n ${./.nix/servidor-hj-mesmo/xrdp-session.sh}
                  export GNUPGHOME="$TMPDIR/gnupg"
                  mkdir -m 0700 "$GNUPGHOME"
                  fp="$(gpg --show-keys --with-colons ${./.nix/servidor-hj-mesmo/arch-boxes-key.asc} 2>/dev/null | awk -F: '$1=="fpr" {print $10; exit}')"
                  test "$fp" = "1B9A16984A4E8CB448712D2AE0B78BF4326C6F8F"
                  touch $out
                '';
            desktop-commander-mcp-contract =
              pkgs.runCommand "desktop-commander-mcp-contract"
                {
                  nativeBuildInputs = [
                    pkgs.python3
                    pkgs.bash
                  ];
                }
                ''
                  python3 ${./.nix/tests/desktop-commander-mcp-contract.py} ${./.}/.nix/desktop-commander-mcp.py ${./.}
                  python3 ${./.nix/tests/desktop-commander-mcp-cloudflare-contract.py} ${./.}/.nix/desktop-commander-mcp-cloudflare.py
                  touch $out
                '';
            opencode-desktop-x11-contract = opencodeDesktopRuntime.x11Contract;
            opencode-desktop-contract =
              pkgs.runCommand "opencode-desktop-contract" { nativeBuildInputs = [ pkgs.python3 ]; }
                ''
                  python3 -B ${./.nix/tests/opencode-desktop-contract.py} ${./.nix/opencode-desktop.py} ${./.config/opencode/opencode.json}
                  touch "$out"
                '';
            # Offline contract for the private GPT Web Instant launcher service.
            opencode-chatgpt-web-launcher-contract =
              pkgs.runCommand "opencode-chatgpt-web-launcher-contract"
                {
                  nativeBuildInputs = [ pkgs.python3 ];
                  script = ./.local/bin/opencode-chatgpt-web-private-launcher;
                  unit = ./.config/systemd/user/opencode-chatgpt-web-launcher.service;
                }
                ''
                  python3 -B -c 'import ast,sys; ast.parse(open(sys.argv[1]).read())' "$script"
                  grep -Fqx 'ExecStart=%h/.local/bin/opencode-chatgpt-web-private-launcher' "$unit"
                  grep -Fqx 'KillMode=mixed' "$unit"
                  grep -Fq 'LANG="en_US.UTF-8", LC_ALL="en_US.UTF-8"' "$script"
                  # Headless route: the policy gate must require bridge auto-approval.
                  grep -Fq 'c["autoApproveToolCalls"] is True' "$script"
                  ! grep -Fq 'c["autoApproveToolCalls"] is False' "$script"
                  for tool in x0vncserver vncpasswd vncviewer xprop Xvfb; do
                    test -x ${opencodeChatgptWebIsolation}/libexec/opencode-chatgpt-web-isolation/bin/$tool
                  done
                  test -f ${opencodeChatgptWebIsolation}/share/opencode-chatgpt-web-isolation/fonts.conf
                  ! grep -Eq 'nix (build|develop)|nix-build' "$script"
                  touch "$out"
                '';
            # Offline contract for the actual pre-commit gate. It tests
            # inherited GNU Make dry-run flags and verifies that failed
            # make commands stop Git commits rather than passing silently.
            git-hook-make-test-contract =
              pkgs.runCommand "git-hook-make-test-contract"
                {
                  nativeBuildInputs = [
                    pkgs.python3
                    pkgs.git
                    pkgs.bash
                    pkgs.gnumake
                  ];
                  hook = ./.local/bin/git-hook-make-test;
                  checker = ./.local/bin/git-hook-make-test-selftest;
                }
                ''
                  python3 "$checker" "$hook"
                  touch $out
                '';
            # Offline contract for the native multi-ref pre-push safety gate.
            git-hook-fusion-history-contract =
              pkgs.runCommand "git-hook-fusion-history-contract"
                {
                  nativeBuildInputs = [
                    pkgs.python3
                    pkgs.git
                    pkgs.bash
                  ];
                  hook = ./.local/bin/git-hook-fusion-history-pre-push;
                  installer = ./.local/bin/git-hook-fusion-history-install;
                  checker = ./.local/bin/git-hook-fusion-history-pre-push-selftest;
                }
                ''
                  python3 "$checker" "$hook" "$installer"
                  touch $out
                '';
            archive-pack-test =
              pkgs.runCommand "archive-pack-test" { nativeBuildInputs = [ backupTools.testScript ]; }
                ''
                  archive-pack-test
                  touch $out
                '';
            # Pure offline contract: every Bitbucket MCP tool is validated and
            # exercised against a mocked HTTP layer; no network or credentials.
            bitbucket-mcp-contract =
              pkgs.runCommand "bitbucket-mcp-contract"
                {
                  nativeBuildInputs = [ pkgs.python3 ];
                  bridge = ./.local/bin/bitbucket-mcp;
                  unitTest = ./.nix/tests/bitbucket-mcp-test.py;
                  smokeProbe = ./.local/bin/bitbucket-mcp-smoke-test;
                  agentProbe = ./.local/bin/coding-agents-smoke-test;
                }
                ''
                  python3 "$bridge" --selftest
                  python3 -B "$unitTest" "$bridge"
                  python3 "$smokeProbe" --selftest
                  python3 "$agentProbe" --selftest
                  touch $out
                '';
            # Offline contract of the stale-service-credential smoke.
            opencode-service-env-smoke-contract =
              pkgs.runCommand "opencode-service-env-smoke-contract"
                {
                  nativeBuildInputs = [ pkgs.python3 ];
                  probe = ./.local/bin/opencode-service-env-smoke-test;
                }
                ''
                  python3 "$probe" --selftest
                  touch $out
                '';
            # Pure contract for the single Atlassian token-authenticated MCP:
            # credentials are generated from local profile values at runtime;
            # tracked config may contain only the exact env reference, never
            # a literal authorization value or another credential source.
            opencode-mcp-atlassian-config =
              pkgs.runCommand "opencode-mcp-atlassian-config"
                {
                  nativeBuildInputs = [ pkgs.python3 ];
                  src = ./.config/opencode/opencode.json;
                  policyTest = ./.nix/tests/mcp-permission-policy-test.py;
                  policySkill = ./.agents/skills/atlassian-write-human-guidance/SKILL.md;
                  readProbe = ./.local/bin/atlassian-confluence-preflight;
                }
                ''
                  python3 - "$src" <<'PY'
                  import json
                  import sys

                  path = sys.argv[1]
                  with open(path) as f:
                      data = json.load(f)
                  mcp = data.get("mcp") or {}
                  atlassian = mcp.get("atlassian") or {}
                  expected_atlassian = {
                      "type": "remote",
                      "url": "https://mcp.atlassian.com/v2/mcp",
                      "oauth": False,
                      "headers": {
                          "Authorization": "Basic {env:ATLASSIAN_MCP_BASIC_AUTH}"
                      },
                      "enabled": True,
                  }
                  if atlassian != expected_atlassian:
                      sys.exit(
                          "FAIL: mcp.atlassian must use the token-authenticated "
                          "endpoint with only the fixed environment reference"
                      )
                  if "atlassian_token" in mcp:
                      sys.exit("FAIL: duplicate atlassian_token MCP is not allowed")
                  if "bitbucket_read" in mcp:
                      sys.exit("FAIL: retired bitbucket_read MCP must not be configured")
                  bb = mcp.get("bitbucket") or {}
                  if bb.get("type") != "local" or not bb.get("enabled", False):
                      sys.exit("FAIL: bitbucket local MCP must be enabled")
                  expected_command = ["sh", "-c", 'exec "$HOME/.local/bin/bitbucket-mcp"']
                  if bb.get("command") != expected_command:
                      sys.exit("FAIL: bitbucket MCP command differs from tracked bridge")
                  if bb.get("environment") or bb.get("headers"):
                      sys.exit("FAIL: bitbucket MCP must inherit runtime credentials, not store secrets")
                  permission = data.get("permission") or {}
                  for tool in ("mergePullRequest", "declinePullRequest", "stopPipeline"):
                      if permission.get("bitbucket_" + tool) != "ask":
                          sys.exit(f"FAIL: irreversible bitbucket_{tool} must require confirmation (ask)")
                  print("opencode-mcp-atlassian-config: token via environment + Bitbucket irreversible tools ask; no inline secrets")
                  PY
                  python3 -B "$policyTest" "$src" "$policySkill" "$readProbe"
                  touch $out
                '';
            # Static verification that the vllm/opencode model-defaults
            # contract is durable across renames. Two checks:
            #   (a) vllm-patch-model-defaults must update the opencode
            #       top-level `model` to `vllm/<served-model-name>` so
            #       that `llm-config` alone is enough to switch the
            #       default agent model after a target change.
            #   (b) Every SERVED_MODEL_NAME declared in
            #       `.config/vllm/*.env` must exist as a key in
            #       `provider.vllm.models` in
            #       `.config/opencode/opencode.json`. Otherwise
            #       `llm-config` cannot keep opencode in sync with
            #       the active vLLM target.
            opencode-instant-policy-contract =
              pkgs.runCommand "opencode-instant-policy-contract" { nativeBuildInputs = [ pkgs.python3 ]; }
                ''
                  python3 -B ${./.nix/tests/opencode-instant-policy.py} ${./.local/bin/opencode-model-policy} ${./.config/opencode/opencode.json}
                  touch "$out"
                '';
            vllm-opencode-contract =
              pkgs.runCommand "vllm-opencode-contract"
                {
                  nativeBuildInputs = [ pkgs.python3 ];
                  patcher = ./.local/bin/vllm-patch-model-defaults;
                  modelPolicy = ./.local/bin/opencode-model-policy;
                  opencodeConfig = ./.config/opencode/opencode.json;
                  vllmConfigs = ./.config/vllm;
                }
                ''
                  python3 - "$patcher" "$opencodeConfig" "$vllmConfigs" "$modelPolicy" <<'PY'
                  import json
                  import re
                  import sys
                  from pathlib import Path

                  patcher_path = sys.argv[1]
                  opencode_path = sys.argv[2]
                  vllm_dir = Path(sys.argv[3])

                  # (a) Preserve the actual delegated policy, not the obsolete
                  # pre-policy string assignment to vllm/<served_model_name>.
                  patcher_src = Path(patcher_path).read_text(encoding="utf-8")
                  policy_path = Path(sys.argv[4])
                  policy_src = policy_path.read_text(encoding="utf-8")
                  if not all(
                      fragment in patcher_src
                      for fragment in ("opencode-model-policy", "--mode keep", "--local-key")
                  ):
                      sys.exit("FAIL: vLLM patcher must delegate to opencode-model-policy --mode keep")
                  if 'data["model"] = primary' not in policy_src:
                      sys.exit("FAIL: model policy no longer updates the OpenCode primary model")

                  # Exercise the policy itself using isolated copies, never $HOME.
                  import runpy
                  import shutil
                  import subprocess
                  import tempfile

                  constants = runpy.run_path(str(policy_path))
                  gpt_model = constants["GPT_MODEL"]
                  economy_model = constants["GPT_ECONOMY_MODEL"]
                  available = []
                  for candidate in vllm_dir.glob("*.env"):
                      for row in candidate.read_text(encoding="utf-8").splitlines():
                          if row.startswith("SERVED_MODEL_NAME="):
                              available.append((candidate.stem, row.split("=", 1)[1].strip().strip('"').strip("'")))
                              break
                  if not available:
                      sys.exit("FAIL: no local model environment with SERVED_MODEL_NAME")
                  local_key, local_id = sorted(available)[0]
                  with tempfile.TemporaryDirectory(prefix="opencode-policy-test-") as work:
                      for mode in ("local", "gpt", "full-gpt"):
                          config_dir = Path(work) / mode
                          config_dir.mkdir()
                          isolated = config_dir / "opencode.json"
                          shutil.copyfile(opencode_path, isolated)
                          command = [
                              sys.executable,
                              str(policy_path),
                              "--mode", mode,
                              "--local-key", local_key,
                              "--config-path", str(isolated),
                              "--env-directory", str(vllm_dir),
                          ]
                          result = subprocess.run(command, capture_output=True, text=True)
                          if result.returncode:
                              sys.exit(f"FAIL: model policy {mode}: {result.stderr.strip()}")
                          actual = json.loads(isolated.read_text(encoding="utf-8"))
                          primary = f"vllm/{local_id}" if mode == "local" else gpt_model
                          subagent = economy_model if mode == "full-gpt" else f"vllm/{local_id}"
                          if actual.get("model") != primary or actual.get("small_model") != subagent:
                              sys.exit(f"FAIL: model policy {mode}: unexpected primary/small model")
                          agents = actual.get("agent") or {}
                          for name in ("build", "plan"):
                              if agents.get(name, {}).get("model") != primary:
                                  sys.exit(f"FAIL: {mode}: primary agent {name} model differs")
                          for name in ("general", "explore", "summary", "title"):
                              if agents.get(name, {}).get("model") != subagent:
                                  sys.exit(f"FAIL: {mode}: subagent {name} model differs")
                          command[command.index(mode)] = "keep"
                          result = subprocess.run(command, capture_output=True, text=True)
                          if result.returncode:
                              sys.exit(f"FAIL: model policy keep ({mode}): {result.stderr.strip()}")
                          kept = json.loads(isolated.read_text(encoding="utf-8"))
                          if kept.get("model") != primary or kept.get("small_model") != subagent:
                              sys.exit(f"FAIL: model policy keep unexpectedly changed mode {mode}")

                  # (b) Every tracked .env SERVED_MODEL_NAME must exist in
                  #     provider.vllm.models.
                  with open(opencode_path, encoding="utf-8") as f:
                      opencode = json.load(f)
                  if not isinstance(opencode, dict):
                      sys.exit(f"FAIL: {opencode_path} must contain a JSON object")
                  models = (
                      opencode.get("provider", {})
                      .get("vllm", {})
                      .get("models", {})
                  )
                  if not isinstance(models, dict):
                      sys.exit(
                          f"FAIL: {opencode_path}: provider.vllm.models must be a JSON object"
                      )

                  env_files = sorted(
                      p for p in vllm_dir.glob("*.env") if p.is_file()
                  )
                  if not env_files:
                      sys.exit(f"FAIL: no tracked *.env files under {vllm_dir}")

                  missing = []
                  warned = []
                  for env_file in env_files:
                      served = None
                      for raw in env_file.read_text(encoding="utf-8").splitlines():
                          line = raw.strip()
                          if not line or line.startswith("#"):
                              continue
                          key, sep, value = line.partition("=")
                          if not sep:
                              continue
                          if key.strip() == "SERVED_MODEL_NAME":
                              served = (
                                  value.strip().strip('"').strip("'")
                              )
                              break
                      if not served:
                          warned.append(env_file.name)
                          continue
                      if served not in models:
                          missing.append(
                              f"{env_file.name}: SERVED_MODEL_NAME={served} "
                              f"not in provider.vllm.models"
                          )
                  for name in warned:
                      print(
                          f"vllm-opencode-contract: WARN: {name} has no SERVED_MODEL_NAME"
                      )
                  if missing:
                      for line in missing:
                          print(f"FAIL: {line}")
                      sys.exit(
                          f"FAIL: {len(missing)} env file(s) have SERVED_MODEL_NAME "
                          f"absent from provider.vllm.models"
                      )
                  print(
                      f"vllm-opencode-contract: patcher=updates_top_level_model "
                      f"env_files={len(env_files)} all_served_models_present=true"
                  )
                  PY
                  touch $out
                '';
          };

          devShells.default = pkgs.mkShell {
            # git-hooks.nix installs pre-commit. The native pre-push gate must
            # be installed afterwards, because pre-commit scans only one pushed ref.
            shellHook = ''
              ${pre-commit-check.shellHook}
              bash .local/bin/git-hook-fusion-history-install
            '';
            buildInputs = pre-commit-check.enabledPackages ++ [
              # Smoke E2E must use the same pinned OpenCode as the profile,
              # even before updating the installed user environment.
              opencodeWithCodexAuth
              treefmtEval.config.build.wrapper
              desktopCommanderMcpRuntime
              opencodeDesktopRuntime
              pkgs.python3
              # Bump note: Gitleaks follows locked nixpkgs. Review CLI/report-schema
              # changes against the git-privacy-audit wrapper, run its smoke tests,
              # and verify a controlled redacted scan after a nixpkgs update.
              pkgs.gitleaks
            ];
          };

          packages.opencode-with-codex-auth = opencodeWithCodexAuth;
          # Unwrapped source-built package for isolated runtime tests.
          # The main profile and dev shell use the same package with OAuth import.
          packages.opencode-native = opencodeNative;
          packages.opencode-chatgpt-web-runtime = opencodeChatgptWebRuntime;
          packages.opencode-chatgpt-web-launcher-runtime = opencodeChatgptWebLauncher;
          packages.opencode-chatgpt-web-isolation-runtime = opencodeChatgptWebIsolation;
          packages.default = pkgs.buildEnv {
            name = "klarkc-dotfiles_profile";
            paths = profileCommonPaths ++ [ vllmRuntime ];
          };
          # No GPU in GCE: use the complete shared profile minus CUDA/vLLM.
          # This leaves the default workstation profile and its features intact.
          packages.solo098-gce = pkgs.buildEnv {
            name = "klarkc-dotfiles_gce_profile";
            paths = profileCommonPaths;
          };

          packages.alacritty = alacrittyWithLigatures;
          packages.archive-pack = backupTools.packScript;
          packages.archive-pack-test = backupTools.testScript;
          packages.ledgeur-runtime = ledgeurRuntime;
          packages.vllm-runtime = vllmRuntime;
          packages.mcp-remote-runtime = mcpRemoteRuntime;
          packages.firefox-bridge-runtime = firefoxBridgeRuntime;
          packages.desktop-commander-runtime = desktopCommanderRuntime;
          packages.desktop-commander-mcp-runtime = desktopCommanderMcpRuntime;
          packages.opencode-desktop-runtime = opencodeDesktopRuntime;
          packages.zeroclaw = zeroclawWithLandlock;
        }
      );
}
