ICONS=.icons

# One unprivileged Makefile for workstation and CPU-only GCE/XRDP.
# System preparation happens before make; user setup targets remain enabled.
GCE ?= 0
SKIP_NIX_PROFILE ?= 0
ifeq ($(GCE),1)
NIX_PROFILE_MODE := gce
else ifeq ($(GCE),0)
NIX_PROFILE_MODE := default
else
$(error GCE must be 0 or 1)
endif
ifneq ($(filter 0 1,$(SKIP_NIX_PROFILE)),$(SKIP_NIX_PROFILE))
$(error SKIP_NIX_PROFILE must be 0 or 1)
endif

.PHONY: all
all: host.Verify nix.Profile optmem.PrototypeMemoInstall xmonad.Config vim.PluginInstall tmux.TpmInstall .themes/Nordic $(ICONS)/Papirus git.Config npm.Config firefox.Default firefox.ChatQueueInstall

# Read-only bootstrap prerequisite for isolated OptMem tests. This downloads a
# digest-locked upstream script but never activates OptMem or writes a memory.
.PHONY: optmem.PrototypeMemoInstall
optmem.PrototypeMemoInstall:
	@bash .nix/optmem-memo-install.sh

# Rootless desktop configuration. ChatQueue installation is an opt-in Firefox
# confirmation; the signed upstream package is never repacked in this repo.
.PHONY: firefox.Default firefox.ChatQueueInstall firefox.ChatQueueImport
firefox.Default:
	@bash .nix/firefox/setup.sh default

firefox.ChatQueueInstall:
	@bash .nix/firefox/setup.sh chatqueue

# One-time interactive consent; do not run on every `make all`.
firefox.ChatQueueImport:
	@bash .nix/firefox/setup.sh import

# Privileged Arch host setup must run before make, never as a make recipe:
#   sudo bash .nix/configure-locale-arch.sh
# On GCE also run sudo bash .nix/servidor-hj-mesmo/host-packages.sh
.PHONY: host.Verify
host.Verify:
	@bash .nix/configure-locale-arch.sh --check || { \
		echo 'Host locale missing: sudo bash .nix/configure-locale-arch.sh before make' >&2; \
		exit 1; \
	}
ifeq ($(GCE),1)
	@bash .nix/servidor-hj-mesmo/host-packages.sh --check || { \
		echo 'GCE packages missing: sudo bash .nix/servidor-hj-mesmo/host-packages.sh before make' >&2; \
		exit 1; \
	}
endif

.themes/Nordic: host.Verify
	mkdir -p .themes
	curl -L -s https://github.com/EliverLara/Nordic/releases/latest/download/Nordic.tar.xz | tar -xJC .themes
	gsettings set org.gnome.desktop.interface gtk-theme "Nordic"
	gsettings set org.gnome.desktop.wm.preferences theme "Nordic"
	xfconf-query -c xsettings -p /Net/ThemeName -s "Nordic" --create --type string

.PHONY: .themes/Nordic/clean
.themes/Nordic/clean:
	gsettings set org.gnome.desktop.interface gtk-theme "Adwaita"
	gsettings set org.gnome.desktop.wm.preferences theme "Adwaita"
	xfconf-query -c xsettings -p /Net/ThemeName -s "Default"
	rm -Rf .themes/Nordic

$(ICONS)/Papirus: host.Verify
	curl -L -s https://git.io/papirus-icon-theme-install | DESTDIR=$(ICONS) sh
	-mkdir .papirus-nord
	curl -L -s https://github.com/Adapta-Projects/Papirus-Nord/releases/latest/download/Papirus-Nord.tar.xz | tar -xJC .papirus-nord
	cd .papirus-nord && (yes "N" | ./install) && (./papirus-folders -C polarnight1 --theme Papirus-Dark)
	-rm -r .papirus-nord
	gsettings set org.gnome.desktop.interface icon-theme "Papirus-Dark"
	xfconf-query -c xsettings -p /Net/IconThemeName -s Papirus-Dark --create --type string

.PHONY: $(ICONS)/Papirus/clean
$(ICONS)/Papirus/clean:
	curl -L -s https://git.io/papirus-icon-theme-install | DESTDIR=$(ICONS) uninstall=true sh
	xfconf-query -c xsettings -p /Net/IconThemeName -s Adwaita

# 	gtk-update-icon-cache

.local/bin/dir_colors:
	curl -L -s https://github.com/arcticicestudio/nord-dircolors/releases/latest/download/dir_colors --output $@
	chmod +x $@

.vim/autoload/plug.vim:
	curl -fLo .vim/autoload/plug.vim --create-dirs https://raw.githubusercontent.com/junegunn/vim-plug/master/plug.vim

.tmux/plugins/tpm:
	git clone https://github.com/tmux-plugins/tpm .tmux/plugins/tpm

.PHONY: tmux.TpmInstall
tmux.TpmInstall: .tmux/plugins/tpm host.Verify
	bash .nix/install-tmux-plugins.sh

.PHONY: vim.PluginInstall
vim.PluginInstall: .vim/autoload/plug.vim host.Verify
	vim -c 'PlugInstall --sync' -c 'qa!'

.PHONY: git.Config
git.Config:
	git config --global mergetool.fugitive.cmd 'vim -f -c "Gdiffsplit!" "$$$\MERGED"'
	git config --global merge.tool fugitive
	git config --global mergetool.keepBackup false
	git config --global init.defaultBranch main

.PHONY: npm.Config
npm.Config: host.Verify
	npm config set prefix "${HOME}/.npm-packages"

.PHONY: xmonad.Config
xmonad.Config: .local/bin/xmonad-session

# Optional Lemurs registration belongs to the separate privileged stage:
#   sudo install -Dm755 .local/bin/xmonad-session /etc/lemurs/wms/xmonad

.PHONY: nix.Profile
nix.Profile:
ifeq ($(SKIP_NIX_PROFILE),1)
	@echo 'nix.Profile: skipped (existing profile preserved)'
else
	@bash .nix/profile-ensure.sh "$(NIX_PROFILE_MODE)"
endif

# `make test` is the mandatory Git-hook verification entrypoint.
# It always runs `nix flake check` (static config + offline self-tests).
# Network-dependent live smokes are enabled by the mandatory commit hook.
#
# Usage:
#   make test                           Deterministic checks (default).
#   SMOKE_TESTS_ENABLED=true make test  Also run external live smokes.
#   make test SKIP_SMOKE=1              Legacy alias for offline checks.
#
# E2E/integration smoke tests that need live services/secrets/network
# MUST live as `.local/bin/*-smoke-test` scripts. They are out-of-band
# and must never be added to `nix flake check`.
# `make test` always runs the deterministic Nix checks; the commit hook
# explicitly enables live smoke tests and fails if they fail.
.PHONY: test
test: flake.check bashrc.test firefox.RecurrenceTest opencode.efficientRouterTest optmem.reviewTest vast.qwen4CheckTest vast.emergencyTest smoke.lockTest smoke

.PHONY: smoke.lockTest
smoke.lockTest:
	@python3 -B .nix/tests/smoke-lock.py

.PHONY: optmem.reviewTest
optmem.reviewTest:
	@python3 -B .agents/skills/optmem-review/tests/test_ledger.py
	@python3 -B .agents/skills/optmem-review/tests/test_collect.py

.PHONY: vast.emergencyTest
vast.emergencyTest:
	@python3 -B .nix/tests/vast-emergency.py

.PHONY: vast.qwen4CheckTest
vast.qwen4CheckTest:
	@python3 -B .nix/tests/vast-qwen4-check.py

.PHONY: opencode.efficientRouterTest
opencode.efficientRouterTest:
	@node --test .local/lib/opencode-efficient-router/test.mjs

# Own source-only recurrence model; no browser jobs or external sends.
.PHONY: firefox.RecurrenceTest
firefox.RecurrenceTest:
	@node .nix/firefox/build-chatqueue-local.mjs --check
	@node .nix/firefox/build-chatqueue-operational.mjs --check
	@node --test .nix/tests/chatqueue-recurrence-core.test.mjs .nix/tests/chatqueue-local-controller.test.mjs .nix/tests/chatqueue-local-browser.test.mjs .nix/tests/chatqueue-git-policy.test.mjs .nix/tests/chatqueue-policy-bridge.test.mjs .nix/tests/chatqueue-operational.test.mjs .nix/tests/chatqueue-pulse-proof.test.mjs .nix/tests/chatqueue-bridge-locks.test.mjs

# Explicit opt-in, only regenerates original source; never imports/starts a job.
.PHONY: firefox.ChatQueueLocalBuild
firefox.ChatQueueLocalBuild:
	@node .nix/firefox/build-chatqueue-local.mjs

# Opt-in real Firefox headless E2E against local 127.0.0.1 fixture only.
# Geckodriver and Selenium are ephemeral, pinned to this flake's nixpkgs.
# Does not access ChatGPT, operational Firefox, or agent conversations.
.PHONY: firefox.ChatQueueLocalE2E
firefox.ChatQueueLocalE2E: firefox.ChatQueueLocalBuild
	@nix shell --impure --expr 'let flake = builtins.getFlake (toString ./.); pkgs = import flake.inputs.nixpkgs { system = "x86_64-linux"; }; in [ pkgs.geckodriver (pkgs.python3.withPackages (ps: [ ps.selenium ])) ]' --command python3 .nix/tests/chatqueue-firefox-e2e.py

# Separate preactivation operational bundle; never installs or arms anything.
.PHONY: firefox.ChatQueueOperationalBuild
firefox.ChatQueueOperationalBuild:
	@node .nix/firefox/build-chatqueue-operational.mjs

# Real isolated browser with synthetic loopback evidence/GM shims.
.PHONY: firefox.ChatQueueOperationalE2E
firefox.ChatQueueOperationalE2E: firefox.ChatQueueOperationalBuild
	@nix shell --impure --expr 'let flake = builtins.getFlake (toString ./.); pkgs = import flake.inputs.nixpkgs { system = "x86_64-linux"; }; in [ pkgs.geckodriver (pkgs.python3.withPackages (ps: [ ps.selenium ])) ]' --command python3 .nix/tests/chatqueue-operational-firefox-e2e.py

.PHONY: bashrc.test
bashrc.test:
	bash .local/bin/herdr-tmux-autostart-test

.PHONY: flake.check
flake.check:
	nix --extra-experimental-features "nix-command flakes" flake check

.PHONY: fmt
fmt:
	nix --extra-experimental-features "nix-command flakes" fmt

.PHONY: smoke
smoke:
	@set -e; \
	if [ -n "$$SKIP_SMOKE" ]; then \
		smoke_enabled=0; \
	else \
		case "$${SMOKE_TESTS_ENABLED:-false}" in \
			1|true|TRUE|yes|YES|on|ON) smoke_enabled=1 ;; \
			0|false|FALSE|no|NO|off|OFF|"") smoke_enabled=0 ;; \
			*) echo "smoke: invalid SMOKE_TESTS_ENABLED='$$SMOKE_TESTS_ENABLED'" >&2; exit 2 ;; \
		esac; \
	fi; \
	if [ "$$smoke_enabled" != "1" ]; then \
		echo "smoke: skipped (SMOKE_TESTS_ENABLED=$${SMOKE_TESTS_ENABLED:-false} SKIP_SMOKE=$${SKIP_SMOKE:-})"; \
		exit 0; \
	fi; \
	if [ -z "$${XDG_RUNTIME_DIR:-}" ] || [ ! -d "$$XDG_RUNTIME_DIR" ]; then \
		echo "smoke: XDG_RUNTIME_DIR must name the shared user runtime directory" >&2; exit 1; \
	fi; \
	umask 077; \
	exec 9>"$$XDG_RUNTIME_DIR/dotfiles-smoke.lock"; \
	if ! flock -n 9; then \
		echo "smoke: another suite is running; waiting up to 3600 seconds"; \
		if ! flock -w 3600 9; then \
			echo "smoke: could not acquire the lock within 3600 seconds" >&2; exit 1; \
		fi; \
	fi; \
	for t in .local/bin/*-smoke-test; do \
		[ -x "$$t" ] || continue; \
		echo "smoke: running $$t api-token"; \
		if ! "$$t" api-token; then \
			echo "smoke: $$t api-token FAILED" >&2; \
			exit 1; \
		fi; \
		echo "smoke: running $$t oauth"; \
		if ! "$$t" oauth; then \
			echo "smoke: $$t oauth FAILED" >&2; \
			exit 1; \
		fi; \
	done

.PHONY: clean
clean: .themes/Nordic/clean $(ICONS)/Papirus/clean
	rm .local/bin/dir_colors
	rm -Rf .vim/autoload/plug.vim .tmux/plugins/tpm
	rm -f .local/share/applications/xmonad.desktop
