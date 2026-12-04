# Dotfiles managed with GNU stow

DOTFILES_DIR := $(shell pwd)
EMACS_TARGET  := $(HOME)/.emacs.d
CRKBD_TARGET  := $(HOME)/qmk_firmware/keyboards/crkbd/keymaps/anevolbap

.PHONY: emacs check delete crkbd local claude dunst sway system apt-hook git-hooks test help

# Default target: show available targets
help:
	@echo "Available targets:"
	@echo "  emacs   — install / re-create Emacs config symlinks via stow"
	@echo "  check   — dry-run: show what stow would do without making changes"
	@echo "  delete  — remove Emacs config symlinks"
	@echo "  crkbd   — install Corne keyboard layout symlink"
	@echo "  local   — install ~/.local/bin scripts (corne-rgb-alert)"
	@echo "  claude  — install Claude Code agents, commands, skills into ~/.claude and ~/.claude-*"
	@echo "  dunst   — install dunst config and notification autostart entries"
	@echo "  sway    — install sway config (~/.config/sway/config)"
	@echo "  system  — install systemd-sleep hooks (requires sudo)"
	@echo "  apt-hook — install the apt hook that stops installs that would not fit on / (requires sudo)"
	@echo "  git-hooks — install the pre-push hook that runs dotfiles-doctor (from the main checkout)"
	@echo "  test    — run the script tests (pytest)"

# Install / re-create symlinks for Emacs config
emacs:
	stow --verbose --dir=$(DOTFILES_DIR) --target=$(EMACS_TARGET) --restow emacs

# Dry-run: show what stow would do without making changes
check:
	stow --verbose --simulate --dir=$(DOTFILES_DIR) --target=$(EMACS_TARGET) --restow emacs

# Remove symlinks for Emacs config
delete:
	stow --verbose --dir=$(DOTFILES_DIR) --target=$(EMACS_TARGET) --delete emacs

# Corne keyboard layout
crkbd:
	mkdir -p $(CRKBD_TARGET)
	stow --verbose --dir=$(DOTFILES_DIR) --target=$(CRKBD_TARGET) --restow crkbd_layout

# ~/.local/bin scripts (includes corne-rgb-alert)
local:
	stow --verbose --dir=$(DOTFILES_DIR) --target=$(HOME) --restow local

# Claude Code agents, commands and skills, linked into every config dir
# (~/.claude and each ~/.claude-* used through CLAUDE_CONFIG_DIR).
# settings.json is per-machine and gitignored, so stow skips it.
claude:
	for d in $(HOME)/.claude $(wildcard $(HOME)/.claude-*); do \
		stow --verbose --dir=$(DOTFILES_DIR)/claude --target=$$d \
			--ignore='settings\.json' --restow .claude || exit 1; \
	done

# Dunst notification daemon: ~/.config/dunst and the autostart entries that
# start dunst and keep xfce4-notifyd from starting.
dunst:
	stow --verbose --dir=$(DOTFILES_DIR) --target=$(HOME) --restow dunst

# Sway window manager, run as a second session next to XFCE.
sway:
	stow --verbose --no-folding --dir=$(DOTFILES_DIR) --target=$(HOME) --restow sway

# systemd-sleep hooks (system path needs sudo; stow doesn't fit here)
system:
	sudo ln -sf $(DOTFILES_DIR)/system/systemd-sleep/restart-wifi \
		/lib/systemd/system-sleep/restart-wifi

# apt hook that stops an install that would not fit on / (needs sudo).
# A root-owned copy, not a link: apt runs it as root on every install, so it
# must not be a file the user can edit. Re-run after changing it.
apt-hook:
	sudo install -m 755 -o root -g root $(DOTFILES_DIR)/system/apt/apt-space-guard \
		/usr/local/sbin/apt-space-guard
	sudo install -m 644 -o root -g root $(DOTFILES_DIR)/system/apt/99apt-space-guard \
		/etc/apt/apt.conf.d/99apt-space-guard

# pre-push hook that runs dotfiles-doctor. Links into the main checkout's
# .git/hooks, which every worktree shares, so run it from the main checkout.
git-hooks:
	ln -sfn $(DOTFILES_DIR)/git-hooks/pre-push \
		"$$(git rev-parse --path-format=absolute --git-common-dir)/hooks/pre-push"

# Tests for the scripts in local/.local/bin
test:
	python3 -m pytest tests -q
