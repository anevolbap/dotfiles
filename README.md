# dotfiles

Configuration for Emacs, a Corne keyboard, and a Debian desktop (XFCE, with
sway as a second session). Personal values (org directory, feeds, keyboard
layout, and so on) are not in this repo. They are read from override files
if present, so a fresh clone works with neutral defaults. See
[Personal overrides](#personal-overrides).

## Layout

Most directories are [GNU stow](https://www.gnu.org/software/stow/)
packages. The `Makefile` links each one into place.

| Directory      | What it holds                                   | Linked into                  |
|----------------|-------------------------------------------------|------------------------------|
| `emacs/`       | Emacs 31 config (elpaca, eglot, org, eshell)    | `~/.emacs.d`                 |
| `crkbd_layout/`| QMK keymap for the Corne (crkbd) keyboard       | `~/qmk_firmware/.../keymaps` |
| `local/`       | Scripts in `~/.local/bin`, systemd user units, global gitignore | `~`          |
| `claude/`      | Claude Code agents, commands and skills         | `~/.claude`, `~/.claude-*`   |
| `dunst/`       | dunst notification daemon, replaces xfce4-notifyd | `~`                        |
| `sway/`        | sway, waybar and foot config                    | `~`                          |
| `system/`      | systemd-sleep hook (needs root, uses `ln`)      | `/lib/systemd/system-sleep`  |
| `system/apt/`  | apt hook `apt-space-guard` (`make apt-hook`, root-owned copy) | `/usr/local/sbin`, `/etc/apt/apt.conf.d` |

Other directories:

- `docs/`: longer notes, like how the Corne RGB alert works.
- `git-hooks/`: `pre-push` for this repo runs `dotfiles-doctor` on what a push would send (`make git-hooks`).
- `scripts/`: `build-emacs.sh`, builds Emacs from source.
- `tests/`: pytest tests for the scripts in `local/.local/bin`.

## Install

Clone the repo, then install one package at a time:

```bash
make            # list targets
make emacs      # link emacs/ into ~/.emacs.d
make check      # dry run for the emacs package
make test       # run the script tests
```

Each target runs `stow --restow`, so running it again is safe.

## Emacs

`emacs/init.el` bootstraps elpaca and loads the modules in order.
`settings.org` is the literate source and `settings.el` is its tangled
output; both are committed. Completion uses built-in icomplete-vertical with
orderless, consult, embark, corfu, and cape. Python uses eglot with the
[ty](https://github.com/astral-sh/ty) server through `uvx`.

## Scripts

- `browser-session-snapshot`: keeps dated copies of the Firefox session files, which Firefox overwrites every few seconds.
- `claude-branch-check`: Claude Code hook that blocks commits on shared branches.
- `claude-fleet`: the Claude Code sessions on this machine, from `claude agents --json`. `bar` feeds the waybar module (! needs you, ● done, ○ working); `next` focuses the next session that waits on you (`$mod+n` in sway, or a click on the module).
- `claude-publish-guard`: Claude Code hook that lets agents push and post only to my own repositories; elsewhere it blocks or asks.
- `claude-statusline`: Claude Code status line: model, folder, branch and the share of the context window in use, green, yellow, then red from 80%.
- `claude-token-report`: shows where Claude Code tokens go, from the transcripts.
- `corne-rgb-alert`: makes the Corne blink over Raw HID, in one colour pair for done, one for blocked on a permission prompt and one for a failed turn; quiet when `CLAUDE_QUIET` is set (see [docs/corne-rgb-alert.md](docs/corne-rgb-alert.md)).
- `doctor`: one entry point for the `*-doctor` scripts: `doctor storage` runs `storage-doctor`, `doctor sleep` runs `sleep-doctor`.
- `doctorlib.py`: code the `*-doctor` scripts share (running tools, the parser, check levels and report output, notifications, the claude hand-off).
- `dotfiles-doctor`: checks this public repo before a push: secrets, feeds, radios and terms from the private overlay, history unrelated to `origin/main`, non-noreply emails, untracked files, README coverage, `settings.org` tangle and syntax. It prints where a private value is, never the value. `--agent` asks claude to review the commits since the last `--mark-reviewed`.
- `link-open`: opens a link picked in foot (`Control+Shift+o` for URLs, `Control+Shift+p` for file paths): web links in the browser, `path:line` in Emacs at that line. Relative paths resolve against the folder of the program in the focused window.
- `notify-when-done`: runs a command and sends a desktop notification when it ends.
- `org-agent-apply`: applies the triage proposals ticked in `review-triage.org`.
- `org-review-triage`: runs Claude headless to propose actions for the REVIEW entries in `tasks.org`.
- `osd`: changes volume or brightness and shows the level in a dunst popup.
- `roam-problem`: writes a problem and fix note into org-roam (`$ROAM_DIR`, default `~/org/roam-notes`).
- `sleep-doctor`: finds out why a resume from suspend ended in a black screen.
- `storage-doctor`: checks free space on `/` and `/home`, room for the pending apt upgrade, half-configured packages, apt cache, journal, old kernels, `/tmp`, Docker and the package caches in `$HOME`. `--packages` lists large packages not used since install, `--json` and `--agent` hand the report on. A daily user timer runs it with `--notify`. See [docs/storage-doctor.md](docs/storage-doctor.md).

### systemd user units

`make local` links the units into `~/.config/systemd/user` but does not
enable them. Enable the ones you want once:

```bash
systemctl --user daemon-reload
systemctl --user enable --now browser-session-snapshot.timer  # every 15 min
systemctl --user enable --now org-review-triage.timer         # daily at 02:00
systemctl --user enable --now org-agent.path                  # when review-triage.org changes
systemctl --user enable --now storage-doctor.timer            # daily at 11:00
```

`emacs.service.d/restart.conf` is a drop-in for the Emacs daemon unit and
needs no enable step.

## Personal overrides

Each of these is optional. Keep them in a private repo or wherever you like.

| File | Read by | What goes there |
|------|---------|-----------------|
| `~/.emacs.d/local.el` | `init.el`, before the modules | `my-org-directory`, `my-org-capture-templates-file`, `my-org-read-tag`, `my-org-todo-keyword-faces`, `my-world-clock-list`, extra packages |
| `~/.emacs.d/rss-feeds` | elfeed | a list of feeds, same format as `elfeed-feeds` |
| `~/.emacs.d/radios` | eradio | a list of `(name . url)` stations |
| `~/.config/sway/config.d/*` | sway | keyboard layout, outputs |

Environment variables: `ROAM_DIR` for `roam-problem`, `EMACS_SRC` for
`scripts/build-emacs.sh`.

## License

MIT, see [LICENSE](LICENSE). The files in `crkbd_layout/` come from QMK
firmware templates and stay under GPL-2.0-or-later, as their headers say.
