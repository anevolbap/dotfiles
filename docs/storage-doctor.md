# storage-doctor

`storage-doctor` checks the disks before they fill up and break an upgrade.
It reads the state, changes nothing, needs no root, and prints one line per
check with the command that fixes it. `doctor storage` runs the same script.

It exists because of the 2026-11-29 incident: `/` (28G, holding `/usr`,
`/var`, `/boot` and `/tmp`) reached 100% in the middle of `apt upgrade`, and
121 packages were left unpacked but not configured.

## Usage

```bash
storage-doctor                       # all checks
storage-doctor --quiet               # only what needs attention
storage-doctor --only space,upgrade  # before an apt upgrade
storage-doctor --skip tmp            # all checks except tmp
storage-doctor --packages            # also list large packages not used since install
storage-doctor --list                # what each check does, why, and its thresholds
storage-doctor --help                # options, checks, examples, exit codes
```

`--help` and `--list` are built from the docstrings of the check functions,
so they always match the code.

## Results and exit status

- `ok`: nothing to do. `skip`: the tool the check needs is not installed.
- `warn` (exit 1): act soon. `CRIT` (exit 2): act now.
- `ERR` (exit 3): the check could not run. Its tool gave output the script
  cannot read, or the check has a bug. The other checks still run.
- Exit 64: bad command line (unknown flag or check name, `--warn` not below
  `--crit`).

The rule behind `ERR`: a check never reports `ok` from output it could not
read. Empty `dpkg-query` output means "dpkg is broken", not "no broken
packages". The exit status of a tool is not used for this, because `du`
exits 1 on every run that meets an unreadable directory.

## Timer

`storage-doctor.timer` runs `storage-doctor --notify` every day at 11:00 and
once after waking if a run was missed. `--notify` sends a popup only when a
check warns or fails. Exit 1 and 2 count as success for systemd, since the
popup already reports them. Exit 3 and 64 mark the unit failed
(`systemctl --user --failed`). Output: `journalctl --user -u storage-doctor`.

## Adding a check

1. Write `check_<name>(args)` in `local/.local/bin/storage-doctor`. Its
   docstring starts with a one-line summary (shown in `--help`), then says
   why the check matters and what its thresholds are (shown in `--list`).
2. Get every fact through `run()`. It raises `Missing` when the tool is not
   installed (the check shows `skip`). Raise `Broken` when output cannot be
   parsed or is empty.
3. Return a list of `(level, message, fix)` rows; `fix` is `None` when the
   level is `OK`.
4. Add the function to `CHECKS`.
5. Add tests in `tests/test_storage_doctor.py`: the fakes print
   `FAKE_DIR/<key>.out`, and `missing=(...)` removes a tool from `PATH`.

## Roadmap

Ranked by value. Sizes measured on 2026-12-01.

1. **apt pre-upgrade guard.** An apt hook (`DPkg::Pre-Invoke` in
   `/etc/apt/apt.conf.d/`) that runs `storage-doctor --only upgrade -q` and
   stops apt when the upgrade would not fit. This stops the incident at the
   moment it starts, instead of at the next daily run. Needs a root-owned
   file, so it would go under `system/` like `system/systemd-sleep`, with an
   install step. Open points, to verify with sudo before building:
   - Leave the `dpkg` check out of the hook: a critical dpkg state would also
     block `apt-get -f install`, the command that repairs it.
   - The hook runs as root, whose `PATH` has no `~/.local/bin`: call the
     script by its full path.
   - The `upgrade` check simulates `apt upgrade`, not `apt install X`. The
     hook would need the size of the actual transaction, which dpkg does not
     pass to `Pre-Invoke` (`DPkg::Pre-Install-Pkgs` gets the .deb list).
2. **Docker check.** `/var/lib/docker` is on `/`. Today `docker system df`
   shows 865M of images, all reclaimable. Warn over a size limit, fix:
   `docker image prune -a`. Skips when docker is not installed.
3. **Trend and days until full.** Append the daily `df` numbers to
   `~/.local/state/storage-doctor/history.tsv`. Warn when `/` grows fast or
   would be full within 14 days at the current rate. Turns a 98% surprise
   into a warning a week earlier.
4. **Home caches.** `/home` has room (65% used), but the caches are large:
   `~/.cache` 45G (uv 23G, rattler/pixi 11G, pre-commit 3.8G, mozilla 2.3G,
   pip 1.4G) and `~/micromamba/pkgs` 16G. A `caches` check with one fix per
   tool: `uv cache prune`, `pixi clean cache`, `pre-commit gc`,
   `pip cache purge`, `micromamba clean -a`. Warn only over a limit.
5. **Test `--packages`.** It reads `/var/lib/dpkg/info` directly, so the
   tests cannot fake it yet. Make the dpkg info directory a parameter of
   `unused_packages()` and test the atime rules (grace days, recent upgrades).
6. **macOS.** `df --output` and `du -b` are GNU-only, so on macOS those
   checks would show `ERR`. Parse `df -kP` instead, and add a Homebrew check
   (`brew cleanup -n`). The apt checks already skip.
7. **`--json`.** Machine-readable rows for a status bar or an agent. Add it
   when something reads it.
8. **`--agent`.** Like `sleep-doctor --agent`: hand the report to
   `claude -p` for checks that need judgement (what to remove).
9. **Shared doctor module.** Once a third `*-doctor` exists, move the shared
   parts (levels, `run()`, output, exit codes) into one module.

Checked and left out: Flatpak (2 apps, 5 runtimes, nothing unused), core
dumps (4K), `/var/log` (70M), `/boot/efi` (15% used).
