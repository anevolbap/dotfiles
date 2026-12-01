# storage-doctor

`storage-doctor` checks the disks before they fill up and break an upgrade.
It reads the state, changes nothing, needs no root, and prints one line per
check with the command that fixes it. `doctor storage` runs the same script.
`apt-space-guard` is its companion inside apt: it stops an install that would
not fit on `/` before dpkg runs.

Both exist because of the 2026-11-29 incident: `/` (28G, holding `/usr`,
`/var`, `/boot` and `/tmp`) reached 100% in the middle of `apt upgrade`, and
121 packages were left unpacked but not configured.

## Usage

```bash
storage-doctor                       # all checks
storage-doctor --quiet               # only what needs attention
storage-doctor --only space,upgrade  # before an apt upgrade
storage-doctor --skip caches         # all checks except caches (the slow one)
storage-doctor --packages            # also list large packages not used since install
storage-doctor --json | jq .worst    # the same report as one JSON object
storage-doctor --agent               # ask claude what to remove (it reads, you run)
storage-doctor --list                # what each check does, why, and its thresholds
storage-doctor --help                # options, checks, examples, exit codes
```

`--help` and `--list` are built from the docstrings of the check functions,
so they always match the code.

The checks: `space`, `upgrade`, `dpkg`, `apt-cache`, `journal`, `kernels`,
`tmp`, `docker` (reclaimable images and build cache, warns over 1G) and
`caches` (uv, pixi, micromamba, pre-commit and pip under `$HOME`; warns only
when one is over 10G and `/home` is past `--warn`). `caches` takes up to half
a minute when the disk cache is cold.

`--agent` sends every check and `--packages` to `claude -p` with only the
Read, Glob and Grep tools: it can read files but not run commands, so it
proposes and you run. `--json` keeps stdout to the JSON object; the exit
status is the same as for text.

## Results and exit status

- `ok`: nothing to do. `skip`: the tool the check needs is not installed (or
  the Docker daemon is not running).
- `warn` (exit 1): act soon. `CRIT` (exit 2): act now.
- `ERR` (exit 3): the check could not run. Its tool gave output the script
  cannot read, or the check has a bug. The other checks still run.
- Exit 64: bad command line (unknown flag or check name, `--warn` not below
  `--crit`, `--agent` with `--json` or `--notify`).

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

## apt hook: apt-space-guard

`system/apt/apt-space-guard` runs as an apt `DPkg::Pre-Install-Pkgs` hook,
after the download and before dpkg. apt passes it the exact .deb files of
the run (protocol version 2), so it sizes the real transaction, `apt install`
included. It needs the growth (new installed sizes minus the versions they
replace), plus the biggest package (dpkg unpacks it next to the old files),
plus 256M, and exits 10 when that is more than the free space on `/`. The
conf line (`|| test $? -ne 10`) makes 10 the only status that stops apt: a
bug, a missing tool or a removed script lets apt go on. A run that only
configures or removes packages is never stopped, so it cannot block the
`dpkg --configure -a` repair.

```bash
make apt-hook                                      # install (sudo): root-owned copies
sudo apt -o StorageGuard::Disable=true install X   # skip the guard for one run
sudo apt -o StorageGuard::MarginMB=10000000 install --reinstall zstd  # force a block (test)
sudo rm /usr/local/sbin/apt-space-guard /etc/apt/apt.conf.d/99apt-space-guard  # remove
```

`make apt-hook` copies the files instead of linking them: apt runs the hook
as root on every install, so it must not be a file your user can edit. Run
it again after changing the script.

## Adding a check

1. Write `check_<name>(args)` in `local/.local/bin/storage-doctor`. Its
   docstring starts with a one-line summary (shown in `--help`), then says
   why the check matters and what its thresholds are (shown in `--list`).
2. Get every fact through `run()` (from `doctorlib.py`). It raises `Missing`
   when the tool is not installed (the check shows `skip`). Raise `Broken`
   when output cannot be parsed or is empty.
3. Return a list of `(level, message, fix)` rows; `fix` is `None` when the
   level is `OK`.
4. Add the function to `CHECKS`.
5. Add tests in `tests/test_storage_doctor.py`: the fakes print
   `FAKE_DIR/<key>.out`, and `missing=(...)` removes a tool from `PATH`.

`doctorlib.py` holds what the doctors share: `run()` with `Missing` and
`Broken`, `read()`, the parser that exits 64, `notify()`,
`machine_context()` and `ask_agent()`. A doctor that cannot import it exits
3, so its timer fails visibly.

## Roadmap

Done on 2026-12-01: the apt hook (`apt-space-guard`), the `docker` and
`caches` checks, tests for `--packages`, `--json`, `--agent`, and the shared
`doctorlib.py`.

Dropped: days-until-full trend and macOS support (not wanted).

Open idea, not planned: the apt hook only knows the space on `/`. A
transaction that also fills `/boot/efi` (15% used today) would pass.

Checked and left out: Flatpak (2 apps, 5 runtimes, nothing unused), core
dumps (4K), `/var/log` (70M), `/boot/efi` (15% used).
