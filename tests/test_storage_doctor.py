"""Tests for local/.local/bin/storage-doctor and the doctor dispatcher.

Every fact the script reads comes from a command (df, dpkg-query, apt-get,
apt-cache, journalctl, du, uname).  A fake for each sits first on PATH and
prints the file FAKE_DIR/<key>.out, so each test describes a machine as
command output.  dpkg itself stays real, for --compare-versions.
"""

import os
import subprocess
from pathlib import Path

import pytest

BIN = Path(__file__).resolve().parents[1] / "local/.local/bin"
SCRIPT = BIN / "storage-doctor"
G = 1024 ** 3

FAKE = r"""#!/usr/bin/env python3
import os, sys
name = os.path.basename(sys.argv[0])
args = sys.argv[1:]
d = os.environ["FAKE_DIR"]
with open(os.path.join(d, "calls"), "a") as f:
    f.write(" ".join([name] + args) + "\n")
key = name
if name == "dpkg-query" and any(a.startswith("linux-image") for a in args):
    key = "kernels"
elif name == "apt-get":
    key = "apt-get-s" if "-s" in args else "apt-get-uris"
elif name == "du":
    key = "du-tmp" if "/tmp" in args else "du-apt"
path = os.path.join(d, key + ".out")
if os.path.exists(path):
    sys.stdout.write(open(path).read())
"""

HEALTHY = {
    "df": "Mounted on 1B-blocks Avail IUse%\n"
          f"/ {28 * G} {10 * G} 30%\n/home {425 * G} {150 * G} 13%\n",
    "dpkg-query": "ii  bash\nii  coreutils\nrc  oldpkg\n",
    "kernels": "ii  linux-image-6.12.115+deb13.1-amd64 6.12.115-2\n"
               "ii  linux-image-6.12.118+deb13-amd64 6.12.118-1\n",
    "uname": "6.12.115+deb13.1-amd64\n",
    "apt-get-s": "0 upgraded, 0 newly installed, 0 to remove and 0 not upgraded.\n",
    "journalctl": "Archived and active journals take up 42.6M in the file system.\n",
    "du-apt": "1000\t/var/cache/apt/archives\n",
    "du-tmp": "5000\t/tmp/a\n9000\t/tmp\n",
}


@pytest.fixture
def machine(tmp_path):
    fakes = tmp_path / "bin"
    fakes.mkdir()
    for name in ("df", "dpkg-query", "apt-get", "apt-cache", "journalctl", "du",
                 "uname", "notify-send", "apt-mark"):
        f = fakes / name
        f.write_text(FAKE)
        f.chmod(0o755)

    def run(*args, **outputs):
        for key, text in {**HEALTHY, **outputs}.items():
            (tmp_path / f"{key}.out").write_text(text)
        env = dict(os.environ, FAKE_DIR=str(tmp_path),
                   PATH=f"{fakes}:{os.environ['PATH']}")
        p = subprocess.run([str(SCRIPT), *args], capture_output=True, text=True, env=env)
        calls = (tmp_path / "calls").read_text() if (tmp_path / "calls").exists() else ""
        return p, calls

    return run


def line(out, check):
    return [l for l in out.splitlines() if f" {check} " in l or l.split()[1:2] == [check]]


def test_healthy_machine_is_all_ok(machine):
    p, calls = machine()
    assert p.returncode == 0, p.stderr
    rows = [l for l in p.stdout.splitlines() if not l.startswith(" ")]
    assert rows and all(l.startswith("ok") for l in rows), p.stdout
    assert "notify-send" not in calls


def test_full_root_is_critical(machine):
    p, _ = machine(df="Mounted on 1B-blocks Avail IUse%\n"
                      f"/ {28 * G} {1 * G} 30%\n/home {425 * G} {150 * G} 13%\n")
    assert p.returncode == 2
    assert "CRIT  space     / 96% used" in p.stdout
    assert "fix: storage-doctor --packages" in p.stdout


def test_same_filesystem_reported_once(machine):
    p, _ = machine(df="Mounted on 1B-blocks Avail IUse%\n"
                      f"/ {28 * G} {10 * G} 30%\n/ {28 * G} {10 * G} 30%\n")
    assert len([l for l in p.stdout.splitlines() if "space" in l]) == 1


def test_upgrade_bigger_than_free_space_is_critical(machine):
    # The 2026-11-29 failure: an upgrade with too little room on / to unpack.
    p, _ = machine(
        df="Mounted on 1B-blocks Avail IUse%\n"
           f"/ {28 * G} {300 * 1024 ** 2} 27%\n/home {425 * G} {150 * G} 13%\n",
        **{"apt-get-s": "Inst openjdk-21-jre-headless [21.0.13] (21.0.13.1 Debian:13)\n",
           "apt-get-uris": "Need to get 150 MB of archives.\n"
                           "After this operation, 5,608 kB of additional disk space will be used.\n",
           "apt-cache": "Package: openjdk-21-jre-headless\nInstalled-Size: 199000\n"})
    assert p.returncode == 2
    assert "CRIT  upgrade   1 pending" in p.stdout
    assert "fix: free space on / before you run apt upgrade" in p.stdout


def test_cached_upgrade_with_room_is_ok(machine):
    p, _ = machine(**{"apt-get-s": "Inst librewolf [160.0-1] (161.0-1 librewolf)\n",
                      "apt-get-uris": "Need to get 0 B/374 MB of archives.\n"
                                      "After this operation, 2 MB disk space will be freed.\n",
                      "apt-cache": "Installed-Size: 480000\n"})
    assert p.returncode == 0, p.stdout
    assert "ok    upgrade   1 pending" in p.stdout


def test_broken_apt_is_not_reported_as_nothing_to_upgrade(machine):
    p, calls = machine(**{"apt-get-s": "E: Unmet dependencies. Try 'apt --fix-broken install'\n"})
    assert "warn  upgrade   apt cannot simulate the upgrade" in p.stdout
    assert "apt-get -s --with-new-pkgs upgrade" in calls


def test_unconfigured_packages_are_critical(machine):
    p, _ = machine(**{"dpkg-query": "ii  bash\niU  zstd\nit  libssl3t64\n"})
    assert p.returncode == 2
    assert "2 packages not configured: zstd libssl3t64" in p.stdout
    assert "fix: sudo dpkg --configure -a && sudo apt-get -f install" in p.stdout


def test_extra_kernels_named_but_not_running_or_newest(machine):
    p, _ = machine(kernels="ii  linux-image-6.12.115+deb13.1-amd64 6.12.115-2\n"
                           "ii  linux-image-6.12.117+deb13-amd64 6.12.117-1\n"
                           "ii  linux-image-6.12.118+deb13-amd64 6.12.118-1\n"
                           "rc  linux-image-6.12.113+deb13-amd64 6.12.113-1\n"
                           "un  linux-image-6.12.90+deb13-amd64 \n")
    assert p.returncode == 1, p.stderr
    assert "extra: linux-image-6.12.117+deb13-amd64" in p.stdout
    assert "sudo apt-get purge linux-image-6.12.113+deb13-amd64" in p.stdout


def test_big_cache_journal_and_tmp_warn(machine):
    p, _ = machine(**{"du-apt": f"{2 * G}\t/var/cache/apt/archives\n",
                      "journalctl": "Archived and active journals take up 1.2G in the file system.\n",
                      "du-tmp": f"{1 * G}\t/tmp/tmpabc\n{1 * G}\t/tmp\n"})
    assert p.returncode == 1
    assert "fix: sudo apt-get clean" in p.stdout
    assert "fix: sudo journalctl --vacuum-size=100M" in p.stdout
    assert "/tmp/tmpabc 1.0G" in p.stdout


def test_notify_only_when_something_warns(machine):
    _, calls = machine("--notify")
    assert "notify-send" not in calls
    _, calls = machine("--notify", **{"dpkg-query": "iU  zstd\n"})
    assert "notify-send -u critical -a storage-doctor Disk space dpkg: 1 packages" in calls


def doctor(*args):
    return subprocess.run([str(BIN / "doctor"), *args], capture_output=True, text=True)


def test_doctor_lists_and_dispatches():
    p = doctor("--help")
    assert "  sleep\n" in p.stdout and "  storage\n" in p.stdout
    p = doctor("storage", "--help")
    assert p.returncode == 0 and "storage-doctor" in p.stdout


def test_doctor_unknown_name():
    p = doctor("nope")
    assert p.returncode == 64
    assert "no doctor named 'nope'" in p.stderr
