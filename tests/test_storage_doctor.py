"""Tests for local/.local/bin/storage-doctor and the doctor dispatcher.

Every fact the script reads comes from a command (df, dpkg-query, apt-get,
apt-cache, journalctl, du, uname).  A fake for each sits first on PATH and
prints the file FAKE_DIR/<key>.out, so each test describes a machine as
command output.  dpkg itself stays real, for --compare-versions.
"""

import json
import os
import shutil
import subprocess
from pathlib import Path

import pytest

BIN = Path(__file__).resolve().parents[1] / "local/.local/bin"
SCRIPT = BIN / "storage-doctor"
G = 1024 ** 3


def df(*rows):
    """Fake df output; each row is (mount point, size, avail, inode %)."""
    return "1B-blocks Avail IUse% Mounted on\n" + "".join(
        f"{size} {avail} {ipct}% {target}\n" for target, size, avail, ipct in rows)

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
elif name == "dpkg-query" and any("Installed-Size" in a for a in args):
    key = "dpkg-sizes"
elif name == "apt-get":
    key = "apt-get-s" if "-s" in args else "apt-get-uris"
elif name == "du":
    key = ("du-tmp" if "/tmp" in args else
           "du-apt" if "/var/cache/apt/archives" in args else "du-caches")
path = os.path.join(d, key + ".out")
if os.path.exists(path):
    sys.stdout.buffer.write(open(path, "rb").read())
if name == "claude":
    open(os.path.join(d, "claude.stdin"), "w").write(sys.stdin.read())
    sys.exit(7)
"""

HEALTHY = {
    "df": df(("/", 28 * G, 10 * G, 30), ("/home", 425 * G, 150 * G, 13)),
    "dpkg-query": "ii  bash\nii  coreutils\nrc  oldpkg\n",
    "kernels": "ii  linux-image-6.12.115+deb13.1-amd64 6.12.115-2\n"
               "ii  linux-image-6.12.118+deb13-amd64 6.12.118-1\n",
    "uname": "6.12.115+deb13.1-amd64\n",
    "apt-get-s": "0 upgraded, 0 newly installed, 0 to remove and 0 not upgraded.\n",
    "journalctl": "Archived and active journals take up 42.6M in the file system.\n",
    "du-apt": "1000\t/var/cache/apt/archives\n",
    "du-tmp": "5000\t/tmp/a\n9000\t/tmp\n",
    "docker": '{"Reclaimable":"12.5MB (10%)","Type":"Images"}\n'
              '{"Reclaimable":"0B","Type":"Local Volumes"}\n',
}


@pytest.fixture
def machine(tmp_path):
    fakes = tmp_path / "bin"
    fakes.mkdir()
    for name in ("df", "dpkg-query", "apt-get", "apt-cache", "journalctl", "du",
                 "uname", "notify-send", "apt-mark", "docker", "claude"):
        f = fakes / name
        f.write_text(FAKE)
        f.chmod(0o755)

    # Only the fakes, python3 and dpkg (for --compare-versions) are on PATH,
    # so a test can make a tool missing by deleting its fake.
    for name in ("python3", "dpkg"):
        (fakes / name).symlink_to(shutil.which(name))

    home = tmp_path / "home"  # caches are looked up under $HOME

    def run(*args, missing=(), **outputs):
        for key, text in {**HEALTHY, **outputs}.items():
            (tmp_path / f"{key}.out").write_bytes(text.encode(errors="surrogateescape"))
        for name in missing:
            (fakes / name).unlink(missing_ok=True)
        home.mkdir(exist_ok=True)
        env = dict(os.environ, FAKE_DIR=str(tmp_path), PATH=str(fakes), HOME=str(home))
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
    p, _ = machine(df=df(("/", 28 * G, 1 * G, 30), ("/home", 425 * G, 150 * G, 13)))
    assert p.returncode == 2
    assert "CRIT  space     / 96% used" in p.stdout
    assert "fix: storage-doctor --packages" in p.stdout


def test_same_filesystem_reported_once(machine):
    p, _ = machine(df=df(("/", 28 * G, 10 * G, 30), ("/", 28 * G, 10 * G, 30)))
    assert len([l for l in p.stdout.splitlines() if "space" in l]) == 1


def test_upgrade_bigger_than_free_space_is_critical(machine):
    # The 2026-11-29 failure: an upgrade with too little room on / to unpack.
    p, _ = machine(
        df=df(("/", 28 * G, 300 * 1024 ** 2, 27), ("/home", 425 * G, 150 * G, 13)),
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


@pytest.mark.parametrize("name", ["storage-doctor", "sleep-doctor"])
def test_doctor_found_through_a_symlink(tmp_path, name):
    # stow links each file on its own; Python finds doctorlib next to the
    # real file, so a symlink in a directory without it still works.
    (tmp_path / name).symlink_to(BIN / name)
    p = subprocess.run([str(tmp_path / name), "--help"], capture_output=True, text=True)
    assert p.returncode == 0, p.stderr


@pytest.mark.parametrize("name", ["storage-doctor", "sleep-doctor"])
def test_doctor_without_doctorlib_exits_3(tmp_path, name):
    shutil.copy(BIN / name, tmp_path / name)
    p = subprocess.run([str(tmp_path / name), "--help"], capture_output=True, text=True)
    assert p.returncode == 3
    assert "cannot import doctorlib" in p.stderr


def test_doctor_unknown_name():
    p = doctor("nope")
    assert p.returncode == 64
    assert "no doctor named 'nope'" in p.stderr


def test_missing_tool_is_skipped_not_ok(machine):
    p, _ = machine(missing=("dpkg-query", "apt-get"))
    assert p.returncode == 0, p.stdout + p.stderr
    assert "skip  dpkg      dpkg-query not found" in p.stdout
    assert "skip  upgrade   apt-get not found" in p.stdout
    assert "all packages configured" not in p.stdout


def test_mount_point_with_spaces(machine):
    p, _ = machine(df=df(("/", 28 * G, 10 * G, 30), ("/mnt/my disk", 100 * G, 90 * G, 1)))
    assert "ok    space     /mnt/my disk 10% used" in p.stdout, p.stdout + p.stderr


def test_unreadable_output_is_an_error_and_other_checks_still_run(machine):
    p, _ = machine(df="1B-blocks Avail IUse% Mounted on\ngarbage\n")
    assert p.returncode == 3
    assert "ERR   space     cannot parse df line: 'garbage'" in p.stdout
    assert "ok    dpkg      all packages configured" in p.stdout


@pytest.mark.parametrize("key, check", [
    ("dpkg-query", "dpkg"), ("journalctl", "journal"), ("du-apt", "apt-cache"),
    ("du-tmp", "tmp"), ("df", "space")])
def test_empty_output_is_an_error_not_ok(machine, key, check):
    p, _ = machine(**{key: ""})
    assert p.returncode == 3, p.stdout
    assert f"ERR   {check:<9} " in p.stdout


def test_upgrade_without_sizes_is_an_error(machine):
    p, _ = machine(**{"apt-get-s": "Inst librewolf [160.0-1] (161.0-1 librewolf)\n",
                      "apt-get-uris": "", "apt-cache": "Installed-Size: 480000\n"})
    assert p.returncode == 3
    assert "ERR   upgrade   apt-get printed no download size" in p.stdout


def test_error_sends_a_critical_notification(machine):
    _, calls = machine("--notify", **{"dpkg-query": ""})
    assert ("notify-send -u critical -a storage-doctor Disk space "
            "dpkg: dpkg-query listed no packages") in calls


def test_crash_outside_the_checks_exits_3_and_notifies(machine):
    # --packages runs after the checks; a line it cannot split crashes it.
    p, calls = machine("--packages", "--notify", **{"dpkg-sizes": "garbage\n"})
    assert p.returncode == 3
    assert "Traceback" in p.stderr
    assert "notify-send -u critical -a storage-doctor storage-doctor crashed" in calls


def test_packages_without_apt_mark_is_skipped(machine):
    p, _ = machine("--packages", missing=("apt-mark",))
    assert p.returncode == 0, p.stderr
    assert "skip  packages  apt-mark not found" in p.stdout


def test_badly_encoded_path_is_printed_escaped(machine):
    p, _ = machine(**{"du-tmp": f"{1 * G}\t/tmp/caf\udce9\n{1 * G}\t/tmp\n"})
    assert p.returncode == 1, p.stderr
    assert "/tmp/caf\\udce9 1.0G" in p.stdout


CHECK_NAMES = ["space", "upgrade", "dpkg", "apt-cache", "journal", "kernels", "tmp",
               "docker", "caches"]


def test_help_and_list_document_every_check(machine):
    p, _ = machine("--help")
    assert p.returncode == 0
    for name in CHECK_NAMES:
        assert f"\n  {name:<10} " in p.stdout, name
    assert "exit status:" in p.stdout
    p, calls = machine("--list")
    assert p.returncode == 0 and calls == ""  # explains, runs nothing
    for name in CHECK_NAMES:
        assert f"\n{name}: " in "\n" + p.stdout, name
    assert "dpkg unpacks it next to the old files" in p.stdout


def test_only_runs_the_named_checks(machine):
    p, calls = machine("--only", "space,upgrade")
    checks = {l.split()[1] for l in p.stdout.splitlines() if not l.startswith(" ")}
    assert checks == {"space", "upgrade"}
    assert "dpkg-query" not in calls and "journalctl" not in calls


def test_skip_leaves_out_the_named_checks(machine):
    p, calls = machine("--skip", "tmp,journal")
    checks = {l.split()[1] for l in p.stdout.splitlines() if not l.startswith(" ")}
    assert checks == set(CHECK_NAMES) - {"tmp", "journal"}
    assert "journalctl" not in calls


def test_quiet_prints_only_what_needs_attention(machine):
    p, _ = machine("--quiet")
    assert p.returncode == 0 and p.stdout == ""
    p, _ = machine("-q", **{"dpkg-query": "iU  zstd\n"})
    assert p.stdout.startswith("CRIT  dpkg ")
    assert "ok    " not in p.stdout


def test_error_row_says_how_to_rerun_the_check(machine):
    p, _ = machine(**{"journalctl": ""})
    assert "fix: run: storage-doctor --only journal" in p.stdout


@pytest.mark.parametrize("args", [["--warn", "90", "--crit", "80"], ["--warn", "0"],
                                  ["--crit", "101"], ["--no-such-flag"],
                                  ["--only", "bogus"], ["--only", "space", "--skip", "tmp"],
                                  ["--skip", ",".join(CHECK_NAMES)]])
def test_bad_command_line_exits_64(machine, args):
    p, _ = machine(*args)
    assert p.returncode == 64, p.stderr
    assert "error:" in p.stderr


def test_docker_warns_over_1g_reclaimable(machine):
    p, _ = machine(docker='{"Reclaimable":"1.5GB (100%)","Type":"Images"}\n'
                          '{"Reclaimable":"426B","Type":"Build Cache"}\n'
                          '{"Reclaimable":"9GB (100%)","Type":"Local Volumes"}\n')
    assert "warn  docker    9.8G reclaimable (local volumes 8.4G, images 1.4G, build cache 426B)" \
        in p.stdout
    assert "docker image prune -a and docker builder prune" in p.stdout
    assert "volume prune" not in p.stdout


def test_docker_small_reclaimable_is_ok(machine):
    p, _ = machine()
    assert "ok    docker    11.9M reclaimable (images 11.9M)" in p.stdout


@pytest.mark.parametrize("missing, output, why", [
    (("docker",), "", "docker not found"),
    ((), "", "docker daemon not reachable")])
def test_docker_not_installed_or_not_running_is_skipped(machine, missing, output, why):
    p, _ = machine(missing=missing, docker=output)
    assert f"skip  docker    {why}" in p.stdout
    assert p.returncode == 0


def test_docker_unreadable_output_is_an_error(machine):
    p, _ = machine(docker='{"Reclaimable":"lots","Type":"Images"}\n')
    assert "ERR   docker    cannot read size 'lots'" in p.stdout
    assert p.returncode == 3


def caches(tmp_path, **sizes_g):
    """Make cache dirs under the fake $HOME; returns the matching du output."""
    paths = {"uv": ".cache/uv", "pixi": ".cache/rattler", "micromamba": "micromamba/pkgs"}
    out = ""
    for tool, size in sizes_g.items():
        d = tmp_path / "home" / paths[tool]
        d.mkdir(parents=True)
        out += f"{int(size * G)}\t{d}\n"
    return out


def test_caches_ok_while_home_has_room(machine, tmp_path):
    du = caches(tmp_path, uv=20, pixi=2)
    p, _ = machine(**{"du-caches": du})
    assert "ok    caches    22.0G (uv 20.0G, pixi 2.0G); /home 65% used" in p.stdout


def test_caches_warn_when_home_is_full_and_one_is_big(machine, tmp_path):
    du = caches(tmp_path, uv=20, micromamba=15, pixi=2)
    p, _ = machine(df=df(("/", 28 * G, 10 * G, 30), ("/home", 425 * G, 40 * G, 13)),
                   **{"du-caches": du})
    assert "warn  caches    37.0G (uv 20.0G, micromamba 15.0G, pixi 2.0G); /home 91% used" in p.stdout
    assert "fix: uv cache prune; micromamba clean -a" in p.stdout


def test_no_caches_is_ok(machine, tmp_path):
    p, calls = machine()
    assert "ok    caches    no known caches" in p.stdout
    assert str(tmp_path / "home") not in calls  # nothing to measure, no du


def test_caches_without_du_sizes_is_an_error(machine, tmp_path):
    caches(tmp_path, uv=1)
    p, _ = machine(**{"du-caches": ""})
    assert "ERR   caches    du printed no size for some caches" in p.stdout


def test_json_is_the_only_output(machine):
    p, _ = machine("--json", "--packages", **{"dpkg-query": "iU  zstd\n"})
    data = json.loads(p.stdout)  # fails if anything else is on stdout
    assert p.returncode == 2
    assert data["worst"] == "crit"
    dpkg = [c for c in data["checks"] if c["check"] == "dpkg"]
    assert dpkg == [{"check": "dpkg", "level": "crit", "message": "1 packages not configured: zstd",
                     "fix": "sudo dpkg --configure -a && sudo apt-get -f install"}]
    assert data["packages"] == {"unused": [], "recent_skipped": 0}


def test_json_quiet_and_skipped_packages(machine):
    p, _ = machine("--json", "-q", "--packages", missing=("apt-mark",))
    data = json.loads(p.stdout)
    assert data["checks"] == [] and data["worst"] == "ok"
    assert data["packages"] == {"skipped": "apt-mark not found"}


def test_agent_gets_the_full_report_and_read_only_tools(machine, tmp_path):
    p, calls = machine("--agent", "-q")
    assert p.returncode == 7  # claude's exit status
    call = calls[calls.index("claude -p "):]  # the prompt spans lines
    assert call.startswith("claude -p The text after this line is the output of storage-doctor")
    assert call.endswith("which are guesses.\n --tools Read,Glob,Grep\n")
    sent = (tmp_path / "claude.stdin").read_text()
    assert "ok    dpkg      all packages configured" in sent  # -q is ignored
    assert "Large packages not used since install" in sent    # --packages is implied


@pytest.mark.parametrize("args", [["--agent", "--json"], ["--agent", "--notify"]])
def test_agent_does_not_combine(machine, args):
    p, _ = machine(*args)
    assert p.returncode == 64
