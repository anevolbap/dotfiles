"""Tests for system/apt/apt-space-guard and its apt.conf line.

The guard reads apt's version 2 hook input on stdin.  dpkg-deb, dpkg-query
and df are fakes first on PATH that answer from JSON files, so each test
describes the transaction and the free space.
"""

import json
import os
import re
import subprocess
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[1] / "system/apt"
GUARD = ROOT / "apt-space-guard"
CONF = ROOT / "99apt-space-guard"
M = 1024 ** 2

FAKE = r"""#!/usr/bin/env python3
import json, os, sys
name, args = os.path.basename(sys.argv[0]), sys.argv[1:]
state = json.load(open(os.path.join(os.environ["FAKE_DIR"], "state.json")))
if name in state.get("fail", []):
    sys.exit(2)
if name == "dpkg-deb":
    print(state["debs"][os.path.basename(args[1])])
elif name == "dpkg-query":
    print(state["installed"].get(args[-1], ""))
elif name == "df":
    print("Avail")
    print(state["free"])
"""


def hook_input(*actions, config=()):
    """apt's version 2 input: config lines, a blank line, one line per action."""
    lines = ["VERSION 2", "APT::Architecture=amd64", *config, ""]
    lines += [f"{pkg} {old} < {new} {action}" for pkg, old, new, action in actions]
    return "\n".join(lines) + "\n"


@pytest.fixture
def guard(tmp_path):
    for name in ("dpkg-deb", "dpkg-query", "df"):
        f = tmp_path / name
        f.write_text(FAKE)
        f.chmod(0o755)

    def run(stdin, free, debs=None, installed=None, fail=()):
        """debs: {file: KiB}; installed: {package: KiB}; free: bytes on /."""
        state = {"debs": debs or {}, "installed": installed or {}, "free": free,
                 "fail": list(fail)}
        (tmp_path / "state.json").write_text(json.dumps(state))
        env = dict(os.environ, FAKE_DIR=str(tmp_path), PATH=f"{tmp_path}:{os.environ['PATH']}")
        return subprocess.run([str(GUARD)], input=stdin, capture_output=True, text=True, env=env)

    return run


def deb(pkg, old="-", size_name=None):
    return (pkg, old, "1.0", f"/var/cache/apt/archives/{size_name or pkg}_1.0_amd64.deb")


def test_transaction_that_fits_passes_quietly(guard):
    p = guard(hook_input(deb("zstd")), free=2000 * M, debs={"zstd_1.0_amd64.deb": 2000})
    assert (p.returncode, p.stderr) == (0, "")


def test_transaction_that_does_not_fit_stops_apt(guard):
    # The 2026-11-29 case: the openjdk unpack with almost nothing free.
    p = guard(hook_input(deb("openjdk-21-jre-headless", old="21.0.13")),
              free=300 * M, debs={"openjdk-21-jre-headless_1.0_amd64.deb": 199000},
              installed={"openjdk-21-jre-headless": 198000})
    assert p.returncode == 10
    assert "stopped apt before dpkg ran, nothing was changed" in p.stderr
    assert "only 300.0M free" in p.stderr
    assert "sudo apt -o StorageGuard::Disable=true" in p.stderr


def test_upgrade_counts_only_the_growth(guard):
    # 1G package replacing a 1G one: needs unpack room + margin, not 2G.
    stdin = hook_input(deb("big", old="0.9"))
    sizes = dict(debs={"big_1.0_amd64.deb": 1024 * 1024}, installed={"big": 1024 * 1024})
    assert guard(stdin, free=1300 * M, **sizes).returncode == 0
    assert guard(stdin, free=1200 * M, **sizes).returncode == 10


def test_configure_only_run_is_never_blocked(guard):
    # dpkg --configure -a style runs unpack nothing: never stop the repair.
    stdin = hook_input(("zstd", "1.5", "1.5", "**CONFIGURE**"), ("old", "1", "-", "**REMOVE**"))
    assert guard(stdin, free=0).returncode == 0


def test_disable_option_skips_the_guard(guard):
    stdin = hook_input(deb("zstd"), config=["StorageGuard::Disable=true"])
    p = guard(stdin, free=0, debs={"zstd_1.0_amd64.deb": 2000})
    assert p.returncode == 0
    assert "skipped (StorageGuard::Disable)" in p.stderr


@pytest.mark.parametrize("stdin, fail", [
    (hook_input(deb("zstd")), ["dpkg-deb"]),           # tool fails
    (hook_input(deb("zstd")), ["df"]),                 # no free space figure
    ("/var/cache/apt/archives/zstd.deb\n", []),       # version 1 input
    ("", []),                                          # nothing at all
])
def test_its_own_problems_never_block_apt(guard, stdin, fail):
    p = guard(stdin, free=0, debs={"zstd_1.0_amd64.deb": 2000}, fail=fail)
    assert p.returncode == 0
    assert "could not check, letting apt go on" in p.stderr


def conf_command():
    m = re.search(r'Pre-Install-Pkgs \{ "(.+)"; \};', CONF.read_text())
    assert m
    return m.group(1)


@pytest.mark.parametrize("status, apt_goes_on", [(0, True), (10, False), (1, True), (127, True)])
def test_conf_line_stops_apt_only_on_exit_10(tmp_path, status, apt_goes_on):
    # apt runs the line with /bin/sh and aborts when it fails.
    stub = tmp_path / "apt-space-guard"
    if status != 127:  # 127: the script was removed but the conf stayed
        stub.write_text(f"#!/bin/sh\nexit {status}\n")
        stub.chmod(0o755)
    line = conf_command().replace("/usr/local/sbin/apt-space-guard", str(stub))
    assert (subprocess.run(["/bin/sh", "-c", line], capture_output=True).returncode == 0) \
        == apt_goes_on


def test_conf_asks_for_protocol_version_2():
    assert 'DPkg::Tools::Options::/usr/local/sbin/apt-space-guard::Version "2";' in CONF.read_text()
    assert conf_command().startswith("/usr/local/sbin/apt-space-guard ")


def test_margin_option_can_force_a_block(guard):
    # How to test the installed hook without filling the disk.
    stdin = hook_input(deb("zstd"), config=["StorageGuard::MarginMB=10000000"])
    p = guard(stdin, free=20000 * M, debs={"zstd_1.0_amd64.deb": 2000})
    assert p.returncode == 10
    assert "margin 9.5T" in p.stderr
