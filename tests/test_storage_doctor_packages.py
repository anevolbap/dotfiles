"""Tests for storage-doctor --packages: the atime rules of unused_packages().

The script is loaded as a module so the scan can run against a fake dpkg
info directory, with file times set by hand.  run() is replaced, so the
package sizes and the manual list come from the test.
"""

import importlib.machinery
import importlib.util
import os
import sys
from pathlib import Path

import pytest

BIN = Path(__file__).resolve().parents[1] / "local/.local/bin"
DAY = 86400
NOW = 1_800_000_000
M = 1024  # dpkg sizes are in KiB, so 1024 of them is 1M


@pytest.fixture
def doctor(monkeypatch):
    monkeypatch.syspath_prepend(str(BIN))  # where doctorlib lives
    # A cached .pyc of the script could hide an edit made in the same second.
    monkeypatch.setattr(sys, "dont_write_bytecode", True)
    loader = importlib.machinery.SourceFileLoader("storage_doctor", str(BIN / "storage-doctor"))
    spec = importlib.util.spec_from_loader("storage_doctor", loader)
    assert spec
    module = importlib.util.module_from_spec(spec)
    loader.exec_module(module)
    return module


@pytest.fixture
def dpkg(tmp_path, doctor, monkeypatch):
    """Add fake packages; returns add(name, size_mb, installed_days_ago, files)."""
    info = tmp_path / "info"
    info.mkdir()
    sizes, manual = [], []

    def fake_run(cmd):
        if cmd[0] == "apt-mark":
            return "\n".join(manual)
        return "".join(f"{kib}\t{name}:amd64\n" for kib, name in sizes)

    monkeypatch.setattr(doctor, "run", fake_run)

    def add(name, size_mb, installed_days_ago, files, by_hand=False):
        """files: {relative path: days after install it was last read, or None}."""
        installed = NOW - installed_days_ago * DAY
        paths = []
        for rel, read_after in files.items():
            f = tmp_path / "root" / rel
            f.parent.mkdir(parents=True, exist_ok=True)
            f.write_text("x")
            atime = installed + (read_after or 0) * DAY
            os.utime(f, (atime, installed))
            paths.append(str(f))
        lst = info / f"{name}.list"
        lst.write_text("\n".join(paths) + "\n")
        os.utime(lst, (installed, installed))
        sizes.append((size_mb * M, name))
        if by_hand:
            manual.append(name)

    return add, str(info)


def scan(doctor, info):
    rows, recent = doctor.unused_packages(info_dir=info, now=NOW)
    return [name for _, name, _, _ in rows], recent


def test_package_never_read_since_install_is_listed(doctor, dpkg):
    add, info = dpkg
    add("wine", 600, 60, {"usr/bin/wine": None})
    assert scan(doctor, info) == (["wine"], 0)


def test_package_read_after_install_is_not_listed(doctor, dpkg):
    add, info = dpkg
    add("pandoc", 190, 60, {"usr/bin/pandoc": 20})
    assert scan(doctor, info) == ([], 0)


def test_read_within_grace_days_counts_as_the_install(doctor, dpkg):
    # A disk-wide scan the day after a big upgrade reads every file once.
    add, info = dpkg
    add("hashcat", 110, 60, {"usr/bin/hashcat": 1})
    assert scan(doctor, info) == (["hashcat"], 0)


def test_recently_installed_package_is_not_judged(doctor, dpkg):
    add, info = dpkg
    add("librewolf", 470, 5, {"usr/bin/librewolf": None})
    assert scan(doctor, info) == ([], 1)


def test_shared_library_reads_do_not_count_as_use(doctor, dpkg):
    # ldconfig reads every .so on each upgrade.
    add, info = dpkg
    add("libwine", 600, 60, {"usr/lib/libwine.so.1": 30, "usr/lib/wine/loader": None})
    assert scan(doctor, info) == (["libwine"], 0)


def test_small_packages_are_ignored(doctor, dpkg):
    add, info = dpkg
    add("tiny", 10, 60, {"usr/bin/tiny": None})
    assert scan(doctor, info) == ([], 0)


def test_rows_are_biggest_first_and_mark_manual(doctor, dpkg):
    add, info = dpkg
    add("small", 50, 60, {"usr/bin/small": None})
    add("big", 900, 60, {"usr/bin/big": None}, by_hand=True)
    rows, _ = doctor.unused_packages(info_dir=info, now=NOW)
    assert [(name, by_hand) for _, name, by_hand, _ in rows] == [("big", True), ("small", False)]
