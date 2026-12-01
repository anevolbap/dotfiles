"""Shared parts of the *-doctor scripts (sleep-doctor, storage-doctor).

Each doctor imports it from its own directory, which is ~/.local/bin once
`make local` has linked them.  A doctor that cannot import it must exit 3
(a doctor could not run), not 1, which its timer would count as success.
"""

import argparse
import contextlib
import os
import re
import shutil
import subprocess
import sys
from pathlib import Path

EX_USAGE = 64  # bad command line; 2 is taken by "critical"
TIMEOUT = 60


class Missing(Exception):
    """A tool is not installed: the check that needs it is skipped."""


class Broken(Exception):
    """A tool ran but its output cannot be trusted: the check is an error."""


def run(cmd, timeout=TIMEOUT):
    """Return the stdout of cmd, run with LC_ALL=C.

    The exit status is ignored on purpose: du exits 1 whenever one directory
    is unreadable, which is normal.  Callers must treat output they cannot
    parse as Broken, never as "nothing found".
    """
    env = dict(os.environ, LC_ALL="C")
    try:
        p = subprocess.run(cmd, capture_output=True, text=True, errors="surrogateescape",
                           check=False, env=env, timeout=timeout)
    except FileNotFoundError:
        raise Missing(f"{cmd[0]} not found") from None
    except subprocess.TimeoutExpired:
        raise Broken(f"{cmd[0]} timed out after {timeout}s") from None
    return p.stdout


def read(path, default=""):
    try:
        return Path(path).read_text().strip()
    except OSError:
        return default


class Parser(argparse.ArgumentParser):
    """ArgumentParser that exits 64 on a bad command line instead of 2."""

    def error(self, message):
        self.print_usage(sys.stderr)
        self.exit(EX_USAGE, f"{self.prog}: error: {message}\n")


def notify(app, summary, body, urgent=False):
    """Desktop notification.  Never fails the run: no display is not an error."""
    with contextlib.suppress(Missing, Broken):
        run(["notify-send", "-u", "critical" if urgent else "normal", "-a", app, summary, body])


def machine_context():
    """One line describing the machine, so the agent does not have to ask."""
    distro = ""
    for line in read("/etc/os-release").splitlines():
        if line.startswith("PRETTY_NAME="):
            distro = line.split("=", 1)[1].strip('"')
    modules = read("/proc/modules")
    drivers = [d for d in ("amdgpu", "i915", "nouveau", "nvidia")
               if re.search(rf"^{d} ", modules, re.M)]
    return ", ".join([
        distro or "unknown distro",
        f"kernel {read('/proc/sys/kernel/osrelease')}",
        os.environ.get("XDG_CURRENT_DESKTOP", "unknown desktop"),
        os.environ.get("XDG_SESSION_TYPE", "unknown session type"),
        f"gpu driver {'/'.join(drivers) or 'unknown'}",
    ])


def ask_agent(prompt, report, claude_args=()):
    """Hand the report to claude -p and let its answer go straight to the terminal."""
    claude = shutil.which("claude")
    if not claude:
        print(report)
        sys.exit("claude is not on PATH, so the report above went nowhere")
    # The prompt goes right after -p: options like --allowedTools take a list
    # and would swallow a prompt placed after them.
    return subprocess.run([claude, "-p", prompt, *claude_args], input=report,
                          text=True, check=False).returncode
