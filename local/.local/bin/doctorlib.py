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
import textwrap
from pathlib import Path

EX_USAGE = 64  # bad command line; 2 is taken by "critical"
TIMEOUT = 60

# Result levels.  The exit status is the worst level; skip counts as ok.
SKIP, OK, WARN, CRIT, ERROR = -1, 0, 1, 2, 3
LABEL = {SKIP: "skip", OK: "ok", WARN: "warn", CRIT: "CRIT", ERROR: "ERR"}
JSON_LEVEL = {SKIP: "skip", OK: "ok", WARN: "warn", CRIT: "crit", ERROR: "error"}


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


def check_name(fn):
    return fn.__name__.removeprefix("check_").replace("_", "-")


def summary(fn):
    return fn.__doc__.strip().splitlines()[0]


def run_check(fn, args, prog):
    """Rows of (level, name, message, fix) for one check.  Never raises."""
    name = check_name(fn)
    try:
        rows = fn(args)
    except Missing as e:
        return [(SKIP, name, str(e), None)]
    except Broken as e:
        return [(ERROR, name, str(e), f"run: {prog} --only {name}")]
    except Exception as e:  # a bug in the doctor: report it, keep the other checks
        return [(ERROR, name, f"{type(e).__name__}: {e}", f"run: {prog} --only {name}")]
    if not rows:
        return [(ERROR, name, "check returned nothing", None)]
    return [(level, name, msg, fix) for level, msg, fix in rows]


def worst(results):
    return max([OK, *(r[0] for r in results)])


def print_list(checks):
    """--list: the full docstring of every check."""
    for fn in checks:
        doc = textwrap.dedent(fn.__doc__).strip().splitlines()
        print(f"{check_name(fn)}: {doc[0]}")
        print("\n".join(f"    {l}" if l else "" for l in doc[1:]).rstrip())
        print()


def names_type(checks):
    """The argparse type of --only and --skip: a comma list of check names."""
    def names(text):
        known = [check_name(fn) for fn in checks]
        picked = [n.strip() for n in text.split(",") if n.strip()]
        unknown = [n for n in picked if n not in known]
        if unknown or not picked:
            raise argparse.ArgumentTypeError(
                f"unknown check {', '.join(unknown) or repr(text)}; choose from {', '.join(known)}")
        return picked
    return names


def print_rows(results, quiet):
    for level, name, msg, fix in results:
        if quiet and level <= OK:
            continue
        print(f"{LABEL[level]:<4}  {name:<9} {msg}")
        if fix:
            print(f"{'':16}fix: {fix}")


def json_report(results, quiet):
    """The report as a dict, for json.dump; a doctor may add its own keys."""
    return {
        "worst": JSON_LEVEL[worst(results)],
        "checks": [{"check": name, "level": JSON_LEVEL[level], "message": msg, "fix": fix}
                   for level, name, msg, fix in results if not (quiet and level <= OK)],
    }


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
