"""orgwrite: the one way the scripts write an org file.

    from orgwrite import Refused, write
    did = write(path, change)

change(lines) gets the lines of the file as it is now and returns (new lines,
what it did), or raises Refused. write(path, change):

1. takes the lock of the file: TRACK_ENTRY_STATE (default
   ~/.local/state/track-entry), file <org file name>.lock. track-entry,
   issue-queue and wt-gc-org all take this lock, so they never write at the
   same time;
2. reads the file and calls change. Same lines: it returns, nothing written;
3. asks Emacs about the buffer of the file. Unsaved changes: Refused. No
   answer (emacsclient fails, times out or answers something else): Refused
   too, since unsaved changes cannot be ruled out;
4. reads the file again. Changed since step 2: Refused;
5. writes a temp file in the same folder (.<name>.<pid>.tmp, not *.org, so
   the agenda does not see it), gives it the mode of the file and renames it
   over the file;
6. reverts the Emacs buffer if it is still unmodified, so Emacs does not keep
   a stale copy. A failure here is ignored.

Refused means nothing was written. write returns what change did.
"""

import fcntl
import os
import subprocess

STATE = os.path.expanduser(os.environ.get("TRACK_ENTRY_STATE", "~/.local/state/track-entry"))


class Refused(Exception):
    pass


def elisp_string(s):
    return '"' + s.replace("\\", "\\\\").replace('"', '\\"') + '"'


def emacs(expr):
    """What emacsclient printed, without quotes; None when it failed."""
    try:
        r = subprocess.run(["emacsclient", "-e", expr], capture_output=True, text=True,
                           timeout=10)
    except (OSError, subprocess.SubprocessError):
        return None
    return r.stdout.strip().strip('"') if r.returncode == 0 else None


def buffer_state(path):
    """'modified', 'clean', 'none' when Emacs does not visit `path`, or None
    when Emacs does not answer."""
    state = emacs(f"(let ((b (find-buffer-visiting {elisp_string(path)}))) "
                  '(cond ((null b) "none") ((buffer-modified-p b) "modified") (t "clean")))')
    return state if state in ("modified", "clean", "none") else None


def revert(path):
    """Revert the buffer of `path`, only if it is still unmodified."""
    emacs(f"(let ((b (find-buffer-visiting {elisp_string(path)}))) "
          "(when (and b (not (buffer-modified-p b))) "
          "(with-current-buffer b (revert-buffer t t t)) t))")


def write(path, change):
    name = os.path.basename(path)
    real = os.path.realpath(path)
    os.makedirs(STATE, exist_ok=True)
    with open(os.path.join(STATE, f"{name}.lock"), "w") as lock:
        fcntl.flock(lock, fcntl.LOCK_EX)
        old = open(real).read()
        lines = old.split("\n")
        new, did = change(list(lines))
        if new == lines:
            return did
        state = buffer_state(path)
        if state == "modified":
            raise Refused(f"Emacs has unsaved changes in {name}, save it first")
        if state is None:
            raise Refused(f"Emacs did not answer about {name}, so it may hold unsaved "
                          "changes: not written")
        if open(real).read() != old:
            raise Refused(f"{name} changed during the update, run it again")
        tmp = os.path.join(os.path.dirname(real), f".{os.path.basename(real)}.{os.getpid()}.tmp")
        with open(tmp, "w") as f:
            f.write("\n".join(new))
        os.chmod(tmp, os.stat(real).st_mode & 0o7777)
        os.replace(tmp, real)
        if buffer_state(path) == "clean":
            revert(path)
    return did
