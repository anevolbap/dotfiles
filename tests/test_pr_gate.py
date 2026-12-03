"""Tests for local/.local/bin/pr-gate, the checks a branch passes before a push.

Each test builds real git repositories: a bare upstream with main and dev, a
clone of it, and linked worktrees on feature branches. A fake `gh` answers
`gh pr view` with FAKE_GH_BASE (and fails when it is unset). A fake `uv` logs
its cwd and arguments, then runs the shell code in FAKE_UV_RUN.
"""

import os
import subprocess
from datetime import date
from pathlib import Path

import pytest

SCRIPT = Path(__file__).resolve().parents[1] / "local/.local/bin/pr-gate"

FAKE_GH = """#!/bin/sh
if [ "$1 $2" = "pr view" ] && [ -n "$FAKE_GH_BASE" ]; then echo "$FAKE_GH_BASE"; exit 0; fi
echo "no pull requests found" >&2
exit 1
"""

FAKE_UV = """#!/bin/sh
echo "$(pwd -P)|$*" >> "$FAKE_DIR/uv.log"
eval "${FAKE_UV_RUN:-true}"
"""


def git(cwd, *args):
    return subprocess.run(["git", "-C", str(cwd), "-c", "user.name=t", "-c", "user.email=t@t",
                           *args], check=True, capture_output=True, text=True).stdout.strip()


def write(root, files):
    for name, text in files.items():
        path = Path(root) / name
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(text)


class Env:
    def __init__(self, tmp_path, remote="upstream"):
        self.dir = tmp_path
        seed = tmp_path / "seed"
        git(tmp_path, "init", "-q", "-b", "main", str(seed))
        write(seed, {"README.md": "x\n", "src/a.py": "a = 1\n", "tests/test_a.py": "",
                     "tests/test_old.py": "", ".pre-commit-config.yaml": "repos: []\n",
                     ".gitignore": "__pycache__/\n"})
        git(seed, "add", ".")
        git(seed, "commit", "-q", "-m", "init")
        git(seed, "checkout", "-q", "-b", "dev")
        write(seed, {"dev.py": "d = 1\n"})
        git(seed, "add", "dev.py")
        git(seed, "commit", "-q", "-m", "dev")
        git(seed, "checkout", "-q", "main")
        self.up = tmp_path / "up.git"
        git(tmp_path, "init", "-q", "--bare", str(self.up))
        git(seed, "push", "-q", str(self.up), "main", "dev")
        self.clone = tmp_path / "clone"
        git(tmp_path, "clone", "-q", "-o", remote, str(self.up), str(self.clone))
        # upstream main moves on after the branches start: not their change
        write(seed, {"other.py": "o = 1\n"})
        git(seed, "add", "other.py")
        git(seed, "commit", "-q", "-m", "other")
        git(seed, "push", "-q", str(self.up), "main")
        git(self.clone, "fetch", "-q", remote)
        self.remote = remote
        bin_dir = tmp_path / "bin"
        bin_dir.mkdir()
        for name, text in (("gh", FAKE_GH), ("uv", FAKE_UV)):
            (bin_dir / name).write_text(text)
            (bin_dir / name).chmod(0o755)
        self.env = dict(os.environ, PATH=f"{bin_dir}:{os.environ['PATH']}", FAKE_DIR=str(tmp_path))
        self.env.pop("FAKE_GH_BASE", None)

    def worktree(self, name="feat", base="main", files=None, delete=()):
        """A linked worktree on branch `name`, from the remote's `base`, with
        one commit that writes `files` and deletes `delete`."""
        path = self.clone / ".claude" / "worktrees" / name
        git(self.clone, "worktree", "add", "-q", "-b", name, str(path), f"{self.remote}/{base}")
        write(path, {"src/a.py": "a = 2\n", "tests/test_b.py": "", "docs/x.md": "x\n"}
              if files is None else files)
        for name in delete:
            git(path, "rm", "-q", name)
        git(path, "add", ".")
        git(path, "commit", "-q", "-m", "work")
        return path

    def run(self, cwd, expect=0, **extra):
        r = subprocess.run(["python3", str(SCRIPT)], cwd=cwd, env=dict(self.env, **extra),
                           capture_output=True, text=True, timeout=60)
        assert r.returncode == expect, r.stdout + r.stderr
        return r.stdout + r.stderr

    def uv_calls(self):
        path = self.dir / "uv.log"
        return path.read_text().splitlines() if path.exists() else []

    def marker(self, cwd):
        return self.clone / ".git" / "pr-gate" / git(cwd, "rev-parse", "HEAD")


@pytest.fixture
def env(tmp_path):
    return Env(tmp_path)


def test_gate_checks_the_changed_files_and_writes_a_marker(env):
    wt = env.worktree(delete=["tests/test_old.py"])
    sha = git(wt, "rev-parse", "HEAD")
    out = env.run(wt)
    assert out.strip().splitlines()[-1] == f"gate passed {sha}"
    real = os.path.realpath(wt)
    # Deleted files and upstream's own new commits are left out.
    assert env.uv_calls() == [
        f"{real}|run pre-commit run --files docs/x.md src/a.py tests/test_b.py",
        f"{real}|run pytest -x -q tests/test_b.py"]
    text = env.marker(wt).read_text()
    assert date.today().isoformat() in text
    assert "uv run pre-commit run --files docs/x.md src/a.py tests/test_b.py" in text
    assert "uv run pytest -x -q tests/test_b.py" in text


def test_without_pre_commit_config_or_tests_less_runs(env):
    wt = env.worktree(files={"src/a.py": "a = 3\n"}, delete=[".pre-commit-config.yaml"])
    sha = git(wt, "rev-parse", "HEAD")
    assert f"gate passed {sha}" in env.run(wt)
    assert env.uv_calls() == []
    assert env.marker(wt).exists()


def test_test_files_are_found_by_name_or_folder(env):
    wt = env.worktree(files={"pkg/test_x.py": "", "pkg/tests/helpers.py": "",
                             "tests/data.csv": "1\n", "notes_test.txt": ""})
    env.run(wt)
    assert env.uv_calls()[-1].endswith("|run pytest -x -q pkg/test_x.py pkg/tests/helpers.py")


def test_pytest_that_collects_nothing_passes(env):
    wt = env.worktree(files={"tests/conftest.py": ""})
    env.run(wt, FAKE_UV_RUN='case "$*" in *pytest*) exit 5;; esac')
    assert env.marker(wt).exists()


def test_failing_check_prints_its_last_40_lines(env):
    wt = env.worktree()
    out = env.run(wt, expect=1, FAKE_UV_RUN="seq 1 50; exit 1")
    lines = out.strip().splitlines()
    assert "uv run pre-commit run --files docs/x.md src/a.py tests/test_b.py" in lines[0]
    assert lines[1:] == [str(n) for n in range(11, 51)]
    assert len(env.uv_calls()) == 1  # stops at the first failure
    assert not env.marker(wt).exists()


def test_dirty_worktree_is_refused(env):
    wt = env.worktree()
    (wt / "scratch.py").write_text("x\n")
    assert "uncommitted" in env.run(wt, expect=1)
    (wt / "scratch.py").unlink()
    (wt / "src" / "a.py").write_text("a = 9\n")
    assert "uncommitted" in env.run(wt, expect=1)
    assert env.uv_calls() == [] and not env.marker(wt).exists()


def test_checks_that_change_the_worktree_leave_no_marker(env):
    wt = env.worktree()
    out = env.run(wt, expect=1, FAKE_UV_RUN="echo 'b = 1' >> src/a.py")
    assert "changed the worktree" in out
    assert not env.marker(wt).exists()


def test_per_clone_script_replaces_the_defaults(env):
    wt = env.worktree()
    script = env.clone / ".git" / "pr-gate.sh"
    script.write_text('pwd -P > "$FAKE_DIR/script.cwd"\n')
    sha = git(wt, "rev-parse", "HEAD")
    assert f"gate passed {sha}" in env.run(wt)
    assert (env.dir / "script.cwd").read_text().strip() == os.path.realpath(wt)
    assert env.uv_calls() == []
    assert f"bash {script}" in env.marker(wt).read_text()
    env.marker(wt).unlink()
    script.write_text("echo broken; exit 3\n")
    out = env.run(wt, expect=1)
    assert f"bash {script}" in out and "broken" in out
    assert not env.marker(wt).exists()


def test_base_is_the_pr_base_when_gh_knows_it(env):
    wt = env.worktree(base="dev", files={"src/a.py": "a = 4\n"})
    env.run(wt, FAKE_GH_BASE="dev")
    assert env.uv_calls()[-1].endswith("|run pre-commit run --files src/a.py")
    env.marker(wt).unlink()
    env.run(wt)  # no PR: upstream/main, so dev's own commit counts too
    assert env.uv_calls()[-1].endswith("|run pre-commit run --files dev.py src/a.py")


def test_pr_base_missing_here_is_an_error(env):
    wt = env.worktree()
    assert "nope" in env.run(wt, expect=1, FAKE_GH_BASE="nope")
    assert not env.marker(wt).exists()


def test_origin_main_is_the_last_fallback(tmp_path):
    env = Env(tmp_path, remote="origin")
    wt = env.worktree(files={"src/a.py": "a = 5\n"})
    env.run(wt)
    assert env.uv_calls() == [f"{os.path.realpath(wt)}|run pre-commit run --files src/a.py"]


def test_marker_goes_to_the_common_dir_from_the_main_checkout(env):
    git(env.clone, "checkout", "-q", "-b", "local-work")
    write(env.clone, {"src/a.py": "a = 6\n"})
    git(env.clone, "commit", "-q", "-am", "local")
    out = env.run(env.clone / "src")  # from a subfolder
    assert f"gate passed {git(env.clone, 'rev-parse', 'HEAD')}" in out
    assert env.marker(env.clone).exists()
    assert env.uv_calls() == [f"{os.path.realpath(env.clone)}|run pre-commit run --files src/a.py"]


def test_outside_a_repository_it_fails(tmp_path):
    env = Env(tmp_path)
    (tmp_path / "plain").mkdir()
    assert "not in a git" in env.run(tmp_path / "plain", expect=1,
                                     GIT_CEILING_DIRECTORIES=str(tmp_path))
