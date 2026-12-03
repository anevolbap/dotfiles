"""Tests for local/.local/bin/claude-branch-check, the Bash PreToolUse hook.

The hook reads the Claude Code hook JSON on stdin and exits 2 to block the
call. Each test runs the real script, so it checks the same contract Claude
Code sees.
"""

import json
import os
import subprocess
from pathlib import Path

import pytest

HOOK = Path(__file__).resolve().parents[1] / "local/.local/bin/claude-branch-check"


def run_hook(command, cwd, **env):
    payload = {"tool_name": "Bash", "tool_input": {"command": command}, "cwd": str(cwd)}
    environ = {k: v for k, v in os.environ.items() if k != "PR_SHEPHERD_RUN"} | env
    return subprocess.run(
        ["python3", str(HOOK)], input=json.dumps(payload), capture_output=True, text=True,
        env=environ,
    )


def git(repo, *args):
    subprocess.run(["git", "-C", str(repo), *args], check=True, capture_output=True)


@pytest.fixture
def repo(tmp_path):
    git(tmp_path, "init", "-q", "-b", "main")
    return tmp_path


@pytest.mark.parametrize(
    "command",
    [
        "git add -A",
        "git add --all",
        "git add .",
        "git add -u",
        "git add --update",
        "git -C /repo add -A",
        "cd /repo && git add -A && git commit -m x",
        "git commit -a -m x",
        "git commit -am x",
        "git commit --all -m x",
        "git add -Av",
        "git add -vA",
        "git add ./",
        "git add :/",
        "git --no-pager add -A",
        "git -c core.quotepath=off add .",
    ],
)
def test_blocks_staging_everything(command, tmp_path):
    result = run_hook(command, tmp_path)
    assert result.returncode == 2
    assert "explicit paths" in result.stderr


@pytest.mark.parametrize(
    "command",
    [
        "git add src/a.py tests/b.py",
        "git add .gitignore",
        "git add -p src/a.py",
        "git add ./src/a.py",
        "git add -v src/a.py",
        "git commit --amend --no-edit",
        'git commit -m "never use git add -A"',
        "git status",
    ],
)
def test_allows_explicit_staging(command, tmp_path):
    # tmp_path is not a git repository, so commits skip the branch check.
    assert run_hook(command, tmp_path).returncode == 0


def test_blocks_commit_on_shared_branch(repo):
    result = run_hook("git commit -m x", repo)
    assert result.returncode == 2
    assert "shared branch 'main'" in result.stderr


def test_allows_commit_on_feature_branch(repo):
    git(repo, "checkout", "-q", "-b", "feat/x")
    result = run_hook("git commit -m x", repo)
    assert result.returncode == 0
    assert "feat/x" in result.stdout


@pytest.mark.parametrize(
    "command",
    [
        "git -c user.name=x commit -m x",
        "git --no-pager commit -m x",
        "git -C {repo} --no-pager commit -m x",
        "git -c 'user.name=a b' commit -m x",
        "git merge feat/x",
        "git cherry-pick abc123",
        "git revert abc123",
        "git am fix.patch",
        "git commit-graph write && git commit -m x",
    ],
)
def test_blocks_commits_on_shared_branch_in_any_form(command, repo):
    result = run_hook(command.format(repo=repo), repo)
    assert result.returncode == 2
    assert "shared branch 'main'" in result.stderr


@pytest.mark.parametrize(
    "command",
    ["git merge-base main HEAD", "git merge --abort", "git cherry-pick --quit", "git status"],
)
def test_allows_reads_and_aborts_on_shared_branch(command, repo):
    assert run_hook(command, repo).returncode == 0


def test_fast_forward_merge_on_shared_branch_is_allowed_by_hand(repo):
    # Moving main to a commit that exists makes no new commit.
    assert run_hook("git merge --ff-only feat/x", repo).returncode == 0
    assert run_hook(f"git -C {repo} merge -q --ff-only upstream/main", repo).returncode == 0


def test_fast_forward_merge_on_shared_branch_is_blocked_in_a_run(repo):
    result = run_hook("git merge --ff-only feat/x", repo, PR_SHEPHERD_RUN="1")
    assert result.returncode == 2


def test_fast_forward_does_not_cover_a_commit_after_it(repo):
    result = run_hook("git merge --ff-only feat/x && git commit -m y", repo)
    assert result.returncode == 2
