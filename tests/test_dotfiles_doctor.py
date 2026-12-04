"""Tests for local/.local/bin/dotfiles-doctor and git-hooks/pre-push.

Each test builds a small git repo shaped like the dotfiles repo and a fake
HOME with the overlay lists.  Every secret and private value here is made up
and put together at run time, so this file never matches its own checks.
"""

import json
import os
import shutil
import subprocess
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[1]
SCRIPT = ROOT / "local/.local/bin/dotfiles-doctor"
HOOK = ROOT / "git-hooks/pre-push"
NOREPLY = "1+someone@users.noreply.github.com"
TOKEN = "gh" + "p_" + "Q" * 36
FEED = "https://" + "feeds.example.org/made-up.xml"
TERM = "Zorblax" + "Corp"


@pytest.fixture
def env(tmp_path):
    home = tmp_path / "home"
    (home / ".emacs.d").mkdir(parents=True)
    (home / ".emacs.d/rss-feeds").write_text(f'(\n ("{FEED}" news)\n)\n')
    (home / ".config/dotfiles-doctor").mkdir(parents=True)
    (home / ".config/dotfiles-doctor/private-terms").write_text(f"# work\n{TERM.lower()}\n")
    gitconfig = tmp_path / "gitconfig"
    gitconfig.write_text(f"[user]\n\tname = Someone\n\temail = {NOREPLY}\n"
                         "[init]\n\tdefaultBranch = main\n")
    return dict(os.environ, HOME=str(home), GIT_CONFIG_GLOBAL=str(gitconfig),
                GIT_CONFIG_NOSYSTEM="1")


def git(repo, env, *args):
    return subprocess.run(["git", "-C", str(repo), *args], env=env, check=True,
                          capture_output=True, text=True).stdout.strip()


def commit(repo, env, files, msg="change", email=None):
    for name, text in files.items():
        (repo / name).parent.mkdir(parents=True, exist_ok=True)
        (repo / name).write_text(text)
        git(repo, env, "add", name)
    if email:
        env = dict(env, GIT_AUTHOR_EMAIL=email, GIT_COMMITTER_EMAIL=email)
    git(repo, env, "commit", "-q", "-m", msg)
    return git(repo, env, "rev-parse", "HEAD")


@pytest.fixture
def repo(tmp_path, env):
    """A clean repo whose main is also origin/main."""
    r = tmp_path / "repo"
    r.mkdir()
    git(r, env, "init", "-q")
    commit(r, env, {
        "README.md": "- `tool`: does a thing.\n- tool.timer runs it.\n",
        "local/.local/bin/tool": "#!/bin/bash\necho hi\n",
        "local/.config/systemd/user/tool.timer": "[Timer]\n",
    }, "first")
    git(r, env, "update-ref", "refs/remotes/origin/main", "HEAD")
    return r


def doctor(repo, env, *args):
    return subprocess.run([str(SCRIPT), "--repo", str(repo), *args], env=env,
                          capture_output=True, text=True)


FAST = "secrets,private,refs,emails,untracked,readme"


def test_clean_repo_is_ok(repo, env):
    p = doctor(repo, env, "--only", FAST)
    assert p.returncode == 0, p.stdout + p.stderr
    assert "CRIT" not in p.stdout and "warn" not in p.stdout


def test_secret_in_commit_is_crit_and_not_printed(repo, env):
    sha = commit(repo, env, {"conf/x.txt": f"a\ntoken = {TOKEN}\n"})
    p = doctor(repo, env, "--only", "secrets")
    assert p.returncode == 2
    assert f"github-token at {sha[:7]} conf/x.txt:2" in p.stdout
    assert TOKEN not in p.stdout


def test_secret_in_commit_message(repo, env):
    commit(repo, env, {"a.txt": "a\n"}, msg="fix\n\nsee https://claude.ai/code/" + "session_01abc")
    p = doctor(repo, env, "--only", "secrets")
    assert p.returncode == 2 and "claude-session at" in p.stdout and "message:3" in p.stdout


def test_secret_in_untracked_file(repo, env):
    (repo / "notes.txt").write_text(TOKEN + "\n")
    p = doctor(repo, env, "--only", "secrets,untracked")
    assert "github-token at tree notes.txt:1" in p.stdout
    assert "1 untracked: notes.txt" in p.stdout


def test_feed_in_message_names_the_list_line_not_the_url(repo, env):
    commit(repo, env, {"a.txt": "a\n"}, msg=f"add {FEED}")
    p = doctor(repo, env, "--only", "private")
    assert p.returncode == 2
    assert "feed rss-feeds:2 at" in p.stdout
    assert FEED not in p.stdout


def test_feed_matches_with_another_scheme(repo, env):
    commit(repo, env, {"a.txt": FEED.replace("https://", "http://") + "\n"})
    p = doctor(repo, env, "--only", "private")
    assert p.returncode == 2 and "feed rss-feeds:2 at" in p.stdout


def test_leak_added_in_a_merge_resolution(repo, env):
    git(repo, env, "checkout", "-q", "-b", "side")
    commit(repo, env, {"side.txt": "side\n"})
    git(repo, env, "checkout", "-q", "main")
    commit(repo, env, {"main.txt": "main\n"})
    git(repo, env, "merge", "-q", "--no-commit", "side")
    (repo / "fix.txt").write_text(TOKEN + "\n")
    git(repo, env, "add", "fix.txt")
    git(repo, env, "commit", "-q", "-m", "merge side")
    p = doctor(repo, env, "--only", "secrets", "--revs", git(repo, env, "rev-parse", "HEAD"))
    assert p.returncode == 2 and "fix.txt:1" in p.stdout


def test_private_term_matches_without_case(repo, env):
    commit(repo, env, {"emacs/x.el": f"(defun {TERM.upper()}-login ())\n"})
    p = doctor(repo, env, "--only", "private")
    assert p.returncode == 2 and "term private-terms:2 at" in p.stdout
    assert TERM.upper() not in p.stdout


def test_private_skipped_without_lists(repo, env):
    shutil.rmtree(Path(env["HOME"]))
    Path(env["HOME"]).mkdir()
    p = doctor(repo, env, "--only", "private")
    assert p.returncode == 0 and p.stdout.startswith("skip")


def test_unrelated_branch_is_crit(repo, env):
    git(repo, env, "checkout", "-q", "--orphan", "old")
    commit(repo, env, {"old.txt": "old\n"})
    git(repo, env, "checkout", "-q", "main")
    p = doctor(repo, env, "--only", "refs")
    assert p.returncode == 2 and "heads/old shares no history with origin/main" in p.stdout


def test_extra_remote_branch_and_original_refs_warn(repo, env):
    git(repo, env, "update-ref", "refs/remotes/origin/stray", "HEAD")
    git(repo, env, "update-ref", "refs/original/refs/heads/main", "HEAD")
    p = doctor(repo, env, "--only", "refs")
    assert p.returncode == 1
    assert "remote branch origin/stray" in p.stdout
    assert "original/refs/heads/main left by a history rewrite" in p.stdout


def test_refs_skipped_without_origin_main(repo, env):
    git(repo, env, "update-ref", "-d", "refs/remotes/origin/main")
    p = doctor(repo, env, "--only", "refs")
    assert p.returncode == 0 and p.stdout.startswith("skip")


def test_other_email_is_crit_and_not_printed(repo, env):
    sha = commit(repo, env, {"a.txt": "a\n"}, email="someone@mail.example")
    p = doctor(repo, env, "--only", "emails")
    assert p.returncode == 2 and f"{sha[:7]} has an author" in p.stdout
    assert "mail.example" not in p.stdout


def test_tracked_backup_file_warns(repo, env):
    commit(repo, env, {"emacs/init.el~": "x\n"})
    p = doctor(repo, env, "--only", "untracked")
    assert p.returncode == 1 and "tracked backup files: emacs/init.el~" in p.stdout


def test_readme_missing_script_and_unit(repo, env):
    commit(repo, env, {"local/.local/bin/new-tool": "#!/bin/bash\n",
                       "local/.config/systemd/user/new.path": "[Path]\n"})
    p = doctor(repo, env, "--only", "readme")
    assert p.returncode == 1 and "not in README: new-tool, new.path" in p.stdout


def test_syntax_errors_warn(repo, env):
    commit(repo, env, {"local/.local/bin/bad-sh": "#!/bin/bash\nif then\n",
                       "local/.local/bin/bad-py": "#!/usr/bin/env python3\ndef (:\n"})
    p = doctor(repo, env, "--only", "syntax")
    assert p.returncode == 1
    assert "local/.local/bin/bad-sh" in p.stdout and "local/.local/bin/bad-py" in p.stdout


@pytest.mark.skipif(not shutil.which("emacs"), reason="needs emacs")
def test_syntax_unbalanced_lisp(repo, env):
    commit(repo, env, {"emacs/x.el": "(defun x ()\n"})
    p = doctor(repo, env, "--only", "syntax")
    assert p.returncode == 1 and "emacs/x.el" in p.stdout


@pytest.mark.skipif(not shutil.which("emacs"), reason="needs emacs")
def test_tangle(repo, env):
    org = ("#+property: header-args:emacs-lisp :tangle yes\n"
           "* A\n#+begin_src emacs-lisp\n(setq a 1)\n#+end_src\n")
    commit(repo, env, {"emacs/settings.org": org, "emacs/settings.el": "(setq a 1)\n"})
    assert doctor(repo, env, "--only", "tangle").returncode == 0
    (repo / "emacs/settings.el").write_text("(setq a 2)\n")
    p = doctor(repo, env, "--only", "tangle")
    assert p.returncode == 1 and "differs from tangled settings.org from code line 1" in p.stdout


def test_revs_ignore_the_working_tree(repo, env):
    (repo / "notes.txt").write_text(TOKEN + "\n")
    head = git(repo, env, "rev-parse", "HEAD")
    p = doctor(repo, env, "--only", "secrets", "--revs", head)
    assert p.returncode == 0, p.stdout


def test_bad_rev_is_an_error_not_ok(repo, env):
    p = doctor(repo, env, "--only", "secrets", "--revs", "nosuchref")
    assert p.returncode == 3 and "ERR" in p.stdout


def test_json(repo, env):
    commit(repo, env, {"a.txt": TOKEN})
    out = json.loads(doctor(repo, env, "--only", "secrets", "--json").stdout)
    assert out["worst"] == "crit" and out["checks"][0]["check"] == "secrets"


def test_mark_reviewed(repo, env):
    p = doctor(repo, env, "--mark-reviewed")
    assert p.returncode == 0
    assert git(repo, env, "rev-parse", "refs/doctor/reviewed") == git(repo, env, "rev-parse", "HEAD")


def push(repo, env, *lines):
    return subprocess.run([str(HOOK)], cwd=repo, env=env, input="".join(lines),
                          capture_output=True, text=True)


def test_hook_passes_a_clean_push(repo, env):
    sha = commit(repo, env, {"a.txt": "a\n"})
    p = push(repo, env, f"refs/heads/main {sha} refs/heads/main {'0' * 40}\n")
    assert p.returncode == 0, p.stdout + p.stderr


def test_hook_stops_a_push_with_a_secret(repo, env):
    sha = commit(repo, env, {"a.txt": TOKEN})
    p = push(repo, env, f"refs/heads/main {sha} refs/heads/main {'0' * 40}\n")
    assert p.returncode == 1 and "push stopped" in p.stderr


def test_hook_stops_unrelated_history(repo, env):
    git(repo, env, "checkout", "-q", "--orphan", "old")
    sha = commit(repo, env, {"old.txt": "old\n"})
    p = push(repo, env, f"refs/heads/old {sha} refs/heads/main {'1' * 40}\n")
    assert p.returncode == 1 and "shares no history" in p.stdout


def test_hook_lets_a_delete_through(repo, env):
    p = push(repo, env, f"(delete) {'0' * 40} refs/heads/old {'1' * 40}\n")
    assert p.returncode == 0


def test_hook_stops_when_a_check_is_skipped(repo, env):
    shutil.rmtree(Path(env["HOME"]))
    Path(env["HOME"]).mkdir()
    sha = commit(repo, env, {"a.txt": "a\n"})
    p = push(repo, env, f"refs/heads/main {sha} refs/heads/main {'0' * 40}\n")
    assert p.returncode == 1 and "no private lists" in p.stdout


def test_hook_in_a_real_push(tmp_path, repo, env):
    remote = tmp_path / "remote.git"
    subprocess.run(["git", "init", "-q", "--bare", str(remote)], env=env, check=True)
    git(repo, env, "remote", "add", "origin", str(remote))
    (repo / ".git/hooks/pre-push").symlink_to(HOOK)
    ok = subprocess.run(["git", "-C", str(repo), "push", "-q", "origin", "main"], env=env,
                        capture_output=True, text=True)
    assert ok.returncode == 0, ok.stderr
    commit(repo, env, {"a.txt": TOKEN})
    bad = subprocess.run(["git", "-C", str(repo), "push", "-q", "origin", "main"], env=env,
                         capture_output=True, text=True)
    assert bad.returncode != 0 and "push stopped" in bad.stderr
    assert git(repo, env, "rev-parse", "main") != subprocess.run(
        ["git", "-C", str(remote), "rev-parse", "main"], capture_output=True, text=True).stdout.strip()


def test_agent_sends_report_and_new_commits(tmp_path, repo, env):
    fakebin = tmp_path / "fakebin"
    fakebin.mkdir()
    (fakebin / "claude").write_text(
        "#!/bin/bash\nprintf '%s\\n' \"$@\" > \"$FAKE_DIR/claude.args\"\n"
        "cat > \"$FAKE_DIR/claude.stdin\"\nexit 7\n")
    (fakebin / "claude").chmod(0o755)
    env = dict(env, PATH=f"{fakebin}:{env['PATH']}", FAKE_DIR=str(tmp_path))
    doctor(repo, env, "--mark-reviewed")
    commit(repo, env, {"emacs/new.el": "(setq new-thing t)\n"}, msg="add new thing")
    p = doctor(repo, env, "--only", "secrets", "--agent")
    assert p.returncode == 7  # claude's exit status
    args = (tmp_path / "claude.args").read_text()
    assert args.startswith("-p\nThe text after this line is the output of dotfiles-doctor")
    assert "--tools\nRead,Glob,Grep" in args
    sent = (tmp_path / "claude.stdin").read_text()
    assert "ok    secrets" in sent
    assert "commits refs/doctor/reviewed..HEAD" in sent
    assert "+(setq new-thing t)" in sent and "first" not in sent.split("---", 2)[-1]


def test_doctor_dispatches_dotfiles():
    p = subprocess.run([str(ROOT / "local/.local/bin/doctor"), "--help"], capture_output=True, text=True)
    assert "  dotfiles\n" in p.stdout
