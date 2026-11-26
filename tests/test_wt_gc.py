"""Tests for local/.local/bin/wt-gc, the worktree and branch cleaner.

Each test builds a repo whose origin (your fork) and upstream remotes are
local bare repos behind github.com URLs (url.*.insteadOf), and puts a fake
`gh` first on PATH. The fake reads PRs from prs.json and applies the real
`-q` filter with jq, so the script's ownership filters run as written.
"""

import json
import os
import subprocess
from pathlib import Path

import pytest

SCRIPT = Path(__file__).resolve().parents[1] / "local/.local/bin/wt-gc"
ME = "me"

FAKE_GH = r"""#!/usr/bin/env python3
import json, os, subprocess, sys
args = sys.argv[1:]
d = os.environ["FAKE_GH_DIR"]
with open(os.path.join(d, "calls"), "a") as f:
    f.write(" ".join(args) + "\n")
def opt(name):
    return args[args.index(name) + 1] if name in args else None
def jq(data):
    sys.stdout.write(subprocess.run(["jq", "-r", opt("-q")], input=json.dumps(data),
                                    capture_output=True, text=True, check=True).stdout)
prs = json.load(open(os.path.join(d, "prs.json")))
if args[:2] == ["api", "user"]:
    print(os.environ["FAKE_GH_LOGIN"])
elif args[:2] == ["pr", "list"]:
    jq([p for p in prs if p["headRefName"] == opt("--head")])
elif args[:2] == ["pr", "view"]:
    match = [p for p in prs if p["number"] == int(args[2])]
    if not match:
        sys.exit(1)
    jq(match[0])
else:
    sys.exit(2)
"""


@pytest.fixture
def env(tmp_path):
    """Repo with origin = github.com/me/proj and upstream = github.com/org/proj."""
    home = tmp_path / "home"
    home.mkdir()
    bin_dir = tmp_path / "bin"
    bin_dir.mkdir()
    (bin_dir / "gh").write_text(FAKE_GH)
    (bin_dir / "gh").chmod(0o755)
    gh_dir = tmp_path / "gh"
    gh_dir.mkdir()
    (gh_dir / "prs.json").write_text("[]")

    environ = {
        **os.environ,
        "HOME": str(home),
        "PATH": f"{bin_dir}:{os.environ['PATH']}",
        "FAKE_GH_DIR": str(gh_dir),
        "FAKE_GH_LOGIN": ME,
        "GIT_CONFIG_NOSYSTEM": "1",
        "GIT_AUTHOR_NAME": "t", "GIT_AUTHOR_EMAIL": "t@t",
        "GIT_COMMITTER_NAME": "t", "GIT_COMMITTER_EMAIL": "t@t",
    }
    for owner in ("me", "org"):
        bare = tmp_path / f"{owner}.git"
        subprocess.run(["git", "init", "-q", "--bare", "-b", "main", str(bare)], check=True)
        subprocess.run(["git", "config", "--file", str(home / ".gitconfig"),
                        f"url.{bare}.insteadOf", f"git@github.com:{owner}/proj.git"], check=True)

    repo = tmp_path / "repo"
    run_git = lambda *a: subprocess.run(["git", *a], cwd=repo, env=environ, check=True,
                                        capture_output=True, text=True).stdout.strip()
    repo.mkdir()
    run_git("init", "-q", "-b", "main")
    run_git("commit", "-q", "--allow-empty", "-m", "init")
    run_git("remote", "add", "origin", "git@github.com:me/proj.git")
    run_git("remote", "add", "upstream", "git@github.com:org/proj.git")
    run_git("push", "-q", "upstream", "main")
    run_git("push", "-q", "origin", "main")

    class Env:
        path = repo
        git = staticmethod(run_git)

        def branch(self, name, push=True):
            """Create branch NAME with one commit, push it to origin, return its sha."""
            self.git("branch", name, "main")
            self.git("checkout", "-q", name)
            self.git("commit", "-q", "--allow-empty", "-m", name)
            self.git("checkout", "-q", "main")
            if push:
                self.git("push", "-q", "origin", name)
            return self.git("rev-parse", name)

        def prs(self, *prs):
            (gh_dir / "prs.json").write_text(json.dumps([
                {"number": n, "state": s, "headRefName": b, "headRefOid": sha,
                 "headRepositoryOwner": {"login": owner},
                 "author": {"login": author[0] if author else owner}}
                for n, s, b, sha, owner, *author in prs
            ]))

        def wt_gc(self, *args):
            out = subprocess.run([str(SCRIPT), *args, str(repo)], env=environ,
                                 capture_output=True, text=True)
            assert out.returncode == 0, out.stderr
            return out.stdout

        def gh_calls(self):
            return (gh_dir / "calls").read_text().splitlines()

        def set_login(self, login):
            environ["FAKE_GH_LOGIN"] = login

    return Env()


def test_remote_lists_own_merged_branch(env):
    sha = env.branch("feat/a")
    env.prs((1, "MERGED", "feat/a", sha, ME))
    assert "push origin --delete feat/a   # PR #1 MERGED" in env.wt_gc("--remote")


def test_remote_skips_other_peoples_pr_with_same_name(env):
    # A copy of someone else's PR branch sits in your fork (the isofer case).
    sha = env.branch("isofer/plots")
    env.prs((2, "CLOSED", "isofer/plots", sha, "org", "isofer"))
    assert "--delete" not in env.wt_gc("--remote")


def test_remote_skips_pr_n_branch_owned_by_someone_else(env):
    sha = env.branch("pr-3")
    env.prs((3, "MERGED", "their-branch", sha, "someone"))
    assert "--delete" not in env.wt_gc("--remote")


def test_remote_skips_branch_moved_past_pr_head(env):
    sha = env.branch("feat/b")
    env.prs((4, "MERGED", "feat/b", "0" * 40, ME))
    assert sha != "0" * 40
    assert "--delete" not in env.wt_gc("--remote")


def test_remote_skips_branch_that_exists_on_upstream(env):
    sha = env.branch("release")
    env.git("push", "-q", "upstream", "release")
    env.prs((5, "MERGED", "release", sha, ME))
    assert "--delete" not in env.wt_gc("--remote")


def test_remote_refuses_origin_you_do_not_own(env):
    sha = env.branch("feat/c")
    env.prs((6, "MERGED", "feat/c", sha, "other"))
    env.set_login("other")
    out = env.wt_gc("--remote")
    assert "skip     origin me/proj is not owned by other" in out
    assert "--delete" not in out


def test_gh_calls_are_pinned_to_upstream(env):
    sha = env.branch("feat/d")
    env.prs((7, "MERGED", "feat/d", sha, ME))
    env.wt_gc("--remote")
    pr_calls = [c for c in env.gh_calls() if c.startswith("pr ")]
    assert pr_calls and all("-R org/proj" in c for c in pr_calls)


def test_apply_deletes_own_merged_local_branch(env):
    sha = env.branch("feat/e", push=False)
    env.prs((8, "MERGED", "feat/e", sha, ME))
    out = env.wt_gc("--apply")
    assert "branch   [feat/e] PR #8 MERGED" in out
    assert env.git("branch", "--list", "feat/e") == ""


def test_apply_keeps_local_branch_named_like_someone_elses_pr(env):
    sha = env.branch("fix/x", push=False)
    env.prs((9, "MERGED", "fix/x", sha, "someone"))
    env.wt_gc("--apply")
    assert env.git("branch", "--list", "fix/x") != ""


def test_apply_deletes_pr_n_review_checkout(env):
    sha = env.branch("pr-10", push=False)
    env.prs((10, "MERGED", "their-branch", sha, "someone"))
    env.wt_gc("--apply")
    assert env.git("branch", "--list", "pr-10") == ""


def test_worktree_of_someone_elses_pr_is_reported_not_removed(env, tmp_path):
    sha = env.branch("fix/y", push=False)
    wt = tmp_path / "wt-y"
    env.git("worktree", "add", "-q", str(wt), "fix/y")
    env.prs((11, "MERGED", "fix/y", sha, "someone"))
    out = env.wt_gc("--apply")
    assert f"no PR    {wt} [fix/y]" in out
    assert wt.is_dir()


def test_own_merged_worktree_is_removed(env, tmp_path):
    sha = env.branch("feat/z", push=False)
    wt = tmp_path / "wt-z"
    env.git("worktree", "add", "-q", str(wt), "feat/z")
    env.prs((12, "MERGED", "feat/z", sha, ME))
    out = env.wt_gc("--apply")
    assert f"merged   {wt} [feat/z] PR #12" in out
    assert not wt.exists()


def test_own_pr_pushed_to_upstream_counts_locally_but_not_remotely(env, tmp_path):
    # You pushed the branch to upstream and opened the PR from there.
    sha = env.branch("fix/w")
    wt = tmp_path / "wt-w"
    env.git("worktree", "add", "-q", str(wt), "fix/w")
    env.prs((13, "OPEN", "fix/w", sha, "org", ME))
    assert f"open     {wt} [fix/w] PR #13" in env.wt_gc()
    env.prs((13, "MERGED", "fix/w", sha, "org", ME))
    assert "--delete" not in env.wt_gc("--remote")


def summary(out):
    """Return the summary block: the lines from "-- summary" to the end."""
    lines = out.splitlines()
    return lines[next(i for i, l in enumerate(lines) if l.startswith("-- summary")):]


def test_dry_run_summary_counts_without_changing_anything(env, tmp_path):
    sha_a = env.branch("feat/a", push=False)
    wt = tmp_path / "wt-a"
    env.git("worktree", "add", "-q", str(wt), "feat/a")
    (wt / "blob").write_bytes(b"x" * 2_000_000)
    env.git("-C", str(wt), "config", "core.excludesFile", str(tmp_path / "ignore"))
    (tmp_path / "ignore").write_text("blob\n")
    sha_b = env.branch("feat/b", push=False)
    env.branch("feat/c", push=False)
    wt_c = tmp_path / "wt-c"
    env.git("worktree", "add", "-q", str(wt_c), "feat/c")
    env.prs((1, "MERGED", "feat/a", sha_a, ME), (2, "MERGED", "feat/b", sha_b, ME))

    block = summary(env.wt_gc())
    assert block[0] == "-- summary: 1 repos, dry run, nothing changed"
    assert block[1].startswith("   would remove 1 worktrees, ")
    assert block[1].endswith("(PRs #1)")
    assert "1.9MB" in block[1] or "2.0MB" in block[1]
    assert block[2] == "   would delete 2 local branches (PRs #1 #2)"
    assert block[3] == "   kept: 1 no PR"
    assert block[4] == "   run again with --apply to do it"
    assert wt.is_dir()
    assert env.git("branch", "--list", "feat/b") != ""


def test_apply_summary_reports_what_was_done(env, tmp_path):
    sha = env.branch("feat/a", push=False)
    wt = tmp_path / "wt-a"
    env.git("worktree", "add", "-q", str(wt), "feat/a")
    env.prs((1, "MERGED", "feat/a", sha, ME))
    block = summary(env.wt_gc("--apply"))
    assert block[0] == "-- summary: 1 repos, applied"
    assert block[1].startswith("   removed 1 worktrees, ")
    assert block[2] == "   deleted 1 local branches (PRs #1)"
    assert block[3] == "   kept: nothing"


def test_remote_summary_counts_merged_and_closed(env):
    sha_a = env.branch("feat/a")
    sha_b = env.branch("feat/b")
    env.prs((1, "MERGED", "feat/a", sha_a, ME), (2, "CLOSED", "feat/b", sha_b, ME))
    block = summary(env.wt_gc("--remote"))
    assert block[1] == "   to delete by hand: 2 origin branches (1 merged PRs, 1 closed PRs)"
    assert block[2] == "   closed PRs were never merged: check those branches first"


def test_wt_gc_org_ignores_summary(env, tmp_path):
    env.branch("feat/c", push=False)
    wt = tmp_path / "wt-c"
    env.git("worktree", "add", "-q", str(wt), "feat/c")
    out = env.wt_gc()
    org = SCRIPT.with_name("wt-gc-org")
    files = {k: tmp_path / f"{k}.org" for k in ("TASKS_ORG", "WORK_ORG")}
    for f in files.values():
        f.write_text("* Tasks to be reviewed\n* Inbox\n")
    subprocess.run([str(org)], input=out, text=True, check=True, capture_output=True,
                   env={**os.environ, **{k: str(v) for k, v in files.items()}})
    text = files["TASKS_ORG"].read_text()
    assert text.count("- [ ] ") == 1
    assert "no PR" in text and "kept:" not in text and "would remove" not in text
