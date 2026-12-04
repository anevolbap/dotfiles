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
if args[0] == "pr" and os.environ.get("FAKE_GH_FAIL"):
    sys.exit(1)
if args[:2] == ["api", "user"]:
    print(os.environ["FAKE_GH_LOGIN"])
elif args[0] == "api" and "/branches" in args[1]:
    # Branch names from the local bare repo that stands in for github.com/OWNER/proj.
    owner = args[1].split("/")[1]
    bare = os.path.join(os.path.dirname(d), f"{owner}.git")
    heads = subprocess.run(["git", "ls-remote", "--heads", bare], capture_output=True,
                           text=True, check=True).stdout.split()
    jq([{"name": h.removeprefix("refs/heads/")} for h in heads[1::2]])
elif args[0] == "api" and "/compare/" in args[1]:
    # GitHub's compare A...B on the bare repo: "ahead" when B contains A.
    owner = args[1].split("/")[1]
    bare = os.path.join(os.path.dirname(d), f"{owner}.git")
    a, b = args[1].split("/compare/")[1].split("...")
    r = subprocess.run(["git", "--git-dir", bare, "merge-base", "--is-ancestor", a, b])
    if r.returncode > 1:
        sys.exit(1)  # unknown commit: 404
    jq({"status": "ahead" if r.returncode == 0 else "diverged"})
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
        "PR_SHEPHERD_ORG_FILES": str(tmp_path / "org" / "projects.org"),
        "GIT_CONFIG_NOSYSTEM": "1",
        "GIT_SSH_COMMAND": "false",  # a remote without an insteadOf rewrite fails fast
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
        org = tmp_path / "org" / "projects.org"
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

        closed_at = {}  # PR number -> closedAt; default long ago

        def prs(self, *prs):
            (gh_dir / "prs.json").write_text(json.dumps([
                {"number": n, "state": s, "headRefName": b, "headRefOid": sha,
                 "headRepositoryOwner": {"login": owner},
                 "author": {"login": author[0] if author else owner},
                 "closedAt": self.closed_at.get(n, "2020-01-01T00:00:00Z")}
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

        def update_branch_on_github(self, sha):
            """Push SHA to upstream as a PR ref and add a merge commit there only,
            like GitHub's "Update branch". Return the new head sha."""
            self.git("push", "-q", "upstream", f"{sha}:refs/pull/1/head")
            bare = ["git", "--git-dir", str(tmp_path / "org.git")]
            tree = subprocess.run([*bare, "rev-parse", f"{sha}^{{tree}}"], env=environ,
                                  capture_output=True, text=True, check=True).stdout.strip()
            return subprocess.run([*bare, "commit-tree", tree, "-p", sha, "-m", "update"],
                                  env=environ, capture_output=True, text=True,
                                  check=True).stdout.strip()

        def cut_upstream_git(self):
            """Make git unable to reach upstream, like ssh without an agent key."""
            subprocess.run(["git", "config", "--file", str(home / ".gitconfig"), "--unset",
                            f"url.{tmp_path / 'org.git'}.insteadOf"], check=True)

        def fail_gh(self):
            environ["FAKE_GH_FAIL"] = "1"

    return Env()


def test_remote_lists_own_merged_branch(env):
    sha = env.branch("feat/a")
    env.prs((1, "MERGED", "feat/a", sha, ME))
    out = env.wt_gc("--remote")
    assert f"git -C {env.path} push origin --delete \\\n  feat/a\n" in out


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
    assert "branch   feat/e PR #8 merged: delete branch" in out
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
    assert f"merged   {wt} [feat/z] PR #12, " in out
    assert out.splitlines()[1].endswith(": remove worktree and branch")
    assert not wt.exists()


def test_own_pr_pushed_to_upstream_counts_locally_but_not_remotely(env, tmp_path):
    # You pushed the branch to upstream and opened the PR from there.
    sha = env.branch("fix/w")
    wt = tmp_path / "wt-w"
    env.git("worktree", "add", "-q", str(wt), "fix/w")
    env.prs((13, "OPEN", "fix/w", sha, "org", ME))
    assert "open     1 PR, nothing to do: #13" in env.wt_gc()
    env.prs((13, "MERGED", "fix/w", sha, "org", ME))
    assert "--delete" not in env.wt_gc("--remote")


def summary(out):
    """Return the summary block: the lines from "-- " to the end."""
    lines = out.splitlines()
    return lines[next(i for i, l in enumerate(lines) if l.startswith("-- ")):]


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

    out = env.wt_gc()
    assert "would run" not in out
    block = summary(out)
    assert block[0] == "-- 1 repo, dry run: nothing changed"
    assert block[1] in ("   remove  1 worktree (1.9MB), 2 branches",
                        "   remove  1 worktree (2.0MB), 2 branches")
    assert block[2] == "   check   1: 1 no PR"
    assert block[3] == "   run with --apply to do it"
    assert wt.is_dir()
    assert env.git("branch", "--list", "feat/b") != ""


def test_apply_summary_reports_what_was_done(env, tmp_path):
    sha = env.branch("feat/a", push=False)
    wt = tmp_path / "wt-a"
    env.git("worktree", "add", "-q", str(wt), "feat/a")
    env.prs((1, "MERGED", "feat/a", sha, ME))
    block = summary(env.wt_gc("--apply"))
    assert block[0] == "-- 1 repo, applied"
    assert block[1].startswith("   removed 1 worktree (")
    assert block[1].endswith("), 1 branch")
    assert len(block) == 2


def test_remote_summary_counts_merged_and_closed(env):
    sha_a = env.branch("feat/a")
    sha_b = env.branch("feat/b")
    env.prs((1, "MERGED", "feat/a", sha_a, ME), (2, "CLOSED", "feat/b", sha_b, ME))
    block = summary(env.wt_gc("--remote"))
    assert block[1] == "   delete  1 origin branch of merged PRs: run the command above"
    assert block[2] == "   check   1 origin branch of closed PRs, never merged"


def test_wt_gc_org_ignores_summary(env, tmp_path):
    env.branch("feat/c", push=False)
    wt = tmp_path / "wt-c"
    env.git("worktree", "add", "-q", str(wt), "feat/c")
    out = env.wt_gc()
    org = SCRIPT.with_name("wt-gc-org")
    files = {k: tmp_path / f"{k}.org" for k in ("TASKS_ORG", "WORK_ORG")}
    for f in files.values():
        f.write_text("* Tasks to be reviewed\n* Inbox\n")
    bin_dir = tmp_path / "emacs-bin"
    bin_dir.mkdir()
    (bin_dir / "emacsclient").write_text("#!/bin/sh\necho '\"none\"'\n")
    (bin_dir / "emacsclient").chmod(0o755)
    run_env = {**{k: v for k, v in os.environ.items() if k != "TRACK_ENTRY_STATE"},
               **{k: str(v) for k, v in files.items()},
               "HOME": str(tmp_path / "org-home"), "PATH": f"{bin_dir}:{os.environ['PATH']}"}
    subprocess.run([str(org)], input=out, text=True, check=True, capture_output=True,
                   env=run_env)
    text = files["TASKS_ORG"].read_text()
    assert text.count("- [ ] ") == 1
    assert "no PR" in text and "kept:" not in text and "would remove" not in text
    assert (tmp_path / "org-home/.local/state/track-entry/TASKS_ORG.org.lock").exists()
    # Emacs that does not answer: nothing is written.
    files["TASKS_ORG"].write_text("* Tasks to be reviewed\n* Inbox\n")
    (bin_dir / "emacsclient").write_text("#!/bin/sh\nexit 1\n")
    r = subprocess.run([str(org)], input=out, text=True, capture_output=True, env=run_env)
    assert "Emacs did not answer" in r.stderr + r.stdout
    assert files["TASKS_ORG"].read_text() == "* Tasks to be reviewed\n* Inbox\n"


def test_groups_actions_before_checks_and_open_prs_last(env, tmp_path):
    shas = {b: env.branch(b, push=False) for b in ("feat/a", "feat/b", "feat/c")}
    for b in shas:
        env.git("worktree", "add", "-q", str(tmp_path / b.replace("/", "-")), b)
    env.prs((1, "OPEN", "feat/a", shas["feat/a"], ME), (2, "MERGED", "feat/c", shas["feat/c"], ME))
    tags = [l.split()[0] + (" PR" if l.startswith("no PR") else "") for l in env.wt_gc().splitlines()[1:4]]
    assert tags == ["merged", "no PR", "open"]


def test_gh_failure_is_an_error_not_no_pr(env, tmp_path):
    env.branch("feat/a", push=False)
    wt = tmp_path / "wt-a"
    env.git("worktree", "add", "-q", str(wt), "feat/a")
    env.fail_gh()
    out = env.wt_gc("--apply")
    assert f"error    {wt} [feat/a]: GitHub lookup failed" in out
    assert "no PR" not in out
    assert "warning: 1 GitHub lookup failed, those items were left alone" in out
    assert wt.is_dir()


def test_branch_with_extra_commits_is_a_check_not_a_removal(env):
    sha = env.branch("feat/a", push=False)
    env.git("checkout", "-q", "feat/a")
    env.git("commit", "-q", "--allow-empty", "-m", "more")
    env.git("checkout", "-q", "main")
    env.prs((1, "MERGED", "feat/a", sha, ME))
    out = env.wt_gc()
    assert "branch   feat/a PR #1 merged: has commits not in the PR, kept" in out
    block = summary(out)
    assert block[1:] == ["   remove  nothing", "   check   1: 1 branch with extra commits"]


def test_upstream_branches_come_from_github_not_git(env):
    # Under systemd the ssh agent has no key, so git cannot reach upstream.
    sha = env.branch("release", push=False)
    env.git("push", "-q", "upstream", "release")
    env.prs((5, "MERGED", "release", sha, ME))
    env.cut_upstream_git()
    out = env.wt_gc("--apply")
    assert "cannot list upstream" not in out
    assert env.git("branch", "--list", "release") != ""  # on upstream: protected


def test_pr_head_only_on_github_is_checked_there(env, tmp_path):
    # The maintainer clicked "Update branch": the PR head is not in the local clone.
    sha = env.branch("feat/u")
    head = env.update_branch_on_github(sha)
    wt = tmp_path / "wt-u"
    env.git("worktree", "add", "-q", str(wt), "feat/u")
    env.prs((14, "MERGED", "feat/u", head, ME))
    out = env.wt_gc("--apply")
    assert f"merged   {wt} [feat/u] PR #14" in out
    assert not wt.exists()


def test_unpushed_commit_with_pr_head_only_on_github_is_unsure(env, tmp_path):
    sha = env.branch("feat/v")
    head = env.update_branch_on_github(sha)
    wt = tmp_path / "wt-v"
    env.git("worktree", "add", "-q", str(wt), "feat/v")
    subprocess.run(["git", "-C", str(wt), "commit", "-q", "--allow-empty", "-m", "local"],
                   check=True, env={**os.environ, "GIT_AUTHOR_NAME": "t", "GIT_AUTHOR_EMAIL": "t@t",
                                    "GIT_COMMITTER_NAME": "t", "GIT_COMMITTER_EMAIL": "t@t"})
    env.prs((15, "MERGED", "feat/v", head, ME))
    out = env.wt_gc("--apply")
    assert f"unsure   {wt} [feat/v] PR #15 merged: has commits not in the PR" in out
    assert wt.is_dir()


def days_ago(n):
    import datetime as dt
    t = dt.datetime.now(dt.timezone.utc) - dt.timedelta(days=n)
    return t.strftime("%Y-%m-%dT%H:%M:%SZ")


def test_recently_merged_worktree_and_branch_are_kept_for_a_week(env, tmp_path):
    sha = env.branch("feat/r", push=False)
    wt = tmp_path / "wt-r"
    env.git("worktree", "add", "-q", str(wt), "feat/r")
    sha_b = env.branch("feat/rb", push=False)
    env.closed_at.update({16: days_ago(2), 17: days_ago(2)})
    env.prs((16, "MERGED", "feat/r", sha, ME), (17, "MERGED", "feat/rb", sha_b, ME))
    out = env.wt_gc("--apply")
    kept = days_ago(-5)[:10]
    assert f"recent   {wt} [feat/r] PR #16 merged: kept until {kept}" in out
    assert f"recent   branch feat/rb PR #17 merged: kept until {kept}" in out
    assert wt.is_dir() and env.git("branch", "--list", "feat/rb") != ""
    assert "leave   2: 2 recent" in out
    env.closed_at.update({16: days_ago(8), 17: days_ago(8)})
    env.prs((16, "MERGED", "feat/r", sha, ME), (17, "MERGED", "feat/rb", sha_b, ME))
    env.wt_gc("--apply")
    assert not wt.exists() and env.git("branch", "--list", "feat/rb") == ""


def test_recently_closed_worktree_is_kept(env, tmp_path):
    sha = env.branch("feat/c2", push=False)
    wt = tmp_path / "wt-c2"
    env.git("worktree", "add", "-q", str(wt), "feat/c2")
    env.closed_at[18] = days_ago(1)
    env.prs((18, "CLOSED", "feat/c2", sha, ME))
    assert "recent   " in env.wt_gc("--apply")
    assert wt.is_dir()


@pytest.mark.parametrize("todo, keyword, kept", [
    ("#+TODO: BACKLOG TODO WAITING | DONE MERGED\n", "WAITING", True),
    ("#+TODO: BACKLOG TODO WAITING | DONE MERGED\n", "MERGED", False),
    ("", "TODO", True),
    ("", "DONE", False),
])
def test_branch_of_an_open_org_entry_is_kept(env, tmp_path, todo, keyword, kept):
    sha = env.branch("feat/t", push=False)
    wt = tmp_path / "wt-t"
    env.git("worktree", "add", "-q", str(wt), "feat/t")
    sha_b = env.branch("feat/tb", push=False)
    env.org.parent.mkdir()
    env.org.write_text(f"{todo}* Projects\n"
                       f"** {keyword} Worktree work\n:PROPERTIES:\n:BRANCH: feat/t\n:END:\n"
                       f"** {keyword} Branch work\n:PROPERTIES:\n:BRANCH: feat/tb\n:END:\n"
                       "** TODO Other work\n:PROPERTIES:\n:BRANCH: feat/other\n:END:\n")
    env.prs((19, "MERGED", "feat/t", sha, ME), (20, "MERGED", "feat/tb", sha_b, ME))
    out = env.wt_gc("--apply")
    assert wt.is_dir() == kept
    assert (env.git("branch", "--list", "feat/tb") != "") == kept
    if kept:
        assert f"tracked  {wt} [feat/t] PR #19 merged: open org entry, kept" in out
        assert "tracked  branch feat/tb PR #20 merged: open org entry, kept" in out
        assert "leave   2: 2 tracked" in out
