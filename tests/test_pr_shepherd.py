"""Tests for local/.local/bin/pr-shepherd, the dry-run PR event poller.

A fake `gh` first on PATH serves `gh api <path>` from api.json (keyed by the
path) and applies the script's real --jq filter with jq. Each test edits
api.json between runs, the way GitHub would change between two timer runs.
"""

import json
import os
import subprocess
from pathlib import Path

import pytest

SCRIPT = Path(__file__).resolve().parents[1] / "local/.local/bin/pr-shepherd"
REPO = "example-org/widget-kit"

FAKE_GH = r"""#!/usr/bin/env python3
import json, os, subprocess, sys
args = sys.argv[1:]
api = json.load(open(os.path.join(os.environ["FAKE_GH_DIR"], "api.json")))
path = args[1]
if args[0] != "api" or path not in api:
    sys.stderr.write(f"HTTP 404: {path}\n")
    sys.exit(1)
jq = args[args.index("--jq") + 1]
sys.stdout.write(subprocess.run(["jq", "-r", jq], input=json.dumps(api[path]),
                                capture_output=True, text=True, check=True).stdout)
"""

ORG = """#+TODO: TODO ONGOING PAUSED | DONE MERGED CANCELLED
* Widget-Kit
** ONGOING [[https://github.com/{repo}/pull/7][PR #7]] - Reject duplicate dates
:PROPERTIES:
:SLUG: reject-duplicate-dates
:PR: https://github.com/{repo}/pull/7
:END:
NEXT: wait for review.
*** Context
Done:
- [2026-11-20] opened
** MERGED [[https://github.com/{repo}/pull/8][PR #8]] - Done already
:PROPERTIES:
:SLUG: done-already
:PR: https://github.com/{repo}/pull/8
:END:
** TODO [[https://github.com/{repo}/pull/9][PR #9]] - No slug yet
:PROPERTIES:
:PR: https://github.com/{repo}/pull/9
:END:
NEXT: x
"""


class Env:
    def __init__(self, tmp_path):
        self.dir = tmp_path
        self.api = {}
        self.org = tmp_path / "projects.org"
        self.org.write_text(ORG.format(repo=REPO))
        self.state = tmp_path / "state" / "seen.json"
        bin_dir = tmp_path / "bin"
        bin_dir.mkdir()
        (bin_dir / "gh").write_text(FAKE_GH)
        (bin_dir / "gh").chmod(0o755)
        self.env = dict(os.environ, PATH=f"{bin_dir}:{os.environ['PATH']}",
                        FAKE_GH_DIR=str(tmp_path), PR_SHEPHERD_ORG_FILES=str(self.org),
                        PR_SHEPHERD_STATE=str(self.state))
        self.set_pr()

    def set_pr(self, state="open", merged=False, draft=True, sha="abc", checks=(),
               statuses=(), reviews=(), comments=()):
        p = f"repos/{REPO}"
        self.api.update({
            "user": {"login": "me"},
            f"{p}/pulls/7": {"state": state, "merged": merged, "draft": draft,
                             "head": {"sha": sha}},
            f"{p}/commits/{sha}/check-runs?per_page=100": {"check_runs": [
                {"name": n, "status": s, "conclusion": c} for n, s, c in checks]},
            f"{p}/commits/{sha}/status": {"statuses": [
                {"context": n, "state": s} for n, s in statuses]},
            f"{p}/pulls/7/reviews?per_page=100": [
                {"user": {"login": u}, "state": s} for u, s in reviews],
            f"{p}/issues/7/comments?per_page=100": [
                {"user": {"login": u}, "id": i} for i, u in enumerate(comments)],
        })

    def run(self):
        (self.dir / "api.json").write_text(json.dumps(self.api))
        r = subprocess.run(["python3", str(SCRIPT)], env=self.env, capture_output=True,
                           text=True)
        assert r.returncode == 0, r.stdout + r.stderr
        return r.stdout


@pytest.fixture
def env(tmp_path):
    return Env(tmp_path)


def would_run(out):
    return [line for line in out.splitlines() if line.startswith("would run")]


def test_first_run_records_a_baseline(env):
    out = env.run()
    assert would_run(out) == []
    assert "1 PRs checked" in out
    assert f"{REPO}#7" in json.loads(env.state.read_text())


def test_only_open_entries_with_a_slug_are_polled(env):
    assert "1 PRs checked" in env.run()


def test_no_change_reports_nothing(env):
    env.run()
    assert would_run(env.run()) == []


def test_review_by_someone_else_triggers(env):
    env.run()
    env.set_pr(reviews=[("maintainer", "CHANGES_REQUESTED")])
    assert would_run(env.run()) == [
        "would run /resume-entry reject-duplicate-dates: 1 new review (CHANGES_REQUESTED)"]


def test_my_own_reviews_and_comments_do_not_trigger(env):
    env.run()
    env.set_pr(reviews=[("me", "COMMENTED")], comments=["me"])
    assert would_run(env.run()) == []


def test_new_comment_triggers(env):
    env.run()
    env.set_pr(comments=["maintainer"])
    assert would_run(env.run()) == [
        "would run /resume-entry reject-duplicate-dates: 1 new comment(s)"]


def test_ci_failure_and_success_trigger_but_pending_does_not(env):
    env.run()
    env.set_pr(checks=[("test", "in_progress", None)])
    assert would_run(env.run()) == []
    env.set_pr(checks=[("test", "completed", "failure")])
    assert would_run(env.run()) == ["would run /resume-entry reject-duplicate-dates: CI failure"]
    env.set_pr(sha="def", checks=[("test", "completed", "success")],
               statuses=[("pre-commit.ci", "success")])
    assert would_run(env.run()) == ["would run /resume-entry reject-duplicate-dates: CI success"]


def test_codecov_is_ignored(env):
    env.set_pr(checks=[("test", "completed", "success")])
    env.run()
    env.set_pr(checks=[("test", "completed", "success")],
               statuses=[("codecov/patch", "failure")])
    assert would_run(env.run()) == []


def test_status_failure_counts(env):
    env.set_pr(checks=[("test", "completed", "success")])
    env.run()
    env.set_pr(checks=[("test", "completed", "success")],
               statuses=[("pre-commit.ci - pr", "failure")])
    assert would_run(env.run()) == ["would run /resume-entry reject-duplicate-dates: CI failure"]


def test_ready_and_merged_trigger(env):
    env.run()
    env.set_pr(draft=False)
    assert would_run(env.run()) == ["would run /resume-entry reject-duplicate-dates: marked ready"]
    env.set_pr(draft=False, state="closed", merged=True)
    assert would_run(env.run()) == ["would run /resume-entry reject-duplicate-dates: merged"]
    del env.api[f"repos/{REPO}/pulls/7"]
    out = env.run()
    assert "0 PRs checked (1 merged skipped)" in out and "0 errors" in out


def test_fetch_error_keeps_the_last_state(env):
    env.set_pr(reviews=[("maintainer", "COMMENTED")])
    env.run()
    del env.api[f"repos/{REPO}/pulls/7"]
    out = env.run()
    assert "error reject-duplicate-dates" in out and "1 errors" in out
    assert json.loads(env.state.read_text())[f"{REPO}#7"]["reviews"] == 1
    env.set_pr(reviews=[("maintainer", "COMMENTED")])
    assert would_run(env.run()) == []


def test_org_files_are_never_written(env):
    before = env.org.read_text()
    env.run()
    env.set_pr(reviews=[("maintainer", "APPROVED")])
    env.run()
    assert env.org.read_text() == before
