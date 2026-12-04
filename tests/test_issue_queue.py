"""Tests for local/.local/bin/issue-queue, the weekly issue proposer.

A fake `gh` first on PATH serves `gh api <path>` from api.json (keyed by the
path), applies the script's real --jq filter with jq, and logs each path. A
fake `emacsclient` answers whether the org file has unsaved changes, and a
fake `notify-send` logs what it would show. HOME points into tmp_path, and
every ISSUE_QUEUE_* path is set, so no run can reach the real org files.
"""

import json
import os
import re
import shutil
import subprocess
from datetime import date, timedelta
from pathlib import Path

import pytest

SCRIPT = Path(__file__).resolve().parents[1] / "local/.local/bin/issue-queue"
UNITS = SCRIPT.parents[2] / ".config/systemd/user"
REPO = "example-org/widget-kit"
GH = f"https://github.com/{REPO}/issues"
TODAY = date.today()
SUMMARY = "Issues proposed by issue-queue. Tick one and save the file to turn it into a TODO entry."
NEXT = "NEXT: tick the issues you want to take"

FAKE_GH = r"""#!/usr/bin/env python3
import json, os, subprocess, sys
d = os.environ["FAKE_GH_DIR"]
args = sys.argv[1:]
with open(os.path.join(d, "gh.log"), "a") as f:
    f.write(args[1] + "\n")
api = json.load(open(os.path.join(d, "api.json")))
path = args[1]
if path == "user" and os.environ.get("FAKE_SAVE_DURING"):
    # Emacs saves the org file while the GitHub calls run.
    with open(os.environ["ISSUE_QUEUE_ORG"], "a") as f:
        f.write("# saved meanwhile\n")
if args[0] != "api" or path not in api:
    sys.stderr.write(f"HTTP 404: {path}\n")
    sys.exit(1)
jq = args[args.index("--jq") + 1]
sys.stdout.write(subprocess.run(["jq", "-r", jq], input=json.dumps(api[path]),
                                capture_output=True, text=True, check=True).stdout)
"""

FAKE_EMACSCLIENT = """#!/bin/sh
echo "$*" >> "$FAKE_GH_DIR/emacsclient.log"
if [ -n "$FAKE_UNSAVED" ]; then echo '"modified"'; else echo '"none"'; fi
"""

PROJECTS = f"""#+TODO: TODO ONGOING PAUSED | DONE MERGED CANCELLED
* Widget-Kit
** ONGOING [[https://github.com/{REPO}/pull/50][PR #50]] - Reject duplicate dates
:PROPERTIES:
:SLUG: reject-duplicate-dates
:PR: https://github.com/{REPO}/pull/50
:END:
NEXT: wait for review.
** TODO [[{GH}/60][Issue #60]] - Open issue entry
:PROPERTIES:
:SLUG: open-issue-entry
:ISSUE: https://github.com/example-org/Widget-Kit/issues/60
:END:
NEXT: look at it.
* GadgetPy
** TODO Something else
NEXT: x
"""

WORK = f"""* Inbox
** MERGED [[{GH}/40][Issue #40]] - Old fix
:PROPERTIES:
:SLUG: fix-saturation-priors
:ISSUE: {GH}/40
:END:
"""

QUEUE = """** {keyword} Work queue :queue:
:PROPERTIES:
:ISSUE_QUEUE: t
:END:
{summary}

Pending:
{lines}

{next}
"""


def line(number, title="Fix the thing", meta="bug, opened 2026-10-01 by other",
         proposed=TODAY, mark=" "):
    return (f'- [{mark}] decide: take [[{GH}/{number}][widget-kit#{number}]] "{title}"? '
            f"({meta}) [proposed {proposed}]")


class Env:
    def __init__(self, tmp_path):
        self.dir = tmp_path
        self.home = tmp_path / "home"
        self.home.mkdir()
        self.org = tmp_path / "projects.org"
        self.org.write_text(PROJECTS)
        self.work = tmp_path / "work.org"
        self.work.write_text(WORK)
        self.state = tmp_path / "state" / "proposed.json"
        self.api = {"user": {"login": "me"},
                    f"repos/{REPO}/issues?state=open&assignee=none&per_page=100": []}
        bin_dir = tmp_path / "bin"
        bin_dir.mkdir()
        for name, text in (("gh", FAKE_GH), ("emacsclient", FAKE_EMACSCLIENT),
                           ("notify-send", f'#!/bin/sh\necho "$*" >> {tmp_path}/notify.log\n')):
            (bin_dir / name).write_text(text)
            (bin_dir / name).chmod(0o755)
        self.env = dict(os.environ, PATH=f"{bin_dir}:{os.environ['PATH']}", HOME=str(self.home),
                        FAKE_GH_DIR=str(tmp_path), ISSUE_QUEUE_REPOS=REPO,
                        ISSUE_QUEUE_LABELS="bug,help wanted,good first issue",
                        ISSUE_QUEUE_MAX="5", ISSUE_QUEUE_EXPIRE_DAYS="14",
                        ISSUE_QUEUE_ORG=str(self.org), ISSUE_QUEUE_STATE=str(self.state),
                        PR_SHEPHERD_ORG_FILES=f"{self.org}:{self.work}")
        self.env.pop("FAKE_UNSAVED", None)

    def issue(self, number, title="Fix the thing", labels=("bug",), user="other",
              updated="2026-11-01T00:00:00Z", refs=(), repo=REPO, pull=False):
        """refs: (state, is_pr) of each item that cross-references the issue."""
        item = {"number": number, "title": title, "user": {"login": user},
                "html_url": f"https://github.com/{repo}/issues/{number}",
                "labels": [{"name": n} for n in labels],
                "created_at": "2026-10-01T08:00:00Z", "updated_at": updated}
        if pull:
            item["pull_request"] = {"url": "x"}
        self.api.setdefault(f"repos/{repo}/issues?state=open&assignee=none&per_page=100",
                            []).append(item)
        self.api[f"repos/{repo}/issues/{number}/timeline?per_page=100"] = [
            {"event": "cross-referenced", "source": {"type": "issue", "issue": dict(
                {"state": state, "html_url": f"https://github.com/{repo}/issues/900"},
                **({"pull_request": {"url": "x"}} if is_pr else {}))}}
            for state, is_pr in refs]

    def add_queue(self, *lines, keyword="TODO"):
        entry = QUEUE.format(keyword=keyword, summary=SUMMARY, lines="\n".join(lines), next=NEXT)
        self.org.write_text(self.org.read_text().replace("* GadgetPy", entry + "* GadgetPy"))

    def queue(self):
        """The lines of the queue entry, heading first."""
        lines = self.org.read_text().split("\n")
        start = next(i for i, x in enumerate(lines) if "Work queue" in x)
        end = next(i for i in range(start + 1, len(lines)) if re.match(r"\*{1,2} ", lines[i]))
        return lines[start:end]

    def log(self, name):
        path = self.dir / f"{name}.log"
        return path.read_text().splitlines() if path.exists() else []

    def run(self, *args, expect=0, **extra):
        (self.dir / "api.json").write_text(json.dumps(self.api))
        r = subprocess.run([str(SCRIPT), *args], env=dict(self.env, **extra),
                           capture_output=True, text=True)
        assert r.returncode == expect, r.stdout + r.stderr
        return r.stdout


@pytest.fixture
def env(tmp_path):
    return Env(tmp_path)


def added(out):
    return [x for x in out.splitlines() if x.startswith("- [ ] decide: take")]


def names(out):
    """The repo#N of each proposed line, in order."""
    return [re.search(r"\]\[([^\]]+)\]\]", x).group(1) for x in added(out)]


# Choosing candidates


def test_own_issue_is_proposed_without_labels(env):
    env.issue(12, labels=(), user="me")
    assert added(env.run()) == [line(12, meta="no label, opened 2026-10-01 by me")]


def test_issue_with_a_label_is_proposed_and_others_are_not(env):
    env.issue(12, labels=("Bug", "docs"), updated="2026-11-03T00:00:00Z")
    env.issue(13, labels=("help wanted",), updated="2026-11-02T00:00:00Z")
    env.issue(14, labels=("docs",))
    env.issue(15, pull=True)
    out = env.run()
    assert names(out) == ["widget-kit#12", "widget-kit#13"]
    assert added(out)[0] == line(12, meta="Bug, docs, opened 2026-10-01 by other")


@pytest.mark.parametrize("refs, proposed", [
    ([("open", True)], False),
    ([("closed", True)], True),
    ([("open", False)], True),
])
def test_issue_with_an_open_referencing_pr_is_skipped(env, refs, proposed):
    env.issue(12, refs=refs)
    assert names(env.run()) == (["widget-kit#12"] if proposed else [])


def test_tracked_issues_are_skipped(env):
    # 40: closed entry in work.org; 50: :PR: of an open entry; 60: :ISSUE: of
    # an open entry, with other letter case. 4 is not tracked ("issues/40"
    # contains "issues/4").
    for number in (4, 40, 50, 60):
        env.issue(number)
    assert names(env.run()) == ["widget-kit#4"]


@pytest.mark.parametrize("mention, tracked", [
    (f"see {GH}/12", True),
    (f"see {GH}/12/ for details", True),
    (f"see {GH}/12#issuecomment-99", True),
    (f"filed [[{GH}/12][#12]]", True),
    ("filed example-org/widget-kit#12 today", True),
    ("filed (Example-Org/Widget-Kit#12).", True),
    (f"see {GH}/123", False),
    ("filed example-org/widget-kit#123", False),
    ("filed other/widget-kit#12", False),
    ("filed widget-kit#12", False),
])
def test_issue_mentioned_anywhere_in_an_org_file_is_skipped(env, mention, tracked):
    env.work.write_text(WORK + f"Done:\n- [2026-11-01] {mention}\n")
    env.issue(12)
    assert names(env.run()) == ([] if tracked else ["widget-kit#12"])


def test_proposed_issue_is_not_proposed_again(env):
    env.issue(12)
    env.run("--apply")
    assert json.loads(env.state.read_text()) == {f"{GH}/12": str(TODAY)}
    env.org.write_text(env.org.read_text().replace(line(12) + "\n", ""))
    assert added(env.run("--apply")) == []
    assert "issues/12" not in env.org.read_text()


def test_line_in_the_queue_is_not_proposed_again_without_state(env):
    env.add_queue(line(12, proposed=TODAY - timedelta(days=3)))
    env.issue(12)
    assert added(env.run()) == []


def test_own_issues_first_then_most_recently_updated_up_to_max(env):
    env.env.update(ISSUE_QUEUE_MAX="4", ISSUE_QUEUE_REPOS=f"{REPO} example-org/GadgetPy")
    env.issue(1, updated="2026-11-05T00:00:00Z")
    env.issue(2, updated="2026-11-20T00:00:00Z")
    env.issue(3, labels=(), user="me", updated="2026-10-01T00:00:00Z")
    env.issue(4, updated="2026-11-10T00:00:00Z")
    env.issue(5, labels=(), user="me", updated="2026-10-02T00:00:00Z")
    env.issue(7, updated="2026-11-15T00:00:00Z", repo="example-org/GadgetPy")
    out = env.run()
    assert names(out) == ["widget-kit#5", "widget-kit#3", "widget-kit#2",
                          "GadgetPy#7"]
    # Timelines are fetched only for the issues taken.
    assert len([x for x in env.log("gh") if "/timeline" in x]) == 4


def test_github_unreachable_changes_nothing(env):
    del env.api["user"]
    before = env.org.read_bytes()
    assert "cannot reach GitHub" in env.run("--apply", expect=1)
    assert env.org.read_bytes() == before


# Writing the queue entry


def test_dry_run_writes_nothing(env):
    env.issue(12)
    before = env.org.read_bytes()
    out = env.run()
    assert added(out) == [line(12)]
    assert env.org.read_bytes() == before
    assert not env.state.exists()
    assert env.log("notify") == []
    assert env.log("emacsclient") == []


def test_entry_is_created_at_the_end_of_the_first_section(env):
    env.issue(12, updated="2026-11-03T00:00:00Z")
    env.issue(13)
    env.run("--propose", "--apply")
    assert f"""NEXT: look at it.
** TODO Work queue :queue:
:PROPERTIES:
:ISSUE_QUEUE: t
:END:
{SUMMARY}

Pending:
{line(12)}
{line(13)}

{NEXT}

* GadgetPy
""" in env.org.read_text()
    assert env.log("notify") == ["issue-queue 2 new issues to look at"]


def test_nothing_new_and_no_entry_writes_nothing(env):
    before = env.org.read_bytes()
    env.run("--apply")
    assert env.org.read_bytes() == before
    assert env.log("notify") == []


def test_old_unticked_lines_expire(env):
    old, kept = TODAY - timedelta(days=15), TODAY - timedelta(days=14)
    env.add_queue(line(1, proposed=old), line(2, proposed=kept), line(3, proposed=old, mark="X"),
                  "- [ ] decide: something I wrote")
    env.run("--apply")
    queue = env.queue()
    assert line(1, proposed=old) not in queue
    assert line(2, proposed=kept) in queue
    assert line(3, proposed=old, mark="X") in queue
    assert "- [ ] decide: something I wrote" in queue


def test_entry_turns_done_with_nothing_open_and_todo_again(env):
    env.add_queue(line(12, proposed=TODAY - timedelta(days=20)))
    env.run("--apply")
    queue = env.queue()
    assert queue[:2] == ["** DONE Work queue :queue:", f"CLOSED: [{TODAY:%Y-%m-%d %a}]"]
    assert not any(x.startswith(("NEXT:", "- [", "Pending:")) for x in queue)
    assert env.log("notify") == []
    done = env.org.read_text()
    env.run("--apply")
    assert env.org.read_text() == done
    env.issue(13)
    env.run("--apply")
    queue = env.queue()
    assert queue[0] == "** TODO Work queue :queue:"
    assert not any(x.startswith("CLOSED:") for x in queue)
    assert [x for x in queue if x][-2:] == [line(13), NEXT]


def test_save_during_the_github_calls_is_kept(env):
    env.issue(12)
    env.run("--apply", FAKE_SAVE_DURING="1")
    text = env.org.read_text()
    assert text.endswith("# saved meanwhile\n")
    assert line(12) in text


@pytest.mark.parametrize("args, ticked", [(["--apply"], False), (["--take"], True)])
def test_unsaved_buffer_changes_nothing(env, args, ticked):
    env.issue(13)
    env.add_queue(line(12, mark="X" if ticked else " "))
    before = env.org.read_bytes()
    assert "unsaved" in env.run(*args, expect=1, FAKE_UNSAVED="1")
    assert env.org.read_bytes() == before
    assert not env.state.exists()
    assert env.log("notify") == []


@pytest.mark.parametrize("text", [
    "no heading at all\n",
    PROJECTS + QUEUE.format(keyword="TODO", summary=SUMMARY, lines=line(1), next=NEXT) * 2,
])
def test_file_that_cannot_be_parsed_changes_nothing(env, text):
    env.org.write_text(text)
    env.issue(12)
    assert "cannot use" in env.run("--apply", expect=1)
    assert env.org.read_text() == text
    assert not env.state.exists()


def test_write_keeps_the_file_mode(env):
    env.org.chmod(0o600)
    env.issue(12)
    env.run("--apply")
    assert env.org.stat().st_mode & 0o777 == 0o600
    assert [p.name for p in env.dir.iterdir() if p.name.endswith(".tmp")] == []


# Taking ticked lines

TITLE = 'Plot "contributions" [beta] (per channel) fails'


def test_take_turns_a_ticked_line_into_an_entry(env):
    env.add_queue(line(12, title=TITLE, mark="X", proposed=date(2026, 11, 30)), line(13))
    env.run("--take")
    text = env.org.read_text()
    assert f"""{NEXT}

** TODO [[{GH}/12][Issue #12]] - {TITLE} :widgetkit:
:PROPERTIES:
:SLUG: plot-contributions-beta-channel
:ISSUE: {GH}/12
:END:
Proposed by issue-queue on 2026-11-30.

NEXT: run /assess-issue {GH}/12

*** Context
Done:

* GadgetPy
""" in text
    assert "issues/12][widget-kit" not in text
    assert line(13) in env.queue()
    assert env.queue()[0] == "** TODO Work queue :queue:"


def test_take_closes_the_queue_when_nothing_is_left(env):
    env.add_queue(line(12, mark="x"))
    env.run("--take")
    queue = env.queue()
    assert queue[:2] == ["** DONE Work queue :queue:", f"CLOSED: [{TODAY:%Y-%m-%d %a}]"]
    assert not any(x.startswith("NEXT:") for x in queue)


def test_take_makes_slugs_unique_by_other_words(env):
    # reject-duplicate-dates is in projects.org, the 4-word choice in work.org.
    env.work.write_text(WORK + "** DONE Other\n:PROPERTIES:\n"
                        ":SLUG: reject-duplicate-dates-index\n:END:\n")
    title = "Reject duplicate dates in the index"
    env.add_queue(line(12, title=title, mark="X"), line(13, title=title, mark="X"))
    env.run("--take")
    slugs = re.findall(r"^:SLUG: (\S+)$", env.org.read_text(), re.M)
    assert slugs[-2:] == ["reject-duplicate-index", "reject-dates-index"]
    entries = re.findall(r"^\*\* TODO \[\[[^\]]+\]\[(Issue #\d+)\]\]", env.org.read_text(), re.M)
    assert entries == ["Issue #60", "Issue #12", "Issue #13"]
    assert not any(x.startswith("- [") for x in env.queue())


@pytest.mark.parametrize("title, slug", [("Docs", "docs-widget-kit"),
                                         ("v2.0", "widget-kit")])
def test_take_short_title_borrows_words_from_the_repo(env, title, slug):
    env.add_queue(line(12, title=title, mark="X"))
    env.run("--take")
    assert f":SLUG: {slug}\n" in env.org.read_text()


@pytest.mark.parametrize("missing", [False, True])
def test_take_without_ticks_is_a_fast_no_op(env, missing):
    env.add_queue(line(12))
    if missing:
        env.env["ISSUE_QUEUE_ORG"] = str(env.dir / "absent.org")
    before, mtime = env.org.read_bytes(), env.org.stat().st_mtime_ns
    env.run("--take")
    assert env.org.read_bytes() == before
    assert env.org.stat().st_mtime_ns == mtime
    assert env.log("emacsclient") == []
    assert env.log("gh") == []


# systemd units


def test_units_verify(tmp_path):
    if not shutil.which("systemd-analyze"):
        pytest.skip("no systemd-analyze")
    paths = []
    for name in ("issue-queue.service", "issue-queue.timer", "issue-queue-take.service"):
        text = (UNITS / name).read_text().replace("%h/.local/bin/", f"{SCRIPT.parent}/")
        (tmp_path / name).write_text(text)
        paths.append(str(tmp_path / name))
    r = subprocess.run(["systemd-analyze", "--user", "verify", *paths], capture_output=True,
                       text=True)
    assert r.returncode == 0, r.stdout + r.stderr


def test_service_proposes_with_the_settings_of_pr_shepherd():
    lines = (UNITS / "issue-queue.service").read_text().splitlines()
    for x in (UNITS / "pr-shepherd.service").read_text().splitlines():
        if x.startswith(("ExecStartPre=", "EnvironmentFile=", "Environment=GIT_CONFIG")):
            assert x in lines, x
    assert "EnvironmentFile=-%h/.config/issue-queue.env" in lines
    assert "Type=oneshot" in lines
    assert [x for x in lines if x.startswith("ExecStart=")] == [
        "ExecStart=%h/.local/bin/issue-queue --propose --apply"]


def test_timer_runs_on_monday_morning():
    lines = (UNITS / "issue-queue.timer").read_text().splitlines()
    assert "OnCalendar=Mon *-*-* 09:00" in lines
    assert "Persistent=true" in lines


def test_take_unit_turns_ticked_issues_into_entries():
    lines = (UNITS / "issue-queue-take.service").read_text().splitlines()
    assert [x for x in lines if x.startswith("ExecStart=")] == [
        "ExecStart=%h/.local/bin/issue-queue --take"]
    assert "EnvironmentFile=-%h/.config/issue-queue.env" in lines
    assert "Type=oneshot" in lines


def test_take_waits_for_the_lock_of_track_entry(env):
    import fcntl
    import time
    env.add_queue(line(12, mark="X"))
    lock = env.home / ".local" / "state" / "track-entry" / f"{env.org.name}.lock"
    lock.parent.mkdir(parents=True)
    with open(lock, "w") as held:
        fcntl.flock(held, fcntl.LOCK_EX)
        p = subprocess.Popen(["python3", str(SCRIPT), "--take"], env=env.env,
                             stdout=subprocess.PIPE, stderr=subprocess.STDOUT, text=True)
        time.sleep(1)
        assert p.poll() is None
    assert p.wait(timeout=30) == 0
    assert "Issue #12" in env.org.read_text()


def test_emacs_that_fails_to_answer_blocks_the_write(env):
    env.add_queue(line(12, mark="X"))
    before = env.org.read_bytes()
    (env.dir / "bin" / "emacsclient").write_text("#!/bin/sh\nexit 1\n")
    assert "Emacs did not answer" in env.run("--take", expect=1)
    assert env.org.read_bytes() == before
