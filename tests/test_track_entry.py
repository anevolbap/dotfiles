"""Tests for local/.local/bin/track-entry, the only writer of tracker state.

Each test runs the real script on temp org files listed in
PR_SHEPHERD_ORG_FILES, with TRACK_ENTRY_STATE in tmp_path. A fake
`emacsclient` first on PATH answers the buffer state from FAKE_BUFFER (a
comma-separated list: one state per query, the last one repeats), sleeps
FAKE_EMACS_SLEEP seconds per call, and logs every expression it gets.
"""

import importlib.machinery
import json
import importlib.util
import os
import subprocess
from datetime import date
from pathlib import Path

import pytest

SCRIPT = Path(__file__).resolve().parents[1] / "local/.local/bin/track-entry"
SHEPHERD = SCRIPT.parent / "pr-shepherd"
TODAY = date.today().isoformat()
GH = "https://github.com/example-org/widget-kit"

PROJECTS = f"""#+TITLE: Projects
#+STARTUP: overview
#+TODO: BACKLOG TODO ONGOING PAUSED | REVIEW DONE MERGED CANCELLED

* Widget-Kit
** ONGOING [[{GH}/pull/7][PR #7]] - Reject duplicate dates :mmm:
:PROPERTIES:
:SLUG: reject-dates
:PR: {GH}/pull/7
:BRANCH: fix/7-dates
:STATUS: draft PR open [2026-11-20]
:END:
Draft PR that rejects duplicate dates.

Pending:
- [X] write the fix
- [ ] address review
- [ ] re-run CI

NEXT: wait for review.

*** Context
Background.

Done:
- [2026-11-20] opened the PR

** TODO [[{GH}/issues/9][Issue #9]] - Bare issue
:PROPERTIES:
:SLUG: bare-issue
:ISSUE: {GH}/issues/9
:END:
Only a summary.

** MERGED [[{GH}/pull/8][PR #8]] - Closed one
:PROPERTIES:
:SLUG: closed-one
:STATUS: merged [2026-11-01]
:END:
Merged.

*** Context
Done:
- [2026-11-01] merged

** CANCELLED Dropped one
:PROPERTIES:
:SLUG: dropped-one
:END:
Dropped.

Pending:
- [ ] never done
* dotfiles
** ONGOING Child heading entry
:PROPERTIES:
:SLUG: with-child
:END:
Summary.
*** TODO a child task
NEXT: child next
"""

WORK = f"""#+TITLE: Work
#+TODO: BACKLOG TODO ONGOING WAITING PAUSED | REVIEW DONE MERGED CANCELLED
* Client
** ONGOING [[{GH}/pull/30][PR #30]] - Work PR
:PROPERTIES:
:SLUG: work-entry
:PR: {GH}/pull/30
:BRANCH: feat/work
:END:
Work PR.

Pending:
- [X] decide: rename the helper? (recommended: keep the name)
- [X] approve: reply to the review (draft in /tmp/x.md)
- [ ] push

NEXT: answer the decide: line above

*** Context
Done:
- [2026-11-02] opened
"""

TASKS = """#+SEQ_TODO: TODO ONGOING | REVIEW DONE

* Tasks to be reviewed
** TODO Renew passport :admin:
:PROPERTIES:
:SLUG: renew-passport
:END:

Need a new passport.

Done:
- booked a slot

Pending:
- [ ] go to the office
NEXT: go to the office on Monday.
** TODO Other task
:PROPERTIES:
:SLUG: other-task
:END:
Some task.
NEXT: do it.
"""

FAKE_EMACSCLIENT = r"""#!/usr/bin/env python3
import os, sys, time
d = os.environ["FAKE_DIR"]
expr = sys.argv[-1]
with open(os.path.join(d, "emacsclient.log"), "a") as f:
    f.write(expr.replace("\n", " ") + "\n")
time.sleep(float(os.environ.get("FAKE_EMACS_SLEEP", "0")))
if os.environ.get("FAKE_EMACS_FAIL"):
    sys.exit(1)
if "revert-buffer" in expr:
    print("t")
    sys.exit(0)
states = os.environ.get("FAKE_BUFFER", "none").split(",")
count = os.path.join(d, "emacsclient.count")
n = int(open(count).read()) if os.path.exists(count) else 0
open(count, "w").write(str(n + 1))
print('"%s"' % states[min(n, len(states) - 1)])
"""


class Env:
    def __init__(self, tmp_path):
        self.dir = tmp_path
        self.projects = tmp_path / "org" / "projects.org"
        self.work = tmp_path / "work" / "work.org"
        self.tasks = tmp_path / "org" / "tasks.org"
        for path, text in ((self.projects, PROJECTS), (self.work, WORK), (self.tasks, TASKS)):
            path.parent.mkdir(parents=True, exist_ok=True)
            path.write_text(text)
        bin_dir = tmp_path / "bin"
        bin_dir.mkdir()
        (bin_dir / "emacsclient").write_text(FAKE_EMACSCLIENT)
        (bin_dir / "emacsclient").chmod(0o755)
        self.state = tmp_path / "state"
        self.env = dict(os.environ, PATH=f"{bin_dir}:{os.environ['PATH']}",
                        HOME=str(tmp_path / "home"), FAKE_DIR=str(tmp_path),
                        TRACK_ENTRY_STATE=str(self.state),
                        PR_SHEPHERD_ORG_FILES=f"{self.projects}:{self.work}:{self.tasks}")

    def run(self, *args, expect=0, **extra):
        r = subprocess.run(["python3", str(SCRIPT), *args], env=dict(self.env, **extra),
                           capture_output=True, text=True, timeout=30)
        assert r.returncode == expect, r.stdout + r.stderr
        return r.stdout + r.stderr

    def popen(self, *args, **extra):
        return subprocess.Popen(["python3", str(SCRIPT), *args], env=dict(self.env, **extra),
                                stdout=subprocess.PIPE, stderr=subprocess.STDOUT, text=True)

    def emacs_log(self):
        path = self.dir / "emacsclient.log"
        return path.read_text().splitlines() if path.exists() else []


@pytest.fixture
def env(tmp_path):
    return Env(tmp_path)


def entry(path, slug):
    """The lines of the entry with `slug`, from its heading to the next
    heading of the same or a higher level."""
    lines = path.read_text().split("\n")
    at = lines.index(f":SLUG: {slug}") - 2
    level = len(lines[at].split(" ")[0])
    end = next((i for i in range(at + 1, len(lines))
                if lines[i].startswith("*") and len(lines[i].split(" ")[0]) <= level),
               len(lines))
    return lines[at:end]


def outside(text, slug):
    """`text` without the lines of the entry with `slug`."""
    lines = text.split("\n")
    at = lines.index(f":SLUG: {slug}") - 2
    level = len(lines[at].split(" ")[0])
    end = next((i for i in range(at + 1, len(lines))
                if lines[i].startswith("*") and len(lines[i].split(" ")[0]) <= level),
               len(lines))
    return lines[:at] + lines[end:]


# show and lookup


def test_show_prints_the_entry(env):
    out = env.run("bare-issue", "show")
    assert out.splitlines() == [
        f"** TODO [[{GH}/issues/9][Issue #9]] - Bare issue", ":PROPERTIES:",
        ":SLUG: bare-issue", f":ISSUE: {GH}/issues/9", ":END:", "Only a summary."]
    assert "reject-dates" in env.run("reject-dates", "show")
    assert not env.state.exists()  # show only reads


def test_unknown_or_duplicate_slug_fails(env):
    assert "no entry" in env.run("nope", "show", expect=1)
    env.work.write_text(env.work.read_text() + "** TODO Copy\n:PROPERTIES:\n"
                        ":SLUG: bare-issue\n:END:\n")
    out = env.run("bare-issue", "status", "x", expect=1)
    assert "2 entries" in out and "work.org" in out and "projects.org" in out


def test_usage_errors_exit_2(env):
    assert "track-entry <slug> <op>" in env.run(expect=2)
    env.run("bare-issue", "frobnicate", expect=2)
    env.run("bare-issue", "keyword", expect=2)
    env.run("bare-issue", "decide", "why?", expect=2)


# keyword


def test_keyword_sets_a_declared_keyword(env):
    out = env.run("bare-issue", "keyword", "ONGOING")
    assert "TODO -> ONGOING" in out and len(out.strip().splitlines()) == 1
    assert entry(env.projects, "bare-issue")[0] == (
        f"** ONGOING [[{GH}/issues/9][Issue #9]] - Bare issue")
    env.run("work-entry", "keyword", "WAITING")
    assert entry(env.work, "work-entry")[0].startswith("** WAITING [[")


def test_keyword_must_be_declared_in_that_file(env):
    before = env.projects.read_text()
    out = env.run("bare-issue", "keyword", "WAITING", expect=1)  # only work.org has it
    assert "not a keyword" in out
    env.run("bare-issue", "keyword", "ongoing", expect=1)
    assert env.projects.read_text() == before


def test_closed_keyword_is_refused_while_work_is_open(env):
    before = env.projects.read_text()
    out = env.run("reject-dates", "keyword", "MERGED", expect=1)
    assert "open box" in out and "NEXT:" in out and "first" in out
    assert env.projects.read_text() == before
    env.run("reject-dates", "tick", "address review")
    env.run("reject-dates", "tick", "re-run")
    out = env.run("reject-dates", "keyword", "MERGED", expect=1)
    assert "NEXT:" in out and "open box" not in out
    env.run("reject-dates", "next", "--clear")
    env.run("reject-dates", "keyword", "MERGED")
    assert entry(env.projects, "reject-dates")[0].startswith("** MERGED [[")


def test_closed_keyword_is_refused_with_only_a_next_line(env):
    env.run("other-task", "keyword", "DONE", expect=1)
    env.run("other-task", "next", "--clear")
    env.run("other-task", "keyword", "DONE")


# status and prop


def test_status_replaces_or_adds_the_property(env):
    env.run("reject-dates", "status", "ready", "for", "review")
    assert ":STATUS: ready for review" in entry(env.projects, "reject-dates")
    env.run("bare-issue", "status", "assessed [2026-12-01]")
    assert entry(env.projects, "bare-issue")[1:6] == [
        ":PROPERTIES:", ":SLUG: bare-issue", f":ISSUE: {GH}/issues/9",
        ":STATUS: assessed [2026-12-01]", ":END:"]


def test_prop_sets_any_property_but_the_slug(env):
    env.run("reject-dates", "prop", "BRANCH", "fix/7-new")
    env.run("reject-dates", "prop", "SESSION", "abc")
    lines = entry(env.projects, "reject-dates")
    assert ":BRANCH: fix/7-new" in lines and lines[lines.index(":END:") - 1] == ":SESSION: abc"
    before = env.projects.read_text()
    for name in ("SLUG", "slug"):
        assert "never change" in env.run("reject-dates", "prop", name, "other", expect=1)
    assert env.projects.read_text() == before


def test_text_with_a_newline_is_refused(env):
    before = env.projects.read_text()
    env.run("bare-issue", "status", "a\nb", expect=1)
    assert env.projects.read_text() == before


# next


def test_next_replaces_the_line(env):
    out = env.run("reject-dates", "next", "check CI")
    assert "NEXT:" in out
    lines = entry(env.projects, "reject-dates")
    assert [x for x in lines if x.startswith("NEXT:")] == ["NEXT: check CI"]
    assert lines.index("NEXT: check CI") < lines.index("*** Context")


def test_next_is_added_at_the_end_of_the_body(env):
    env.run("bare-issue", "next", "look at it")
    assert entry(env.projects, "bare-issue")[5:] == [
        "Only a summary.", "", "NEXT: look at it", ""]


def test_next_goes_above_the_first_sub_heading(env):
    env.run("with-child", "next", "write the summary")
    assert entry(env.projects, "with-child")[4:] == [
        "Summary.", "", "NEXT: write the summary", "", "*** TODO a child task",
        "NEXT: child next", ""]


def test_next_keeps_only_one_line(env):
    text = env.projects.read_text().replace("NEXT: wait for review.",
                                            "NEXT: old one\nNEXT: wait for review.")
    env.projects.write_text(text)
    env.run("reject-dates", "next", "new one")
    assert [x for x in entry(env.projects, "reject-dates")
            if x.startswith("NEXT:")] == ["NEXT: new one"]


def test_next_clear_removes_the_line(env):
    env.run("reject-dates", "next", "--clear")
    lines = entry(env.projects, "reject-dates")
    assert not [x for x in lines if x.startswith("NEXT:")]
    at = lines.index("- [ ] re-run CI")
    assert lines[at + 1:at + 3] == ["", "*** Context"]


# pending, tick, decide


def test_pending_appends_to_the_list(env):
    env.run("reject-dates", "pending", "update the docs")
    lines = entry(env.projects, "reject-dates")
    at = lines.index("- [ ] re-run CI")
    assert lines[at + 1:at + 3] == ["- [ ] update the docs", ""]


def test_pending_creates_the_list(env):
    env.run("bare-issue", "pending", "reproduce it")
    assert entry(env.projects, "bare-issue")[5:] == [
        "Only a summary.", "", "Pending:", "- [ ] reproduce it", ""]
    env.run("other-task", "pending", "call them")
    assert entry(env.tasks, "other-task")[4:] == [
        "Some task.", "", "Pending:", "- [ ] call them", "", "NEXT: do it.", ""]


def test_tick_ticks_one_box(env):
    env.run("reject-dates", "tick", "address")
    lines = entry(env.projects, "reject-dates")
    assert "- [X] address review" in lines and "- [ ] re-run CI" in lines


def test_tick_refuses_zero_or_several_matches(env):
    before = env.projects.read_text()
    assert "no open box" in env.run("reject-dates", "tick", "write the fix", expect=1)
    out = env.run("reject-dates", "tick", "re", expect=1)
    assert "2 open boxes" in out and "address review" in out and "re-run CI" in out
    assert env.projects.read_text() == before


def test_decide_adds_the_line_and_points_next_at_it(env):
    env.run("bare-issue", "decide", "close", "it?", "--recommended", "keep", "it", "open")
    assert entry(env.projects, "bare-issue")[5:] == [
        "Only a summary.", "", "Pending:",
        "- [ ] decide: close it? (recommended: keep it open)", "",
        "NEXT: answer the decide: line above", ""]


def load_shepherd():
    loader = importlib.machinery.SourceFileLoader("pr_shepherd", str(SHEPHERD))
    spec = importlib.util.spec_from_loader("pr_shepherd", loader)
    module = importlib.util.module_from_spec(spec)
    loader.exec_module(module)
    return module


def test_decided_and_posted_rewrite_ticked_lines(env):
    shepherd = load_shepherd()
    [before] = shepherd.open_entries([str(env.work)])
    assert len(before["ticked"]) == 2
    env.run("work-entry", "decided", "rename", "rename the helper?, kept the name")
    env.run("work-entry", "posted", "reply", f"reply to the review, {GH}/pull/30#c1")
    lines = entry(env.work, "work-entry")
    assert f"- [X] decided [{TODAY}]: rename the helper?, kept the name" in lines
    assert f"- [X] posted [{TODAY}]: reply to the review, {GH}/pull/30#c1" in lines
    [after] = shepherd.open_entries([str(env.work)])
    assert after["ticked"] == []
    # Only ticked lines of the right kind.
    env.run("work-entry", "decided", "push", "x", expect=1)
    env.run("work-entry", "posted", "rename", "x", expect=1)


# done


def test_done_appends_to_the_context_log(env):
    env.run("reject-dates", "done", "pushed abc1234 (=git log -1=)")
    lines = entry(env.projects, "reject-dates")
    assert lines[-3:] == ["- [2026-11-20] opened the PR",
                          f"- [{TODAY}] pushed abc1234 (=git log -1=)", ""]


def test_done_creates_context_and_done(env):
    env.run("bare-issue", "done", "assessed")
    assert entry(env.projects, "bare-issue")[5:] == [
        "Only a summary.", "", "*** Context", "Done:", f"- [{TODAY}] assessed", ""]
    env.run("with-child", "done", "started")
    assert entry(env.projects, "with-child")[4:9] == [
        "Summary.", "", "*** Context", "Done:", f"- [{TODAY}] started"]
    assert entry(env.projects, "with-child")[9:11] == ["", "*** TODO a child task"]


def test_done_follows_the_tasks_layout(env):
    env.run("renew-passport", "done", "paid the fee")
    lines = entry(env.tasks, "renew-passport")
    at = lines.index("- booked a slot")
    assert lines[at + 1:at + 3] == [f"- [{TODAY}] paid the fee", ""]
    assert "*** Context" not in lines
    env.run("other-task", "done", "found the form")
    assert entry(env.tasks, "other-task")[4:] == [
        "Some task.", "", "Done:", f"- [{TODAY}] found the form", "", "NEXT: do it.", ""]


# Validation and safety


def test_change_touches_only_the_entry(env):
    before = env.projects.read_text()
    for args in (("status", "x"), ("next", "y"), ("pending", "z"), ("done", "w"),
                 ("keyword", "PAUSED")):
        env.run("bare-issue", *args)
    assert outside(env.projects.read_text(), "bare-issue") == outside(before, "bare-issue")
    assert env.work.read_text() == WORK and env.tasks.read_text() == TASKS


def test_validation_failure_leaves_the_file_untouched(env):
    before = env.projects.read_text()
    mtime = env.projects.stat().st_mtime_ns
    for args in (("pending", "more work"), ("next", "something"),
                 ("decide", "reopen?", "--recommended", "no")):
        out = env.run("closed-one", *args, expect=1)
        assert "MERGED" in out
    assert env.projects.read_text() == before
    assert env.projects.stat().st_mtime_ns == mtime
    assert sorted(p.name for p in env.projects.parent.iterdir()) == ["projects.org", "tasks.org"]


def test_broken_closed_entry_must_be_reopened_first(env):
    out = env.run("dropped-one", "done", "noted", expect=1)
    assert "keyword TODO" in out or "keyword ONGOING" in out
    env.run("dropped-one", "keyword", "TODO")
    env.run("dropped-one", "done", "noted")


def test_unsaved_buffer_is_refused(env):
    before = env.projects.read_text()
    out = env.run("bare-issue", "status", "x", expect=1, FAKE_BUFFER="modified")
    assert "unsaved" in out
    assert env.projects.read_text() == before
    assert not [x for x in env.emacs_log() if "revert-buffer" in x]


def test_write_keeps_the_file_mode(env):
    env.projects.chmod(0o640)
    env.run("bare-issue", "status", "x")
    assert env.projects.stat().st_mode & 0o777 == 0o640
    assert sorted(p.name for p in env.projects.parent.iterdir()) == ["projects.org", "tasks.org"]
    assert (env.state / "projects.org.lock").exists()


def test_unchanged_entry_is_not_written(env):
    mtime = env.projects.stat().st_mtime_ns
    assert "unchanged" in env.run("reject-dates", "status", "draft PR open [2026-11-20]")
    assert env.projects.stat().st_mtime_ns == mtime


@pytest.mark.parametrize("states, reverted", [
    ("none", False),
    ("clean", True),
    ("clean,modified", False),  # edited in Emacs while track-entry wrote
])
def test_emacs_reverts_only_an_unmodified_buffer(env, states, reverted):
    env.run("bare-issue", "status", "x", FAKE_BUFFER=states)
    reverts = [x for x in env.emacs_log() if "revert-buffer" in x]
    assert bool(reverts) == reverted
    if reverted:
        assert str(env.projects) in reverts[0]


def test_concurrent_writers_serialize(env):
    procs = [env.popen("reject-dates", "pending", f"step {n}", FAKE_EMACS_SLEEP="0.5")
             for n in (1, 2)]
    outs = [p.communicate(timeout=30)[0] for p in procs]
    assert [p.returncode for p in procs] == [0, 0], outs
    lines = entry(env.projects, "reject-dates")
    assert "- [ ] step 1" in lines and "- [ ] step 2" in lines


# Unattended runs: the org files are read-only in the sandbox, so ops queue


def test_run_ops_queue_and_are_checked_but_not_written(env):
    queue = env.dir / "drafts" / "track-entry.jsonl"
    run = dict(PR_SHEPHERD_RUN="1", PR_SHEPHERD_SLUG="reject-dates", TRACK_ENTRY_QUEUE=str(queue))
    before = env.projects.read_text()
    assert "queued" in env.run("reject-dates", "status", "review addressed", **run)
    assert "queued" in env.run("reject-dates", "tick", "address review", **run)
    assert env.projects.read_text() == before
    assert [json.loads(x) for x in queue.read_text().splitlines()] == [
        ["reject-dates", "status", "review addressed"],
        ["reject-dates", "tick", "address review"]]
    # show includes the queued ops; an op that no longer applies is refused.
    shown = env.run("reject-dates", "show", **run)
    assert ":STATUS: review addressed" in shown and "- [X] address review" in shown
    assert "no open box" in env.run("reject-dates", "tick", "address review", expect=1, **run)
    assert len(queue.read_text().splitlines()) == 2
    assert env.emacs_log() == []


# approve: the line keeps the hash of the draft it approves


def drafts(env, slug="reject-dates"):
    """The drafts folder of `slug`, next to the PR_SHEPHERD_STATE of the env."""
    path = env.dir / "shepherd" / "drafts" / slug
    path.mkdir(parents=True, exist_ok=True)
    env.env["PR_SHEPHERD_STATE"] = str(env.dir / "shepherd" / "seen.json")
    return path


def sha12(*parts):
    import hashlib
    return hashlib.sha256(b"".join(parts)).hexdigest()[:12]


def test_approve_keeps_the_hash_and_path_of_the_draft(env):
    d = drafts(env)
    (d / "comment.md").write_text("Thanks, all done.")
    env.run("reject-dates", "approve", "comment.md", "comment", "on", "the", "PR")
    lines = entry(env.projects, "reject-dates")
    want = (f"- [ ] approve: comment on the PR (sha256:{sha12(b'Thanks, all done.')} "
            f"draft {d / 'comment.md'})")
    assert want in lines
    assert "NEXT: answer the approve: line above" in lines


def test_approve_hash_covers_the_files_a_manifest_lists(env):
    d = drafts(env)
    (d / "reply.md").write_text("one")
    (d / "push.json").write_text(json.dumps({"push": True, "head": "abc",
                                             "replies": [{"comment_id": 1, "file": "reply.md"}]}))
    env.run("reject-dates", "approve", "push.json", "push", "and", "reply")
    (d / "reply.md").write_text("two")
    env.run("reject-dates", "approve", "push.json", "push", "and", "reply", "again")
    hashes = [x.split("(sha256:")[1][:12] for x in entry(env.projects, "reject-dates")
              if x.startswith("- [ ] approve:")]
    assert len(hashes) == 2 and hashes[0] != hashes[1]


@pytest.mark.parametrize("name", ["../outside.md", "/etc/hostname", "link.md", "missing.md"])
def test_approve_takes_only_a_file_in_the_drafts(env, name):
    d = drafts(env)
    (d.parent / "outside.md").write_text("x")
    (d / "link.md").symlink_to(d.parent / "outside.md")
    before = env.projects.read_text()
    assert "drafts" in env.run("reject-dates", "approve", name, "post", "it", expect=1)
    assert env.projects.read_text() == before


def test_decided_also_closes_an_approve_line(env):
    env.run("work-entry", "decided", "reply to the review", "draft changed, not posted")
    assert f"- [X] decided [{TODAY}]: draft changed, not posted" in entry(env.work, "work-entry")


@pytest.mark.parametrize("args, why", [
    (("bare-issue", "status", "x"), "its own entry"),
    (("reject-dates", "prop", "BRANCH", "main"), "prop"),
    (("reject-dates", "decided", "x", "y"), "decided"),
    (("reject-dates", "posted", "x", "y"), "posted"),
    (("reject-dates", "tick", "decide: keep it"), "decide: and approve: lines"),
])
def test_a_run_cannot_answer_for_pablo(env, args, why):
    env.run("reject-dates", "decide", "keep it?", "--recommended", "yes")
    queue = env.dir / "drafts" / "track-entry.jsonl"
    run = dict(PR_SHEPHERD_RUN="1", PR_SHEPHERD_SLUG="reject-dates", TRACK_ENTRY_QUEUE=str(queue))
    assert why in env.run(*args, expect=1, **run)
    assert not queue.exists()
    # Without a queue (the poller applying one) the same limits hold.
    run.pop("TRACK_ENTRY_QUEUE")
    assert why in env.run(*args, expect=1, **run)
    assert "queued" in env.run("reject-dates", "tick", "re-run CI", **dict(
        run, TRACK_ENTRY_QUEUE=str(queue)))


@pytest.mark.parametrize("text", ["decide: x (recommended: y)", "approve: x (sha256:0 draft /x)"])
def test_a_run_cannot_add_decide_or_approve_lines_by_hand(env, text):
    queue = env.dir / "drafts" / "track-entry.jsonl"
    run = dict(PR_SHEPHERD_RUN="1", PR_SHEPHERD_SLUG="reject-dates", TRACK_ENTRY_QUEUE=str(queue))
    assert "pending" in env.run("reject-dates", "pending", text, expect=1, **run)
    assert not queue.exists()


# One writer: orgwrite.py fails closed when Emacs cannot say


def test_emacs_that_fails_to_answer_counts_as_unsaved(env):
    before = env.projects.read_text()
    out = env.run("reject-dates", "status", "x", expect=1, FAKE_EMACS_FAIL="1")
    assert "Emacs did not answer" in out
    assert env.projects.read_text() == before
