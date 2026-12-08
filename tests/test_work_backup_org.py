"""Tests for local/.local/bin/work-backup-org."""

import os
import re
import subprocess
from datetime import date, timedelta
from pathlib import Path

SCRIPT = Path(__file__).resolve().parents[1] / "local/.local/bin/work-backup-org"

WORK = """#+TITLE: Work

* Inbox
** TODO Something else
* Projects
"""


def run(org, result):
    env = {k: v for k, v in os.environ.items() if k != "INVOCATION_ID"}
    env.update(WORK_ORG=str(org), SERVICE_RESULT=result, EXIT_STATUS="1")
    r = subprocess.run([str(SCRIPT)], env=env, capture_output=True, text=True)
    assert r.returncode == 0, r.stderr
    return org.read_text()


def entry(text):
    """The backup entry, from its heading to the next heading."""
    lines = text.split("\n")
    start = next(i for i, x in enumerate(lines) if x.startswith("*") and " Work backup" in x)
    end = next((i for i in range(start + 1, len(lines)) if lines[i].startswith("*")), len(lines))
    return lines[start:end]


def scheduled(day):
    return f"SCHEDULED: <{day:%Y-%m-%d %a} .+2d>"


def test_success_creates_entry_under_inbox_scheduled_in_two_days(tmp_path):
    org = tmp_path / "work.org"
    org.write_text(WORK)
    text = run(org, "success")
    lines = text.split("\n")
    assert lines.index("** TODO Work backup :maintenance:") == lines.index("** TODO Something else") + 1
    e = entry(text)
    assert e[1] == scheduled(date.today() + timedelta(days=2))
    assert ":WORK_BACKUP: status" in e
    assert any(x.startswith(":LAST_REPEAT: [") for x in e)
    assert not any(x.startswith("NEXT:") for x in e)
    assert text.endswith("* Projects\n")


def test_failure_keeps_schedule_and_adds_next_line(tmp_path):
    org = tmp_path / "work.org"
    org.write_text(WORK)
    run(org, "success")
    ok = entry(org.read_text())
    e = entry(run(org, "exit-code"))
    assert e[1] == ok[1]  # schedule unchanged: the entry goes overdue if no run succeeds
    assert [x for x in e if x.startswith(":LAST_REPEAT:")] == [
        x for x in ok if x.startswith(":LAST_REPEAT:")
    ]
    assert any(x.startswith("NEXT:") for x in e)
    assert any("FAILED" in x and "exit-code" in x for x in e)


def test_success_after_failure_clears_next_line(tmp_path):
    org = tmp_path / "work.org"
    org.write_text(WORK)
    run(org, "exit-code")
    e = entry(run(org, "success"))
    assert not any(x.startswith("NEXT:") or "FAILED" in x for x in e)


def test_first_run_failing_schedules_today(tmp_path):
    org = tmp_path / "work.org"
    org.write_text(WORK)
    e = entry(run(org, "exit-code"))
    assert e[1] == scheduled(date.today())


def test_refiled_entry_keeps_its_level_and_place(tmp_path):
    org = tmp_path / "work.org"
    org.write_text(WORK)
    run(org, "success")
    text = org.read_text().replace("** TODO Work backup :maintenance:", "*** TODO Work backup :maintenance:")
    text = text.replace("* Projects\n", "") + "* Projects\n** Admin\n"
    moved = text.replace(
        "\n".join(entry(text)) + "\n", ""
    ) + "\n".join(entry(text)) + "\n"
    org.write_text(moved)
    after = run(org, "exit-code")
    assert after.count("Work backup") == 1
    assert "** Admin\n*** TODO Work backup :maintenance:" in after


def test_child_headings_survive_a_run(tmp_path):
    org = tmp_path / "work.org"
    org.write_text(WORK)
    run(org, "success")
    text = org.read_text().replace("* Projects\n", "*** Notes\nRestore steps.\n* Projects\n")
    org.write_text(text)
    after = run(org, "exit-code")
    assert "*** Notes\nRestore steps.\n* Projects\n" in after
    assert any(x.startswith("NEXT:") for x in entry(after))


def test_last_runs_list_keeps_five_newest_first(tmp_path):
    org = tmp_path / "work.org"
    org.write_text(WORK)
    for result in ["success", "exit-code", "success", "success", "timeout", "success"]:
        run(org, result)
    e = entry(org.read_text())
    assert e.count("Last runs:") == 1
    start = e.index("Last runs:") + 1
    items = [x for x in e[start:start + 6] if x.startswith("- ")]
    assert [x.split()[1] for x in items] == ["OK", "FAIL", "OK", "OK", "FAIL"]
    assert all(re.fullmatch(r"- (OK|FAIL) \[\d{4}-\d{2}-\d{2} \w{3} \d{2}:\d{2}\]", x) for x in items)


def test_entry_links_the_units_scripts_and_config(tmp_path):
    org = tmp_path / "work.org"
    org.write_text(WORK)
    body = "\n".join(entry(run(org, "success")))
    root = SCRIPT.parents[3]
    for rel in [
        "local/.config/systemd/user/work-backup.service",
        "local/.config/systemd/user/work-backup.timer",
        "local/.local/bin/work-backup",
        "local/.local/bin/work-backup-org",
    ]:
        target = str(root / rel).replace(str(Path.home()), "~", 1)
        assert f"[[file:{target}][" in body
        assert (root / rel).exists()
    assert "[[file:~/.config/work-backup/env][" in body
    assert "~journalctl --user -u work-backup" in body


def test_entry_says_its_body_is_generated(tmp_path):
    org = tmp_path / "work.org"
    org.write_text(WORK)
    e = entry(run(org, "success"))
    assert any("Edit the subheadings" in x for x in e)
