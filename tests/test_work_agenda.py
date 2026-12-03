"""Tests for the Work agenda command and ao/appt-notify in emacs/org-config.el.

Runs Emacs in batch mode and evaluates only the forms under test from
org-config.el (the rest of the file needs the full package set): the NEXT:
helpers, the "w" entry of `org-agenda-custom-commands', and ao/appt-notify.
"""

import shutil
import subprocess
from datetime import date, timedelta
from pathlib import Path

import pytest

CONFIG = Path(__file__).resolve().parents[1] / "emacs/org-config.el"

pytestmark = pytest.mark.skipif(shutil.which("emacs") is None, reason="emacs not installed")

READ_FORMS = """
(defun test/read-form (start)
  (with-temp-buffer
    (insert-file-contents "{config}")
    (search-forward start)
    (goto-char (match-beginning 0))
    (read (current-buffer))))
"""


def run_emacs(body):
    elisp = "(progn " + READ_FORMS.format(config=CONFIG) + body + ")"
    result = subprocess.run(
        ["emacs", "-Q", "--batch", "--eval", elisp], capture_output=True, text=True
    )
    assert result.returncode == 0, result.stderr
    return result.stdout


AGENDA = """
(require 'org)
(require 'org-agenda)
(dolist (name '("(defun ao/entry-next-action" "(defun ao/agenda-skip-unless-next"
                "(defun ao/agenda-skip-for-pickup" "(defun ao/agenda-skip-unless-stuck"
                "(defun ao/agenda-skip-unless-under" "(defun ao/agenda-insert-next-actions"))
  (eval (test/read-form name) t))
(defvar my-org-work-files '("{work}"))
(let ((command (eval (list '\\` (test/read-form "(\\"{key}\\" \\"")) t)))
  (setq org-agenda-files '("{personal}" "{work}")
        org-agenda-custom-commands (list command))
  (org-agenda nil "{key}")
  (princ (with-current-buffer org-agenda-buffer-name
           (buffer-substring-no-properties (point-min) (point-max)))))
"""


def write_files(tmp_path):
    today = date.today()
    work = tmp_path / "work.org"
    work.write_text(
        "#+TODO: TODO ONGOING WAITING PAUSED | DONE CANCELLED\n"
        "* Inbox\n"
        "** TODO Fresh capture\n"
        "* Client\n"
        ":PROPERTIES:\n:CATEGORY: ClientCo\n:END:\n"
        "** ONGOING Billable task\n"
        "NEXT: write the report.\n"
        "** TODO Due soon\n"
        f"DEADLINE: <{today + timedelta(days=3):%Y-%m-%d %a}>\n"
        "** TODO No next line\n"
        "** WAITING Answer from the client\n"
        "NEXT: ping on Monday.\n"
        "** PAUSED Someday idea\n"
        "NEXT: hidden while paused.\n"
        "** DONE Old work\n"
        f"CLOSED: [{today - timedelta(days=40):%Y-%m-%d %a}]\n"
        "** DONE Recent work\n"
        f"CLOSED: [{today - timedelta(days=3):%Y-%m-%d %a}]\n"
    )
    personal = tmp_path / "personal.org"
    personal.write_text(
        "#+TODO: TODO ONGOING WAITING PAUSED | DONE CANCELLED\n"
        "* Home\n"
        "** TODO Personal task\n"
        "NEXT: not billable.\n"
        "** TODO Forgotten personal task\n"
    )
    return work, personal


def agenda(tmp_path, key):
    work, personal = write_files(tmp_path)
    return run_emacs(AGENDA.format(work=work, personal=personal, key=key))


def test_work_view_shows_only_work_files(tmp_path):
    out = agenda(tmp_path, "w")
    today_block, rest = out.split("Next 14 days", 1)
    upcoming, pickup = rest.split("Pick up", 1)
    assert "Due soon" in upcoming
    assert "ClientCo" in pickup and "Billable task" in pickup
    assert "NEXT: write the report." in pickup
    assert "No next line" not in pickup
    assert "Someday idea" not in pickup
    assert "Personal task" not in out


def test_pickup_hides_paused_and_shows_category(tmp_path):
    out = agenda(tmp_path, "p")
    lines = out.splitlines()
    billable = next(l for l in lines if "Billable task" in l)
    personal = next(l for l in lines if "Personal task" in l)
    assert billable.split()[0] == "ClientCo"
    assert personal.split()[0] == "personal"
    assert "Someday idea" not in out
    assert "Forgotten personal task" not in out


def test_weekly_review_blocks(tmp_path):
    out = agenda(tmp_path, "r")
    inbox, rest = out.split("Stuck:", 1)
    stuck, rest = rest.split("Waiting", 1)
    waiting, rest = rest.split("Next 14 days", 1)
    upcoming, archive = rest.split("Archive:", 1)
    assert "Fresh capture" in inbox and "Billable task" not in inbox
    assert "No next line" in stuck and "Forgotten personal task" in stuck
    assert "Fresh capture" in stuck  # undated inbox entries are stuck too
    for name in ("Billable task", "Due soon", "Someday idea", "Old work"):
        assert name not in stuck
    assert "Answer from the client" in waiting
    assert "Due soon" in upcoming
    assert "Old work" in archive and "Recent work" not in archive


APPT = """
(defvar test/sent nil)
(defun ao/notify (title body &optional _urgency) (push (list title body) test/sent))
(eval (test/read-form "(defun ao/appt-notify") t)
(ao/appt-notify "10" "14:00" "Group meeting")
(ao/appt-notify '("5" "10") "14:00" '("Weekly sync" "1:1"))
(prin1 (reverse test/sent))
"""


def test_appt_notify_sends_one_notification_per_reminder():
    out = run_emacs(APPT)
    assert out == (
        '(("In 10 min" "Group meeting") ("In 5 min" "Weekly sync") ("In 10 min" "1:1"))'
    )
