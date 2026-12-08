"""Tests for local/.local/bin/corne-rgb-alert, the Stop/Notification/StopFailure hook.

Each test runs the real script on a Claude Code hook payload. A fake `hid`
module reports a "keyboard" whose device node is a temp file, so the packet
lands there instead of on the real keyboard.
"""

import json
import os
import subprocess
import sys
from pathlib import Path

import pytest

SCRIPT = Path(__file__).resolve().parents[1] / "local/.local/bin/corne-rgb-alert"

FAKE_HID = """
import os
def enumerate():
    return [{"usage_page": 0xFF60, "usage": 0x0061, "path": os.environ["FAKE_HIDRAW"]}]
"""


@pytest.fixture
def run(tmp_path):
    (tmp_path / "hid.py").write_text(FAKE_HID)
    device = tmp_path / "hidraw"

    def run(payload, **env):
        device.write_bytes(b"")
        full_env = {k: v for k, v in os.environ.items() if k != "CLAUDE_QUIET"}
        full_env.update(PYTHONPATH=str(tmp_path), FAKE_HIDRAW=str(device), **env)
        r =subprocess.run([sys.executable, str(SCRIPT)], input=json.dumps(payload),
                           env=full_env, capture_output=True, text=True)
        assert r.returncode == 0, r.stderr
        return device.read_bytes()

    return run


def test_stop_sends_done(run):
    assert run({"hook_event_name": "Stop"})[:2] == bytes([0x01, 0])


def test_permission_prompt_sends_blocked(run):
    payload = {"hook_event_name": "Notification", "notification_type": "permission_prompt"}
    assert run(payload)[:2] == bytes([0x01, 1])


def test_question_sends_blocked(run):
    payload = {"hook_event_name": "Notification", "notification_type": "elicitation_dialog"}
    assert run(payload)[:2] == bytes([0x01, 1])


def test_idle_notification_sends_done(run):
    payload = {"hook_event_name": "Notification", "notification_type": "idle_prompt"}
    assert run(payload)[:2] == bytes([0x01, 0])


def test_stop_failure_sends_offline(run):
    assert run({"hook_event_name": "StopFailure"})[:2] == bytes([0x01, 2])


def test_packet_is_32_bytes(run):
    assert len(run({"hook_event_name": "Stop"})) == 32


def test_claude_quiet_sends_nothing(run):
    assert run({"hook_event_name": "Stop"}, CLAUDE_QUIET="1") == b""
