"""Tests for claude-fleet (waybar counts, next session), link-open (path parsing)
and claude-statusline (context meter)."""

import importlib.machinery
import importlib.util
import json
import subprocess
from pathlib import Path

BIN = Path(__file__).resolve().parents[1] / "local/.local/bin"


def load(name):
    loader = importlib.machinery.SourceFileLoader(name.replace("-", "_"), str(BIN / name))
    spec = importlib.util.spec_from_loader(loader.name, loader)
    module = importlib.util.module_from_spec(spec)
    loader.exec_module(module)
    return module


fleet = load("claude-fleet")
link = load("link-open")

SESSIONS = [
    {"id": "a", "name": "old-done", "state": "done", "startedAt": 1},
    {"id": "b", "name": "busy", "state": "working", "startedAt": 2},
    {"id": "c", "name": "asks", "state": "needs_input", "startedAt": 3},
    {"id": "d", "name": "new-done", "state": "done", "startedAt": 4},
]


def test_bar_counts_and_unknown_state_needs_you():
    out = json.loads(fleet.bar(SESSIONS))
    assert out["text"] == "! 1 ● 2 ○ 1"
    assert out["class"] == "needs"
    assert out["tooltip"].splitlines()[0].startswith("! asks")


def test_bar_empty_hides_module():
    assert json.loads(fleet.bar([]))["text"] == ""


def test_pick_needs_you_first_then_done_oldest_first_and_wraps():
    order = []
    last = ""
    for _ in range(4):
        last = fleet.pick(SESSIONS, last)["id"]
        order.append(last)
    assert order == ["c", "a", "d", "c"]


def test_pick_none_when_all_work():
    assert fleet.pick([SESSIONS[1]], "") is None


def test_split_position():
    assert link.split_position("src/app.py:42") == ("src/app.py", 42, None)
    assert link.split_position("src/app.py:42:7") == ("src/app.py", 42, 7)
    assert link.split_position("/x/notes.org#L9") == ("/x/notes.org", 9, None)
    assert link.split_position("~/a.md") == ("~/a.md", None, None)


def statusline(payload):
    return subprocess.run([str(BIN / "claude-statusline")], input=json.dumps(payload),
                          capture_output=True, text=True, check=True).stdout


def test_statusline_colors_context_share(tmp_path):
    base = {"model": {"display_name": "Opus"}, "workspace": {"current_dir": str(tmp_path)}}
    assert "\033[32mctx 12%" in statusline({**base, "context_window": {"used_percentage": 12.4}})
    assert "\033[33mctx 50%" in statusline({**base, "context_window": {"used_percentage": 50}})
    assert "\033[31mctx 91%" in statusline({**base, "context_window": {"used_percentage": 91}})


def test_statusline_without_context_data(tmp_path):
    out = statusline({"model": {"display_name": "Opus"}, "workspace": {"current_dir": str(tmp_path)}})
    assert out == f"Opus · {tmp_path.name}\n"
