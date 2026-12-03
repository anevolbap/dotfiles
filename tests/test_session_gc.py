"""Tests for local/.local/bin/session-gc, the Claude Code session archiver.

Each test builds a fake config dir (projects/<dir>/<id>.jsonl plus an <id>/
folder), an org file, and a real git clone with one live worktree under
.claude/worktrees, found through WT_GC_GLOBS. Session ages are set with
os.utime. HOME points into tmp_path, so the real ~/.claude is never read.
"""

import datetime
import importlib.machinery
import importlib.util
import os
import re
import subprocess
import tarfile
import time
from pathlib import Path

import pytest

SCRIPT = Path(__file__).resolve().parents[1] / "local/.local/bin/session-gc"
TODAY = datetime.date.today().isoformat()
DAY = 86400
A, B, C = ("aaaaaaaa-0000-0000-0000-000000000001", "bbbbbbbb-0000-0000-0000-000000000002",
           "cccccccc-0000-0000-0000-000000000003")

ORG_HEAD = "#+TODO: BACKLOG TODO ONGOING WAITING PAUSED | REVIEW DONE MERGED CANCELLED\n* Project\n"


def enc(path):
    """Folder name Claude Code uses for a session started in PATH."""
    return re.sub(r"[^A-Za-z0-9]", "-", str(path))


class Env:
    def __init__(self, tmp_path):
        tmp_path = tmp_path.resolve()
        self.tmp = tmp_path
        home = tmp_path / "home"
        home.mkdir()
        self.config = tmp_path / "config"
        (self.config / "projects").mkdir(parents=True)
        self.org = tmp_path / "projects.org"
        self.org.write_text(ORG_HEAD)
        self.environ = {k: v for k, v in os.environ.items()
                        if not k.startswith(("SESSION_GC_", "PR_SHEPHERD_", "WT_GC_"))}
        repos = tmp_path / "repos"
        self.clone = repos / "proj"
        self.environ.update({
            "HOME": str(home),
            "SESSION_GC_CONFIGS": str(self.config),
            "PR_SHEPHERD_ORG_FILES": str(self.org),
            "WT_GC_GLOBS": f"{repos}/*/ {tmp_path}/no-match-*/",
            "GIT_CONFIG_NOSYSTEM": "1",
            "GIT_AUTHOR_NAME": "t", "GIT_AUTHOR_EMAIL": "t@t",
            "GIT_COMMITTER_NAME": "t", "GIT_COMMITTER_EMAIL": "t@t",
        })
        self.clone.mkdir(parents=True)
        (repos / "not-a-repo").mkdir()
        git = lambda *a: subprocess.run(["git", *a], cwd=self.clone, env=self.environ,
                                        check=True, capture_output=True)
        git("init", "-q", "-b", "main")
        git("commit", "-q", "--allow-empty", "-m", "init")
        git("worktree", "add", "-q", ".claude/worktrees/live", "-b", "live")
        self.main = enc(self.clone)
        self.live = enc(self.clone / ".claude/worktrees/live")
        self.gone = enc(self.clone / ".claude/worktrees/gone")

    def projects(self, config=None):
        return (config or self.config) / "projects"

    def session(self, folder, sid, age=30, config=None):
        """Create session SID in FOLDER, its .jsonl changed AGE days ago."""
        d = self.projects(config) / folder
        (d / sid / "subagents").mkdir(parents=True)
        (d / sid / "subagents" / "agent-1.jsonl").write_text('{"sub": 1}\n')
        jsonl = d / f"{sid}.jsonl"
        jsonl.write_text(f'{{"session": "{sid}"}}\n')
        t = time.time() - age * DAY
        os.utime(jsonl, (t, t))
        return jsonl

    def entry(self, keyword, sessions, slug=None, title="Some work"):
        props = f":SLUG: {slug}\n" if slug else ""
        with self.org.open("a") as f:
            f.write(f"** {keyword} {title}\n:PROPERTIES:\n{props}"
                    f":SESSION: {sessions}\n:END:\nNEXT: x\n*** Context\nText.\n")

    def archive(self, label, config=None):
        return (config or self.config) / "session-archive" / f"{TODAY}-{label}.tar.gz"

    def run(self, *args, ok=True):
        out = subprocess.run([str(SCRIPT), *args], env=self.environ,
                             capture_output=True, text=True)
        if ok:
            assert out.returncode == 0, out.stderr + out.stdout
        return out

    def tree(self):
        """Every path under tmp_path with its size and mtime, minus the git repo."""
        snap = {}
        for root, dirs, files in os.walk(self.tmp):
            if Path(root) == self.tmp / "repos":
                dirs.clear()
            for name in dirs + files:
                p = Path(root) / name
                st = p.lstat()
                snap[str(p)] = (st.st_size if p.is_file() else 0, st.st_mtime)
        return snap


def files_in(tar):
    with tarfile.open(tar) as t:
        return sorted(m.name for m in t.getmembers() if m.isfile())


def session_files(folder, sid):
    return [f"{folder}/{sid}.jsonl", f"{folder}/{sid}/subagents/agent-1.jsonl"]


@pytest.fixture
def env(tmp_path):
    return Env(tmp_path)


def test_closed_entry_archived(env):
    env.session(env.main, A)
    env.entry("DONE", A, slug="fix-bug")
    out = env.run("--apply").stdout
    tar = env.archive("fix-bug")
    assert files_in(tar) == session_files(env.main, A)
    assert not (env.projects() / env.main).exists()  # left empty, so removed
    assert re.search(rf"^archive\s.*{A}.*-> {TODAY}-fix-bug\.tar\.gz$", out, re.M)
    assert "1 session in 1 archive" in out


def test_closed_keywords_and_many_ids(env):
    env.session(env.main, A)
    env.session(env.main, B)
    env.session(env.main, C)
    env.entry("MERGED", f"{A}, {B}", slug="two")
    env.entry("CANCELLED", C, slug="three")
    env.run("--apply")
    assert files_in(env.archive("two")) == session_files(env.main, A) + session_files(env.main, B)
    assert files_in(env.archive("three")) == session_files(env.main, C)


def test_closed_entry_without_slug_uses_title(env):
    env.session(env.main, A)
    env.entry("DONE", A, title="[[https://github.com/o/r/pull/7][PR #7]] - Fix the thing :ci:")
    env.run("--apply")
    assert env.archive("pr-7-fix-the-thing").exists()


def test_open_entry_kept_even_if_worktree_gone(env):
    env.session(env.gone, A)
    env.session(env.gone, B)
    env.entry("ONGOING", A, slug="still-going")
    out = env.run("--apply").stdout
    assert (env.projects() / env.gone / f"{A}.jsonl").exists()
    assert files_in(env.archive(env.gone)) == session_files(env.gone, B)
    assert re.search(rf"^keep open-entry\s.*{A}", out, re.M)


def test_open_entry_wins_over_closed_entry(env):
    env.session(env.main, A)
    env.entry("DONE", A, slug="old")
    env.entry("TODO", A, slug="new")
    out = env.run("--apply").stdout
    assert (env.projects() / env.main / f"{A}.jsonl").exists()
    assert not env.archive("old").exists()
    assert "keep open-entry" in out


@pytest.mark.parametrize("keyword", ["WAITING", "BACKLOG", "REVIEW", "PAUSED"])
def test_entry_not_closed_protects_its_sessions(env, keyword):
    env.session(env.gone, A)
    env.entry(keyword, A)
    env.run("--apply")
    assert (env.projects() / env.gone / f"{A}.jsonl").exists()


def test_recent_session_kept(env):
    env.session(env.main, A, age=2)
    env.entry("DONE", A, slug="fresh")
    out = env.run("--apply").stdout
    assert (env.projects() / env.main / f"{A}.jsonl").exists()
    assert not env.archive("fresh").exists()
    assert re.search(rf"^keep recent\s.*{A}", out, re.M)
    env.environ["SESSION_GC_IDLE_DAYS"] = "1"
    env.run("--apply")
    assert env.archive("fresh").exists()


def test_gone_worktree_folder_archived(env):
    env.session(env.gone, A)
    env.session(env.gone, B)
    out = env.run("--apply").stdout
    assert files_in(env.archive(env.gone)) == session_files(env.gone, A) + session_files(env.gone, B)
    assert not (env.projects() / env.gone).exists()
    assert "2 sessions in 1 archive" in out


def test_session_in_both_cases_archived_once(env):
    env.session(env.gone, A)
    env.session(env.gone, B)
    env.entry("DONE", A, slug="done-work")
    env.run("--apply")
    assert files_in(env.archive("done-work")) == session_files(env.gone, A)
    assert files_in(env.archive(env.gone)) == session_files(env.gone, B)


def test_live_worktree_folder_kept(env):
    env.session(env.live, A)
    env.session(enc(env.clone / ".claude/worktrees/live/docs"), B)  # started in a subfolder
    out = env.run("--apply").stdout
    assert (env.projects() / env.live / f"{A}.jsonl").exists()
    assert (env.projects() / enc(env.clone / ".claude/worktrees/live/docs") / f"{B}.jsonl").exists()
    assert not (env.config / "session-archive").exists()
    assert re.search(rf"^keep worktree\s.*{env.live}$", out, re.M)


def test_main_checkout_never_archived_by_case_2(env):
    env.session(env.main, A)
    env.session(enc(env.tmp / "elsewhere"), B)
    out = env.run("--apply").stdout
    assert (env.projects() / env.main / f"{A}.jsonl").exists()
    assert (env.projects() / enc(env.tmp / "elsewhere") / f"{B}.jsonl").exists()
    assert not (env.config / "session-archive").exists()
    assert A not in out and B not in out


def test_worktree_of_unknown_clone_kept(env):
    other = enc(env.tmp / "other/.claude/worktrees/x")
    env.session(other, A)
    out = env.run("--apply").stdout
    assert (env.projects() / other / f"{A}.jsonl").exists()
    assert re.search(rf"^keep unknown-clone\s.*{other}$", out, re.M)
    # Without WT_GC_GLOBS no clone is known, so no worktree counts as gone.
    env.environ["WT_GC_GLOBS"] = ""
    env.session(env.gone, B)
    env.run("--apply")
    assert (env.projects() / env.gone / f"{B}.jsonl").exists()


def test_other_files_in_project_folder_stay(env):
    env.session(env.gone, A)
    (env.projects() / env.gone / "memory").mkdir()
    (env.projects() / env.gone / "memory" / "MEMORY.md").write_text("notes\n")
    env.run("--apply")
    assert files_in(env.archive(env.gone)) == session_files(env.gone, A)
    assert (env.projects() / env.gone / "memory" / "MEMORY.md").exists()
    assert not (env.projects() / env.gone / A).exists()


def test_existing_archive_not_overwritten(env):
    env.session(env.main, A)
    env.entry("DONE", A, slug="again")
    env.archive("again").parent.mkdir()
    env.archive("again").write_bytes(b"old")
    env.run("--apply")
    assert env.archive("again").read_bytes() == b"old"
    assert files_in(env.archive("again-2")) == session_files(env.main, A)


def test_second_config(env):
    work = env.tmp / "config-work"
    env.environ["SESSION_GC_CONFIGS"] = f"{env.config} {work}"
    env.session(env.main, A, config=work)
    env.entry("DONE", A, slug="work-item")
    env.run("--apply")
    assert files_in(env.archive("work-item", config=work)) == session_files(env.main, A)
    assert not env.archive("work-item").exists()


def load_module(env, monkeypatch):
    for k, v in env.environ.items():
        monkeypatch.setenv(k, v)
    loader = importlib.machinery.SourceFileLoader("session_gc", str(SCRIPT))
    spec = importlib.util.spec_from_loader("session_gc", loader)
    module = importlib.util.module_from_spec(spec)
    loader.exec_module(module)
    return module


def test_originals_deleted_only_after_archive_checks_out(env, monkeypatch, capsys):
    env.session(env.main, A)
    env.entry("DONE", A, slug="broken")
    gc = load_module(env, monkeypatch)
    real = gc.write_archive
    # A writer that drops the subagent file: the check must catch it.
    monkeypatch.setattr(gc, "write_archive",
                        lambda dest, projects, names: real(dest, projects, names[:1]))
    assert gc.main(["--apply"]) == 1
    out = capsys.readouterr().out
    assert (env.projects() / env.main / f"{A}.jsonl").exists()
    assert (env.projects() / env.main / A / "subagents" / "agent-1.jsonl").exists()
    assert not env.archive("broken").exists()
    assert list((env.config / "session-archive").iterdir()) == []  # no temp file left
    assert re.search(r"^failed\s", out, re.M)
    # With the real writer the next run works.
    monkeypatch.setattr(gc, "write_archive", real)
    assert gc.main(["--apply"]) == 0
    assert files_in(env.archive("broken")) == session_files(env.main, A)


def test_dry_run_changes_nothing(env):
    env.session(env.main, A)
    env.entry("DONE", A, slug="fix-bug")
    env.session(env.gone, B)
    old = env.config / "session-archive" / "2020-01-01-old.tar.gz"
    old.parent.mkdir()
    old.write_bytes(b"x")
    os.utime(old, (time.time() - 100 * DAY,) * 2)
    before = env.tree()
    out = env.run().stdout
    assert env.tree() == before
    assert re.search(rf"^archive\s.*{A}", out, re.M)
    assert re.search(rf"^archive\s.*{B}", out, re.M)
    assert re.search(r"^prune\s.*2020-01-01-old\.tar\.gz", out, re.M)
    assert "dry run: nothing changed" in out
    assert "run with --apply to do it" in out


def test_prune_after_keep_days(env):
    d = env.config / "session-archive"
    d.mkdir()
    for name, age in [("2020-01-01-old.tar.gz", 100), ("2026-01-01-new.tar.gz", 10),
                      ("notes.txt", 100)]:
        (d / name).write_bytes(b"x")
        os.utime(d / name, (time.time() - age * DAY,) * 2)
    out = env.run("--apply").stdout
    assert sorted(p.name for p in d.iterdir()) == ["2026-01-01-new.tar.gz", "notes.txt"]
    assert re.search(r"^prune\s.*2020-01-01-old\.tar\.gz", out, re.M)
    env.environ["SESSION_GC_KEEP_DAYS"] = "5"
    env.run("--apply")
    assert sorted(p.name for p in d.iterdir()) == ["notes.txt"]


def test_unreadable_org_file_fails_closed(env):
    env.session(env.main, A)
    env.entry("DONE", A, slug="fix-bug")
    env.session(env.gone, B)
    old = env.config / "session-archive" / "2020-01-01-old.tar.gz"
    old.parent.mkdir()
    old.write_bytes(b"x")
    os.utime(old, (time.time() - 100 * DAY,) * 2)
    env.environ["PR_SHEPHERD_ORG_FILES"] = f"{env.org}:{env.tmp / 'missing.org'}"
    before = env.tree()
    out = env.run("--apply", ok=False)
    assert out.returncode != 0
    assert "missing.org" in out.stderr
    assert env.tree() == before
