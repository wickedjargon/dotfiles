"""Tests for gdrive (rclone backup wrapper).

The sync tests run real rclone against local temp directories standing in
for $HOME and the Drive remote.
"""

import os
import shutil
import stat

import pytest

from helpers import get_bin_path, import_script

gdrive = import_script(get_bin_path("gdrive"))

needs_rclone = pytest.mark.skipif(not shutil.which("rclone"),
                                  reason="rclone not installed")


class TestParsing:
    def test_check_combined(self):
        text = "+ onlylocal\n- onlyremote\n= same\n* diff\n! broken\n"
        assert gdrive.parse_check_combined(text) == {
            "=": 1, "-": 1, "+": 1, "*": 1, "!": 1}

    def test_dry_run_deletes(self):
        text = ("2026/12/17 04:25:01 NOTICE: a/b.txt: Skipped delete as "
                "--dry-run is set (size 2)\n"
                "2026/12/17 04:25:01 NOTICE: c.txt: Skipped copy as "
                "--dry-run is set (size 2)\n")
        assert gdrive.parse_dry_run_deletes(text) == ["a/b.txt"]


@pytest.fixture
def world(tmp_path, monkeypatch):
    """A fake $HOME and a local directory standing in for the remote."""
    home, remote = tmp_path / "home", tmp_path / "remote"
    for base in (home, remote):
        (base / "d" / "notes").mkdir(parents=True)
        (base / ".ssh").mkdir()
        (base / ".gnupg").mkdir()
    monkeypatch.setattr(gdrive, "HOME", str(home))
    monkeypatch.setattr(gdrive, "REMOTE_ROOT", str(remote))
    # The quota check talks to the real Drive; tested separately below.
    monkeypatch.setattr(gdrive, "check_free_tier", lambda *a: None)
    return home, remote


BINARY = b"\x00\x01video bytes\xff"


@needs_rclone
class TestSync:
    def test_push_asks_before_deleting_on_drive(self, world, monkeypatch):
        home, remote = world
        (home / "d" / "new.txt").write_text("new")
        (remote / "d" / "old.txt").write_text("old")
        monkeypatch.setattr("builtins.input", lambda _: "n")
        gdrive.sync(["d"], "push", assume_yes=False)
        assert (remote / "d" / "old.txt").exists()       # delete declined
        assert (remote / "d" / "new.txt").read_text() == "new"  # still copied

    def test_push_with_yes_mirrors(self, world):
        home, remote = world
        (home / "d" / "new.txt").write_text("new")
        (remote / "d" / "old.txt").write_text("old")
        gdrive.sync(["d"], "push", assume_yes=True)
        assert (remote / "d" / "new.txt").read_text() == "new"
        assert not (remote / "d" / "old.txt").exists()

    def test_pull_keeps_excluded_local_projects(self, world):
        home, remote = world
        (home / "d" / "projects" / "dotfiles").mkdir(parents=True)
        (home / "d" / "projects" / "dotfiles" / "README.md").write_text("x")
        (remote / "d" / "notes.txt").write_text("notes")
        gdrive.sync(["d"], "pull", assume_yes=True)
        assert (home / "d" / "notes.txt").read_text() == "notes"
        assert (home / "d" / "projects" / "dotfiles" / "README.md").exists()

    def test_pull_fixes_ssh_permissions(self, world):
        home, remote = world
        (remote / ".ssh" / "id_ed25519").write_text("private")
        (remote / ".ssh" / "id_ed25519.pub").write_text("public")
        gdrive.sync(["ssh"], "pull", assume_yes=True)
        mode = lambda p: stat.S_IMODE(os.stat(p).st_mode)
        assert mode(home / ".ssh") == 0o700
        assert mode(home / ".ssh" / "id_ed25519") == 0o600
        assert mode(home / ".ssh" / "id_ed25519.pub") == 0o644


class TestMain:
    def _main(self, monkeypatch, argv):
        monkeypatch.setattr(gdrive.sys, "argv", ["gdrive"] + argv)
        gdrive.main()

    @pytest.mark.parametrize("flag", ["help", "-h", "--help"])
    def test_help(self, monkeypatch, capsys, flag):
        with pytest.raises(SystemExit) as e:
            self._main(monkeypatch, [flag])
        assert e.value.code == 0
        assert "usage: gdrive" in capsys.readouterr().out

    def test_unknown_target(self, monkeypatch, capsys):
        monkeypatch.setattr(gdrive, "which", lambda _: "/usr/bin/rclone")
        monkeypatch.setattr(gdrive, "remote_configured", lambda: True)
        with pytest.raises(SystemExit):
            self._main(monkeypatch, ["push", "photos"])
        assert "unknown target 'photos'" in capsys.readouterr().err

    def test_missing_remote_explains(self, monkeypatch, capsys):
        monkeypatch.setattr(gdrive, "which", lambda _: "/usr/bin/rclone")
        monkeypatch.setattr(gdrive, "remote_configured", lambda: False)
        with pytest.raises(SystemExit):
            self._main(monkeypatch, [])
        assert "rclone config" in capsys.readouterr().err

    def test_yes_flag_anywhere(self, monkeypatch):
        monkeypatch.setattr(gdrive, "which", lambda _: "/usr/bin/rclone")
        monkeypatch.setattr(gdrive, "remote_configured", lambda: True)
        calls = []
        monkeypatch.setattr(gdrive, "sync", lambda *a: calls.append(a))
        self._main(monkeypatch, ["--yes", "pull", "ssh"])
        assert calls == [(["ssh"], "pull", True)]

    @pytest.mark.parametrize("argv,expected", [
        (["push"], ["notes", "ssh", "gnupg"]),
        (["push", "--all"], ["d", "ssh", "gnupg"]),
        (["pull", "-a"], ["d", "ssh", "gnupg"]),
        (["push", "notes"], ["notes"]),
    ])
    def test_target_selection(self, monkeypatch, argv, expected):
        monkeypatch.setattr(gdrive, "which", lambda _: "/usr/bin/rclone")
        monkeypatch.setattr(gdrive, "remote_configured", lambda: True)
        calls = []
        monkeypatch.setattr(gdrive, "sync", lambda names, *a: calls.append(names))
        self._main(monkeypatch, argv)
        assert calls == [expected]


@needs_rclone
class TestDefaults:
    def test_push_defaults_to_notes_ssh_gnupg(self, world):
        home, remote = world
        (home / "d" / "notes" / "todo.md").write_text("todo")
        (home / "d" / "video.mp4").write_bytes(BINARY)
        (home / ".gnupg" / "pubring.kbx").write_bytes(BINARY)
        gdrive.sync(gdrive.DEFAULT_TARGETS, "push", assume_yes=True)
        assert (remote / "d" / "notes" / "todo.md").exists()
        assert (remote / ".gnupg" / "pubring.kbx").read_bytes() == BINARY
        assert not (remote / "d" / "video.mp4").exists()

    def test_all_pushes_rest_of_d(self, world):
        home, remote = world
        (home / "d" / "notes" / "todo.md").write_text("todo")
        (home / "d" / "video.mp4").write_bytes(BINARY)
        gdrive.sync(gdrive.ALL_TARGETS, "push", assume_yes=True)
        assert (remote / "d" / "video.mp4").read_bytes() == BINARY
        assert (remote / "d" / "notes" / "todo.md").exists()

    def test_default_pull_leaves_rest_of_d_alone(self, world):
        home, remote = world
        (home / "d" / "video.mp4").write_bytes(BINARY)
        (remote / "d" / "notes" / "todo.md").write_text("todo")
        gdrive.sync(gdrive.DEFAULT_TARGETS, "pull", assume_yes=True)
        assert (home / "d" / "video.mp4").exists()
        assert (home / "d" / "notes" / "todo.md").exists()


@needs_rclone
class TestGitExcluded:
    def test_push_skips_git_dirs(self, world):
        home, remote = world
        (home / "d" / "notes" / ".git" / "objects").mkdir(parents=True)
        (home / "d" / "notes" / ".git" / "objects" / "ab").write_text("obj")
        (home / "d" / "notes" / "todo.md").write_text("todo")
        gdrive.sync(["notes"], "push", assume_yes=True)
        assert (remote / "d" / "notes" / "todo.md").exists()
        assert not (remote / "d" / "notes" / ".git").exists()

    def test_push_removes_git_already_on_drive(self, world):
        home, remote = world
        (remote / "d" / "notes" / ".git").mkdir()
        (remote / "d" / "notes" / ".git" / "HEAD").write_text("ref")
        (home / "d" / "notes" / "todo.md").write_text("todo")
        gdrive.sync(["notes"], "push", assume_yes=True)
        assert not (remote / "d" / "notes" / ".git" / "HEAD").exists()

    def test_pull_keeps_local_git(self, world):
        home, remote = world
        (home / "d" / "notes" / ".git").mkdir()
        (home / "d" / "notes" / ".git" / "HEAD").write_text("ref")
        (remote / "d" / "notes" / "todo.md").write_text("todo")
        gdrive.sync(["notes"], "pull", assume_yes=True)
        assert (home / "d" / "notes" / ".git" / "HEAD").exists()
        assert (home / "d" / "notes" / "todo.md").exists()

    def test_local_size_skips_git(self, world):
        home, _ = world
        (home / "d" / "notes" / ".git").mkdir()
        (home / "d" / "notes" / ".git" / "pack").write_text("x" * 100)
        (home / "d" / "notes" / "todo.md").write_text("12345")
        assert gdrive.local_size("notes") == 5


class TestFreeTier:
    def _check(self, monkeypatch, used, other, backed_up, pushing):
        import json as _json
        import subprocess as sp

        monkeypatch.setattr(gdrive, "local_size", lambda name: pushing)

        def fake_run(cmd, **kw):
            if "about" in cmd:
                out = {"used": used, "other": other, "trashed": 0}
            else:
                out = {"bytes": backed_up}
            return sp.CompletedProcess(cmd, 0, _json.dumps(out), "")
        monkeypatch.setattr(gdrive.subprocess, "run", fake_run)
        gdrive.check_free_tier(["d"])

    def test_under_limit_passes(self, monkeypatch):
        self._check(monkeypatch, used=1 * 10**9, other=9 * 10**9,
                    backed_up=1 * 10**9, pushing=2 * 10**9)

    def test_over_limit_refuses(self, monkeypatch, capsys):
        with pytest.raises(SystemExit):
            self._check(monkeypatch, used=1 * 10**9, other=10 * 10**9,
                        backed_up=0, pushing=13 * 10**9)
        assert "free tier" in capsys.readouterr().err
