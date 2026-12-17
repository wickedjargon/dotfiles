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
        (base / "d").mkdir(parents=True)
        (base / ".ssh").mkdir()
        (base / ".gnupg").mkdir()
    monkeypatch.setattr(gdrive, "HOME", str(home))
    monkeypatch.setattr(gdrive, "REMOTE_ROOT", str(remote))
    return home, remote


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
