"""Tests for gdrive (rclone backup wrapper).

The sync tests run real rclone against local temp directories standing in
for $HOME and the Drive remote.
"""

import shutil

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
        (base / "d" / "books").mkdir()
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

    def test_unknown_subdir_rejected(self, monkeypatch, tmp_path, capsys):
        (tmp_path / "d" / "books").mkdir(parents=True)
        monkeypatch.setattr(gdrive, "HOME", str(tmp_path))
        monkeypatch.setattr(gdrive, "which", lambda _: "/usr/bin/rclone")
        monkeypatch.setattr(gdrive, "remote_configured", lambda: True)
        with pytest.raises(SystemExit):
            self._main(monkeypatch, ["push", "photos"])
        err = capsys.readouterr().err
        assert "no such directory" in err and "books" in err  # lists choices

    def test_git_backed_subdir_refused(self, monkeypatch, tmp_path, capsys):
        # Named explicitly, a git-backed dir must still be refused — it would
        # go to Drive unencrypted, and it is restored from GitHub anyway.
        (tmp_path / "d" / "projects").mkdir(parents=True)
        monkeypatch.setattr(gdrive, "HOME", str(tmp_path))
        monkeypatch.setattr(gdrive, "which", lambda _: "/usr/bin/rclone")
        monkeypatch.setattr(gdrive, "remote_configured", lambda: True)
        with pytest.raises(SystemExit):
            self._main(monkeypatch, ["push", "projects"])
        assert "GitHub" in capsys.readouterr().err

    def test_existing_subdir_selected(self, monkeypatch, tmp_path):
        (tmp_path / "d" / "books").mkdir(parents=True)
        monkeypatch.setattr(gdrive, "HOME", str(tmp_path))
        monkeypatch.setattr(gdrive, "which", lambda _: "/usr/bin/rclone")
        monkeypatch.setattr(gdrive, "remote_configured", lambda: True)
        calls = []
        monkeypatch.setattr(gdrive, "sync",
                            lambda names, *a: calls.append(names))
        self._main(monkeypatch, ["push", "books"])
        assert calls == [["books"]]

    def test_verbless_subdirs_check_status(self, monkeypatch, tmp_path):
        # No command: the named subdirs are a status check, not an error.
        for d in ("books", "images"):
            (tmp_path / "d" / d).mkdir(parents=True)
        monkeypatch.setattr(gdrive, "HOME", str(tmp_path))
        monkeypatch.setattr(gdrive, "which", lambda _: "/usr/bin/rclone")
        monkeypatch.setattr(gdrive, "remote_configured", lambda: True)
        calls = []
        monkeypatch.setattr(gdrive, "cmd_status",
                            lambda names: calls.append(names))
        self._main(monkeypatch, ["books", "images"])
        assert calls == [["books", "images"]]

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
        self._main(monkeypatch, ["--yes", "pull"])
        assert calls == [(["d"], "pull", True)]

    def test_keys_and_git_repos_are_not_backed_up(self):
        # Drive is unencrypted: keys must never go there; notes and
        # projects come from GitHub and are skipped in the whole-d push.
        assert not {"ssh", "gnupg"} & set(gdrive.GIT_BACKED)
        assert {"notes", "projects"} <= set(gdrive.GIT_BACKED)
        assert {"/projects/**", "/notes/**"} <= set(gdrive.excludes("d"))

    def test_named_subdir_carries_only_global_excludes(self):
        # A single subdir is not the whole-d target, so it does not inherit
        # the top-level projects/notes excludes.
        assert gdrive.excludes("books") == gdrive.GLOBAL_EXCLUDES

    @pytest.mark.parametrize("argv,expected", [
        (["push"], ["d"]),
        (["pull"], ["d"]),
        (["push", "d"], ["d"]),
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
    def test_push_backs_up_d_without_notes(self, world):
        home, remote = world
        (home / "d" / "notes" / "todo.md").write_text("todo")
        (home / "d" / "video.mp4").write_bytes(BINARY)
        gdrive.sync(gdrive.DEFAULT_TARGETS, "push", assume_yes=True)
        assert (remote / "d" / "video.mp4").read_bytes() == BINARY
        assert not (remote / "d" / "notes").exists()

    def test_only_top_level_notes_is_excluded(self, world):
        home, remote = world
        (home / "d" / "books" / "notes").mkdir(parents=True)
        (home / "d" / "books" / "notes" / "ch1.txt").write_text("x")
        gdrive.sync(gdrive.DEFAULT_TARGETS, "push", assume_yes=True)
        assert (remote / "d" / "books" / "notes" / "ch1.txt").exists()

    def test_pull_leaves_local_notes_alone(self, world):
        home, remote = world
        (home / "d" / "notes" / "todo.md").write_text("mine")
        (remote / "d" / "notes" / "todo.md").write_text("stale drive copy")
        (remote / "d" / "video.mp4").write_bytes(BINARY)
        gdrive.sync(gdrive.DEFAULT_TARGETS, "pull", assume_yes=True)
        assert (home / "d" / "notes" / "todo.md").read_text() == "mine"
        assert (home / "d" / "video.mp4").exists()


@needs_rclone
class TestGitExcluded:
    def test_push_skips_git_dirs(self, world):
        home, remote = world
        (home / "d" / "books" / ".git" / "objects").mkdir(parents=True)
        (home / "d" / "books" / ".git" / "objects" / "ab").write_text("obj")
        (home / "d" / "books" / "todo.md").write_text("todo")
        gdrive.sync(["d"], "push", assume_yes=True)
        assert (remote / "d" / "books" / "todo.md").exists()
        assert not (remote / "d" / "books" / ".git").exists()

    def test_push_removes_git_already_on_drive(self, world):
        home, remote = world
        (remote / "d" / "books" / ".git").mkdir()
        (remote / "d" / "books" / ".git" / "HEAD").write_text("ref")
        (home / "d" / "books" / "todo.md").write_text("todo")
        gdrive.sync(["d"], "push", assume_yes=True)
        assert not (remote / "d" / "books" / ".git" / "HEAD").exists()

    def test_pull_keeps_local_git(self, world):
        home, remote = world
        (home / "d" / "books" / ".git").mkdir()
        (home / "d" / "books" / ".git" / "HEAD").write_text("ref")
        (remote / "d" / "books" / "todo.md").write_text("todo")
        gdrive.sync(["d"], "pull", assume_yes=True)
        assert (home / "d" / "books" / ".git" / "HEAD").exists()
        assert (home / "d" / "books" / "todo.md").exists()

    def test_local_size_skips_git(self, world):
        home, _ = world
        (home / "d" / "books" / ".git").mkdir()
        (home / "d" / "books" / ".git" / "pack").write_text("x" * 100)
        (home / "d" / "books" / "todo.md").write_text("12345")
        assert gdrive.local_size("d") == 5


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
