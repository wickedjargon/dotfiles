"""Tests for scripts/archbox/archbox-host-commands (which archbox commands get
a wrapper in the host's ~/.local/archbox-bin) and its place on PATH."""

import subprocess
from pathlib import Path

import pytest

from helpers import import_script

REPO = Path(__file__).resolve().parent.parent
hc = import_script(str(REPO / "scripts/archbox/archbox-host-commands"))

WRAPPER = "#!/bin/sh\n# distrobox_binary\n# name: {}\nexec true\n"


@pytest.fixture
def dirs(tmp_path):
    for d in ("home/.local/archbox-bin", "home/.config/archbox", "arch", "host"):
        (tmp_path / d).mkdir(parents=True)
    return tmp_path


def problem(dirs, cmd):
    return hc.problem(cmd, dirs / "home/.local/archbox-bin", "archbox",
                      dirs / "arch", (dirs / "host",))


def test_read_commands(tmp_path):
    f = tmp_path / "list"
    assert hc.read_commands(f) is None
    f.write_text("# header\nyt-dlp\n\nsbcl  # lisp\n")
    assert hc.read_commands(f) == ["yt-dlp", "sbcl"]


def test_shipped_list():
    cmds = hc.read_commands(REPO / "dotfiles-overlay/home/new-user" / hc.LIST_FILE)
    assert "yt-dlp" in cmds and len(cmds) == len(set(cmds))


def test_wrapper_detection(tmp_path):
    f = tmp_path / "x"
    f.write_text(WRAPPER.format("archbox"))
    assert hc.is_wrapper(f, "archbox")
    assert not hc.is_wrapper(f, "otherbox")
    (tmp_path / "link").symlink_to(f)
    assert not hc.is_wrapper(tmp_path / "link", "archbox")
    f.write_text("#!/bin/sh\necho hi\n")
    assert not hc.is_wrapper(f, "archbox")


def test_problem(dirs):
    assert "not installed" in problem(dirs, "tool")
    (dirs / "arch/tool").write_text("")
    assert problem(dirs, "tool") is None
    dest = dirs / "home/.local/archbox-bin/tool"
    dest.write_text(WRAPPER.format("archbox"))
    assert problem(dirs, "tool") is None
    dest.write_text("my own script")
    assert "not an archbox wrapper" in problem(dirs, "tool")
    # A dangling link, as host alternatives look from inside the container.
    (dirs / "host/tool").symlink_to("/nonexistent/tool")
    assert "Debian" in problem(dirs, "tool")
    assert "plain" in problem(dirs, "../tool")


def run_main(dirs, monkeypatch):
    real_exists, real_problem = Path.exists, hc.problem
    monkeypatch.setattr(hc.Path, "home", lambda: dirs / "home")
    monkeypatch.setattr(hc.Path, "exists", lambda p: (
        True if str(p) == "/run/.containerenv" else real_exists(p)))
    monkeypatch.setattr(hc.os, "geteuid", lambda: 1000)
    monkeypatch.setattr(hc, "container_name", lambda: "archbox")
    monkeypatch.setattr(hc, "problem", lambda c, b, n: real_problem(
        c, b, n, dirs / "arch", (dirs / "host",)))
    monkeypatch.setattr(hc, "export", lambda c, b: bool(
        (b / c).write_text(WRAPPER.format("archbox"))))
    return hc.main()


def test_exports_listed_and_prunes_only_archbox_wrappers(dirs, monkeypatch):
    bin_dir = dirs / "home/.local/archbox-bin"
    (dirs / "home" / hc.LIST_FILE).write_text("new\ngit\n")
    for c in ("new", "git"):
        (dirs / "arch" / c).write_text("")
    (dirs / "host/git").write_text("")
    (bin_dir / "old").write_text(WRAPPER.format("archbox"))
    (bin_dir / "other").write_text(WRAPPER.format("otherbox"))
    (bin_dir / "mine").write_text("#!/bin/sh\n")
    assert run_main(dirs, monkeypatch) == 0
    assert {p.name for p in bin_dir.iterdir()} == {"new", "other", "mine"}


def test_clears_wrappers_from_local_bin(dirs, monkeypatch):
    # ~/.local/bin precedes Debian's directories, so even listed ones go.
    old_dir = dirs / "home/.local/bin"
    old_dir.mkdir()
    (dirs / "home" / hc.LIST_FILE).write_text("tool\n")
    (dirs / "arch/tool").write_text("")
    (old_dir / "tool").write_text(WRAPPER.format("archbox"))
    (old_dir / "mine").write_text("#!/bin/sh\n")
    assert run_main(dirs, monkeypatch) == 0
    assert [p.name for p in old_dir.iterdir()] == ["mine"]
    assert (dirs / "home" / hc.WRAPPER_DIR / "tool").exists()


@pytest.mark.parametrize("start", [
    "/usr/bin:/bin",
    "/h/.local/archbox-bin:/usr/bin:/bin",
    "/usr/bin:/h/.local/archbox-bin:/h/.local/archbox-bin:/bin",
])
def test_bashrc_keeps_archbox_last(start):
    # Sourced twice, as in a shell started from another shell.
    rc = REPO / "dotfiles-overlay/home/new-user/.bashrc"
    out = subprocess.run(
        ["/bin/bash", "--norc", "-c", f'. "{rc}"; . "{rc}"; echo "$PATH"'],
        env={"HOME": "/h", "PATH": start}, capture_output=True, text=True)
    path = out.stdout.strip().split(":")
    assert path[-1] == "/h/" + hc.WRAPPER_DIR
    assert path.count(path[-1]) == 1
    assert "" not in path and path[:2] == ["/usr/bin", "/bin"]


def test_no_list_changes_nothing(dirs, monkeypatch):
    old = dirs / "home/.local/archbox-bin/old"
    old.write_text(WRAPPER.format("archbox"))
    assert run_main(dirs, monkeypatch) == 0
    assert old.exists()


def test_staged_for_deploy():
    import deploy_lib
    assert "scripts/archbox/archbox-host-commands" in deploy_lib.ARCHBOX_FILES
