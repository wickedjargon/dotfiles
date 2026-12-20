"""Tests for deploy_lib.overlay_source_files: deploy picks the overlay's
files the way dsync does (tracked + new, not ignored)."""

import os
import subprocess
import sys
from pathlib import Path

import pytest

sys.path.append(str(Path(__file__).parent.parent))

import deploy_lib


@pytest.fixture(autouse=True)
def clean_git_env(monkeypatch):
    """The pre-commit hook sets GIT_INDEX_FILE and friends for the dotfiles
    repo; the test repo must not see them."""
    for name in [n for n in os.environ if n.startswith("GIT_")]:
        monkeypatch.delenv(name)


def git(cwd, *args):
    subprocess.run(["git", "-C", str(cwd), "-c", "user.name=t", "-c",
                    "user.email=t@t", *args], check=True, capture_output=True)


@pytest.fixture
def overlay(tmp_path):
    repo = tmp_path / "repo"
    overlay = repo / "dotfiles-overlay"
    home = overlay / "home/new-user"
    (home / ".local/bin/__pycache__").mkdir(parents=True)
    (home / ".config/emacs").mkdir(parents=True)
    (overlay / "etc").mkdir()
    (repo / ".gitignore").write_text("__pycache__/\n")
    (home / ".config/emacs/.gitignore").write_text("/history\n")
    (home / ".bashrc").write_text("tracked")
    (home / ".local/bin/tool").write_text("tracked")
    (home / ".local/bin/__pycache__/tool.pyc").write_text("junk")
    (home / ".config/emacs/history").write_text("junk")
    (overlay / "etc/system.conf").write_text("tracked")
    (home / "gone").write_text("staged, then deleted")
    git(repo, "init", "-q")
    git(repo, "add", ".")
    git(repo, "commit", "-qm", "x")
    (home / "gone").unlink()
    (home / ".new-file").write_text("not committed yet")
    return overlay


def rel(overlay, files):
    return sorted(str(f.relative_to(overlay)) for f in files)


def test_tracked_and_new_files_not_ignored_ones(overlay):
    assert rel(overlay, deploy_lib.overlay_source_files(overlay)) == [
        "etc/system.conf",
        "home/new-user/.bashrc",
        "home/new-user/.config/emacs/.gitignore",
        "home/new-user/.local/bin/tool",
        "home/new-user/.new-file",
    ]


def test_without_git_every_file(tmp_path):
    overlay = tmp_path / "dotfiles-overlay"
    (overlay / "home/new-user/__pycache__").mkdir(parents=True)
    (overlay / "home/new-user/.bashrc").write_text("x")
    (overlay / "home/new-user/__pycache__/x.pyc").write_text("x")
    assert rel(overlay, deploy_lib.overlay_source_files(overlay)) == [
        "home/new-user/.bashrc", "home/new-user/__pycache__/x.pyc"]
