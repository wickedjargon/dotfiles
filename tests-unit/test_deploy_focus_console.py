"""Tests for the focus console step: kmscon from backports, on tty2 only."""

import subprocess
import sys
from pathlib import Path
from unittest.mock import patch

import pytest

sys.path.append(str(Path(__file__).parent.parent))

import deploy_lib


@pytest.fixture
def env(tmp_path, monkeypatch):
    """A fake system. Returns a dict the test fills in and reads back."""
    state = {"installed": False, "apt": [], "systemctl": [],
             "list": tmp_path / "backports.list"}
    monkeypatch.setattr(deploy_lib, "BACKPORTS_LIST", state["list"])
    monkeypatch.setattr(deploy_lib.shutil, "which", lambda name: f"/usr/bin/{name}")
    monkeypatch.setattr(deploy_lib, "get_debian_codename", lambda: "trixie")
    monkeypatch.setattr(deploy_lib, "is_package_installed",
                        lambda name: state["installed"])
    monkeypatch.setattr(deploy_lib, "log_error", lambda *a, **k: None)

    def fake_apt(args, check=True, timeout=1800, quiet=True):
        state["apt"].append(args)
        return subprocess.CompletedProcess(args, 0)

    def fake_run(cmd, **kwargs):
        state["systemctl"].append(cmd)
        return subprocess.CompletedProcess(cmd, 0)

    monkeypatch.setattr(deploy_lib, "apt_get", fake_apt)
    monkeypatch.setattr(deploy_lib.subprocess, "run", fake_run)
    return state


def test_fresh_machine_gets_backports_kmscon_and_the_unit(env):
    assert deploy_lib.configure_focus_console() == (True, None)
    assert env["list"].read_text() == (
        "deb http://deb.debian.org/debian trixie-backports main\n")
    assert env["apt"] == [
        ["update"],
        ["install", "-y", "-t", "trixie-backports", "kmscon"],
    ]
    assert env["systemctl"] == [["systemctl", "enable", "kmsconvt@tty2.service"]]


def test_only_tty2_is_touched_and_nothing_is_started(env):
    deploy_lib.configure_focus_console()
    words = [word for cmd in env["systemctl"] for word in cmd]
    assert "kmsconvt@tty2.service" in words
    assert not any("tty1" in word or word == "kmsconvt@.service" for word in words)
    assert "--now" not in words and "start" not in words


def test_installed_kmscon_is_not_reinstalled(env):
    env["installed"] = True
    assert deploy_lib.configure_focus_console() == (True, None)
    assert env["apt"] == []
    assert not env["list"].exists()
    assert env["systemctl"] == [["systemctl", "enable", "kmsconvt@tty2.service"]]


def test_existing_backports_source_is_left_alone(env):
    line = "deb http://deb.debian.org/debian trixie-backports main\n"
    env["list"].write_text(line)
    before = env["list"].stat().st_mtime_ns
    deploy_lib.configure_focus_console()
    assert env["list"].stat().st_mtime_ns == before


def test_unknown_codename_is_reported_not_guessed(env, monkeypatch):
    monkeypatch.setattr(deploy_lib, "get_debian_codename", lambda: None)
    success, error = deploy_lib.configure_focus_console()
    assert not success and "codename" in error
    assert env["apt"] == [] and not env["list"].exists()


def test_failed_install_is_a_warning_and_enables_nothing(env, monkeypatch):
    def failing_apt(args, check=True, timeout=1800, quiet=True):
        if args[0] == "install":
            raise subprocess.CalledProcessError(100, args)
        return subprocess.CompletedProcess(args, 0)

    monkeypatch.setattr(deploy_lib, "apt_get", failing_apt)
    success, error = deploy_lib.configure_focus_console()
    assert not success and "kmscon" in error
    assert env["systemctl"] == []


def test_no_systemd_is_skipped(env, monkeypatch):
    monkeypatch.setattr(deploy_lib.shutil, "which", lambda name: None)
    assert deploy_lib.configure_focus_console() == (True, None)
    assert env["apt"] == [] and env["systemctl"] == []


def test_dry_run_lists_the_step():
    deploy_py = (Path(__file__).parent.parent / "deploy.py").read_text()
    assert '"step": "focus-console"' in deploy_py
    assert "deploy_lib.configure_focus_console()" in deploy_py
