"""Tests for the notification guard of the command-line tools.

Each tool is one file, so each has its own copy of `can_notify' and
`send_notification': a notification is sent in a graphical session only.
On a console notify-send would wait for a notification service that
cannot start, then print an error.
"""

import subprocess

import pytest
from helpers import get_bin_path, import_script

TOOLS = ["dsync", "psync", "sched", "speak", "stt", "upload", "vm"]


@pytest.fixture(params=TOOLS)
def tool(request, monkeypatch, tmp_path):
    """One of the tools, with notify-send found and no display set."""
    module = import_script(get_bin_path(request.param))
    monkeypatch.setattr("shutil.which",
                        lambda cmd: f"/usr/bin/{cmd}")
    if hasattr(module, "which"):
        monkeypatch.setattr(module, "which", lambda cmd: f"/usr/bin/{cmd}")
    monkeypatch.delenv("DISPLAY", raising=False)
    monkeypatch.delenv("WAYLAND_DISPLAY", raising=False)
    monkeypatch.setenv("XDG_RUNTIME_DIR", str(tmp_path / "run"))
    (tmp_path / "run").mkdir()
    (tmp_path / "x11").mkdir()
    monkeypatch.setattr(module, "X11_SOCKETS", str(tmp_path / "x11"))
    module.sent = []

    def run(args, **kwargs):
        module.sent.append((args, kwargs))
        return subprocess.CompletedProcess(args, 0)

    monkeypatch.setattr(module.subprocess, "run", run)
    return module


def x_server(tmp_path, number):
    """Make display :NUMBER look like it has a server."""
    (tmp_path / "x11" / f"X{number}").write_text("")


def test_no_notification_on_a_console(tool):
    assert not tool.can_notify()
    assert tool.send_notification(["title", "body"]) is False
    assert tool.sent == []


def test_notification_in_an_x_session(tool, monkeypatch, tmp_path):
    monkeypatch.setenv("DISPLAY", ":0")
    x_server(tmp_path, 0)
    assert tool.send_notification(["title", "body"]) is True
    (args, kwargs), = tool.sent
    assert args == ["notify-send", "title", "body"]
    # Its own errors are not shown, and it cannot hang the tool.
    assert kwargs == {"capture_output": True, "timeout": 5}


def test_display_with_a_screen_number(tool, monkeypatch, tmp_path):
    monkeypatch.setenv("DISPLAY", ":1.0")
    x_server(tmp_path, 1)
    assert tool.can_notify()


def test_no_notification_when_the_display_has_no_server(tool, monkeypatch,
                                                        tmp_path):
    # DISPLAY left over from a session that ended, or :0 set while the
    # server that is running is :1.
    monkeypatch.setenv("DISPLAY", ":0")
    x_server(tmp_path, 1)
    assert not tool.can_notify()
    assert tool.send_notification(["title", "body"]) is False
    assert tool.sent == []


def test_notification_in_a_wayland_session(tool, monkeypatch, tmp_path):
    monkeypatch.setenv("WAYLAND_DISPLAY", "wayland-0")
    assert not tool.can_notify()
    (tmp_path / "run" / "wayland-0").write_text("")
    assert tool.can_notify()


def test_a_display_on_another_machine_is_tried(tool, monkeypatch):
    monkeypatch.setenv("DISPLAY", "otherhost:0")
    assert tool.can_notify()


def test_no_notification_without_notify_send(tool, monkeypatch, tmp_path):
    monkeypatch.setenv("DISPLAY", ":0")
    x_server(tmp_path, 0)
    monkeypatch.setattr("shutil.which", lambda cmd: None)
    if hasattr(tool, "which"):
        monkeypatch.setattr(tool, "which", lambda cmd: None)
    assert not tool.can_notify()


def test_a_notify_send_that_hangs_or_fails_is_not_an_error(tool, monkeypatch,
                                                           tmp_path):
    monkeypatch.setenv("DISPLAY", ":0")
    x_server(tmp_path, 0)

    def hang(args, **kwargs):
        raise subprocess.TimeoutExpired(args, 5)

    monkeypatch.setattr(tool.subprocess, "run", hang)
    assert tool.send_notification(["title", "body"]) is False


@pytest.mark.parametrize("name", ["speak", "stt", "upload"])
def test_the_message_is_printed_where_there_is_no_notification(
        name, monkeypatch, capsys):
    module = import_script(get_bin_path(name))
    monkeypatch.setattr(module, "can_notify", lambda: False)
    if name == "speak":
        module.notify("Nothing selected to speak")
    else:
        module.notify("Title", "Body")
    assert "Nothing selected to speak" in capsys.readouterr().err \
        if name == "speak" else "Title: Body" in capsys.readouterr().err
