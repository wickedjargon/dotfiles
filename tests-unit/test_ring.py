"""Tests for the ring script.  Nothing here reaches Google."""

import json
import stat
from pathlib import Path

import pytest

from helpers import import_script

SCRIPT = (Path(__file__).resolve().parent.parent / "dotfiles-overlay" / "home"
          / "new-user" / ".local" / "bin" / "ring")

@pytest.fixture
def ring(tmp_path, monkeypatch):
    module = import_script(str(SCRIPT))
    monkeypatch.setattr(module, "LOGIN_FILE", tmp_path / "ring" / "google.json")
    monkeypatch.setattr(module, "post", lambda *a: pytest.fail("network used"))
    return module


def device(ring, name, tracker_id):
    return (2, [(1, [(2, 2), (3, [(1, [(1, tracker_id)])])]), (5, name)])


def test_messages_match_the_protobuf_encoding(ring):
    # 150 is the varint example of the protobuf documentation.
    assert ring.encode([(1, 150)]) == b"\x08\x96\x01"
    assert ring.encode([(2, "testing")]) == b"\x12\x07testing"
    assert ring.inside(ring.encode([(3, [(1, 150)])]), 3, 1) == [150]
    with pytest.raises(ValueError):
        ring.decode(b"\x12\x07test")


def test_sound_request(ring):
    data = ring.sound_request("ID", True)
    assert ring.inside(data, 1, 3, 1, 1) == [b"ID"]
    assert ring.inside(data, 1, 2) == [2]
    assert list(ring.decode(ring.inside(data, 2)[0])) == [31]
    stop = ring.sound_request("ID", False)
    assert list(ring.decode(ring.inside(stop, 2)[0])) == [32]


def test_parse_trackers(ring):
    data = ring.encode([device(ring, "Keys", "k1"), device(ring, "Bag", "b2")])
    assert ring.parse_trackers(data) == [{"name": "Keys", "id": "k1"},
                                         {"name": "Bag", "id": "b2"}]
    assert ring.parse_trackers(b"") == []


def test_start_rings_the_only_tracker(ring, monkeypatch):
    sent = []

    def nova(login, action, payload):
        sent.append((action, payload))
        return ring.encode([device(ring, "Chipolo", "k1")])

    monkeypatch.setattr(ring, "nova", nova)
    ring.save_login({"email": "a@b.c", "android_id": "0", "token": "t"})
    ring.cmd_sound("", True)
    ring.cmd_sound("", True)  # the second time, the tracker is known
    assert [a for a, _ in sent] == ["nbe_list_devices", "nbe_execute_action",
                                    "nbe_execute_action"]
    assert ring.inside(sent[-1][1], 1, 3, 1, 1) == [b"k1"]


def test_without_a_name_the_keys_are_meant(ring):
    login = {"trackers": [{"name": "Buds", "id": "b"}, {"name": "My Keys", "id": "k"}]}
    assert ring.tracker(login, "")["id"] == "k"
    assert ring.tracker(login, "buds")["id"] == "b"


def test_start_needs_a_login(ring, capsys):
    with pytest.raises(SystemExit):
        ring.cmd_sound("", True)
    assert "ring login" in capsys.readouterr().err


def test_login_is_private_and_the_token_is_never_printed(ring, monkeypatch, capsys):
    answers = iter([(200, b"Token=SECRET\nEmail=me@x.y\n"), (200, b"Auth=A\n"),
                    (200, ring.encode([device(ring, "Keys", "k1")]))])
    monkeypatch.setattr(ring, "post", lambda *a: next(answers))
    monkeypatch.setattr(ring.sys, "stdin", type("T", (), {"isatty": lambda s: True})())
    monkeypatch.setattr("builtins.input", lambda _: "me")
    monkeypatch.setattr(ring.getpass, "getpass", lambda _: "oauth2_4/x")
    ring.cmd_login()
    login = json.loads(ring.LOGIN_FILE.read_text())
    assert login["token"] == "SECRET" and login["email"] == "me@x.y"
    assert login["trackers"] == [{"name": "Keys", "id": "k1"}]
    assert stat.S_IMODE(ring.LOGIN_FILE.stat().st_mode) == 0o600
    out = capsys.readouterr()
    assert "SECRET" not in out.out + out.err


def test_refused_login(ring, monkeypatch, capsys):
    monkeypatch.setattr(ring, "post", lambda *a: (403, b"Error=BadAuthentication\n"))
    with pytest.raises(SystemExit):
        ring.nova({"email": "a", "android_id": "0", "token": "t"}, "x", b"")
    assert "BadAuthentication" in capsys.readouterr().err
