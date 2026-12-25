"""Tests for `google-calendar list --json`, which the Emacs home page reads."""

import datetime
import json
from pathlib import Path
from unittest.mock import MagicMock

import pytest

from helpers import import_script

SCRIPT = (Path(__file__).resolve().parent.parent / "dotfiles-overlay" / "home"
          / "new-user" / ".local" / "scripts" / "google-calendar")


@pytest.fixture
def calendar():
    return import_script(str(SCRIPT))


def service(items):
    fake = MagicMock()
    fake.events().list().execute.return_value = {"items": items}
    return fake


def test_json_has_unix_times_and_titles(calendar, capsys):
    calendar.cmd_list(service([
        {"start": {"dateTime": "2026-12-25T10:00:00-07:00"},
         "end": {"dateTime": "2026-12-25T11:00:00-07:00"},
         "summary": "Dentist"},
        {"start": {"date": "2026-12-26"}, "end": {"date": "2026-12-27"}},
    ]), ["--days", "6", "--json"])
    timed, all_day = json.loads(capsys.readouterr().out)
    assert timed == {"start": 1798218000, "end": 1798221600,
                     "all_day": False, "title": "Dentist"}
    midnight = datetime.datetime(2026, 12, 26).timestamp()
    assert all_day["start"] == midnight
    assert all_day["all_day"] is True
    assert all_day["title"] == "(no title)"


def test_json_with_no_events_is_an_empty_list(calendar, capsys):
    calendar.cmd_list(service([]), ["--json"])
    assert json.loads(capsys.readouterr().out) == []


def test_json_never_logs_in_and_fails_with_one_line(calendar, capsys,
                                                    monkeypatch):
    asked = []

    def get_service(interactive=True):
        asked.append(interactive)
        raise OSError("no\nnetwork")

    monkeypatch.setattr(calendar, "get_service", get_service)
    monkeypatch.setattr(calendar.sys, "argv",
                        ["google-calendar", "list", "--json"])
    with pytest.raises(SystemExit) as error:
        calendar.main()
    assert error.value.code == 1
    assert asked == [False]
    assert capsys.readouterr().err == "Error: no network\n"
