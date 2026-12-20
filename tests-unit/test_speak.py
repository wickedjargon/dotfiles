"""Tests for the speak CLI's text cleanup and launch."""

import os

import pytest

from helpers import get_bin_path, import_script

speak = import_script(get_bin_path("speak"))


class TestUrls:
    @pytest.mark.parametrize("url, spoken", [
        ("https://www.google.com/", "google.com"),
        ("https://calendar.google.com/", "calendar.google.com"),
        ("http://example.org", "example.org"),
        ("www.example.org/a/b", "example.org"),
        ("HTTPS://WWW.Example.COM/Path", "example.com"),
        ("https://example.com:8080/x?y=1#z", "example.com"),
        ("https://en.wikipedia.org/wiki/" + "x" * 300, "en.wikipedia.org"),
    ])
    def test_reads_host_only(self, url, spoken):
        assert speak.clean_text(url) == spoken

    def test_keeps_sentence_punctuation(self):
        assert (speak.clean_text("See https://example.com/a. Then go.")
                == "See example.com. Then go.")

    def test_unbalanced_paren_is_not_url(self):
        assert (speak.clean_text("(at https://example.com/x)")
                == "(at example.com)")

    def test_balanced_paren_in_url(self):
        assert (speak.clean_text("https://en.wikipedia.org/wiki/A_(b) ok")
                == "en.wikipedia.org ok")

    def test_plain_text_untouched(self):
        assert speak.clean_text("no links here.") == "no links here."


class TestCitations:
    @pytest.mark.parametrize("text, spoken", [
        ("Paris.[1] It is big.", "Paris. It is big."),
        ("capital[2][3] of France", "capital of France"),
        ("a claim[citation needed].", "a claim."),
        ("a claim[clarification needed].", "a claim."),
        ("text[a] more[note 3] end[nb 1].", "text more end."),
        ("refs [3, 4] and [5–7] here", "refs and here"),
        ("History[edit]", "History"),
    ])
    def test_dropped(self, text, spoken):
        assert speak.clean_text(text) == spoken

    @pytest.mark.parametrize("text", [
        "[Intro] is kept",
        "see [Smith 2020]",
        "a [sic] error",
    ])
    def test_other_brackets_kept(self, text):
        assert speak.clean_text(text) == text

    def test_bare_number_index_is_dropped(self):
        # Known trade-off: code like x[0] looks just like a citation.
        assert speak.clean_text("x[0] index") == "x index"


class TestStdinLaunch:
    def test_long_text_reaches_engine(self, tmp_path, monkeypatch):
        """Text past Linux's 128 KiB per-string limit still launches."""
        out = tmp_path / "out"
        fake = tmp_path / "espeak-ng"
        fake.write_text(f"#!/bin/sh\nsleep 0.2\ncat > {out}\n")
        fake.chmod(0o755)
        monkeypatch.setenv("PATH", f"{tmp_path}:/usr/bin:/bin")
        monkeypatch.setenv("XDG_CONFIG_HOME", str(tmp_path / "cfg"))
        monkeypatch.setattr(speak, "RUNTIME", str(tmp_path))
        monkeypatch.setattr(speak, "PIDFILE", tmp_path / "speak.pid")
        monkeypatch.setattr(speak, "CONFIG_FILE", tmp_path / "cfg" / "config")
        text = "word " * 40000  # 200 KB
        speak.main(["--engine", "espeak", "--no-unwrap", text])
        pid = int((tmp_path / "speak.pid").read_text())
        os.waitpid(pid, 0)
        assert out.read_text().strip() == text.strip()
        assert not (tmp_path / "speak.pid").exists()


class TestStop:
    @pytest.fixture
    def pidfile(self, tmp_path, monkeypatch):
        path = tmp_path / "speak.pid"
        monkeypatch.setattr(speak, "PIDFILE", path)
        return path

    def test_stale_pid_of_unrelated_process_is_not_killed(self, pidfile):
        import subprocess
        other = subprocess.Popen(["sleep", "30"], start_new_session=True)
        try:
            pidfile.write_text(str(other.pid))
            assert speak.stop_if_speaking() is False
            assert other.poll() is None  # still running
            assert not pidfile.exists()
        finally:
            other.kill()
            other.wait()

    def test_our_pipeline_is_stopped(self, pidfile):
        import subprocess
        ours = subprocess.Popen(
            ["sleep", "30"], start_new_session=True,
            env={**os.environ, "SPEAK_PIPELINE": "1"},
        )
        pidfile.write_text(str(ours.pid))
        assert speak.stop_if_speaking() is True
        assert ours.wait(timeout=5) < 0  # killed by a signal
        assert not pidfile.exists()

    def test_dead_pid_is_cleaned_up(self, pidfile):
        pidfile.write_text("999999999")
        assert speak.stop_if_speaking() is False
        assert not pidfile.exists()


class TestFailureReport:
    """The detached pipeline reports failures, but not a deliberate stop."""

    @pytest.fixture
    def env(self, tmp_path, monkeypatch):
        notes = tmp_path / "notes"
        (tmp_path / "notify-send").write_text(
            f'#!/bin/sh\nprintf "%s\\n" "$@" >> {notes}\n')
        (tmp_path / "notify-send").chmod(0o755)
        monkeypatch.setenv("PATH", f"{tmp_path}:/usr/bin:/bin")
        monkeypatch.setenv("XDG_CONFIG_HOME", str(tmp_path / "cfg"))
        monkeypatch.setattr(speak, "RUNTIME", str(tmp_path))
        monkeypatch.setattr(speak, "PIDFILE", tmp_path / "speak.pid")
        monkeypatch.setattr(speak, "LOGFILE", tmp_path / "speak.log")
        monkeypatch.setattr(speak, "CONFIG_FILE", tmp_path / "cfg" / "config")

        def run(engine_body):
            fake = tmp_path / "espeak-ng"
            fake.write_text(f"#!/bin/sh\n{engine_body}\n")
            fake.chmod(0o755)
            speak.main(["--engine", "espeak", "hello"])
            return int((tmp_path / "speak.pid").read_text())

        run.notes = notes
        return run

    def test_engine_failure_is_notified(self, env):
        pid = env("cat >/dev/null; echo 'boom: no audio' >&2; exit 3")
        os.waitpid(pid, 0)
        text = env.notes.read_text()
        assert "exit 3" in text and "boom: no audio" in text

    def test_success_is_silent(self, env):
        pid = env("cat >/dev/null")
        os.waitpid(pid, 0)
        assert not env.notes.exists()

    def test_stop_is_not_reported(self, env):
        import time
        pid = env("cat >/dev/null; sleep 30")
        time.sleep(0.2)
        assert speak.stop_if_speaking() is True
        os.waitpid(pid, 0)
        assert not env.notes.exists()
