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


def spoken(text):
    """What speak reads for TEXT: comment markers off, lines joined."""
    text, was_comment = speak.strip_comment_markers(text)
    return speak.unwrap_text(text) if was_comment else text


FRUITS = """\
// A basket of fruits in the form of a hash map needs to be defined. The key
// represents the name of the fruit and the value represents how many of that
// particular fruit is in the basket. You have to put at least 3 different
// types of fruits (e.g. apple, banana, mango) in the basket and the total count
// of all the fruits should be at least 5.
"""

FRUITS_SPOKEN = (
    "A basket of fruits in the form of a hash map needs to be defined. The key"
    " represents the name of the fruit and the value represents how many of"
    " that particular fruit is in the basket. You have to put at least 3"
    " different types of fruits (e.g. apple, banana, mango) in the basket and"
    " the total count of all the fruits should be at least 5."
)


class TestComments:
    def test_fruit_basket(self):
        assert spoken(FRUITS) == FRUITS_SPOKEN

    @pytest.mark.parametrize("lang, text", [
        # The languages in daily use.
        ("bash", "# Install the packages\n# then run the tests."),
        ("python", "    # Install the packages\n    # then run the tests."),
        ("rust", "/// Install the packages\n/// then run the tests."),
        ("rust inner doc", "//! Install the packages\n//! then run the tests."),
        ("go", "\t// Install the packages\n\t// then run the tests."),
        ("elisp", ";; Install the packages\n;; then run the tests."),
        ("elisp header", ";;; Install the packages\n;; then run the tests."),
        ("javascript", "// Install the packages\n// then run the tests."),
        ("typescript", "  // Install the packages\n  // then run the tests."),
        ("c", "/* Install the packages\n   then run the tests. */"),
        ("c++", "// Install the packages\n// then run the tests."),
        # Popular languages.
        ("java", "/**\n * Install the packages\n * then run the tests.\n */"),
        ("c#", "/// Install the packages\n/// then run the tests."),
        ("php", "# Install the packages\n# then run the tests."),
        ("ruby", "# Install the packages\n# then run the tests."),
        ("kotlin", "/* Install the packages\n * then run the tests.\n */"),
        ("swift", "// Install the packages\n// then run the tests."),
        ("sql", "-- Install the packages\n-- then run the tests."),
        ("sql block", "/* Install the packages\n   then run the tests. */"),
        ("lua", "-- Install the packages\n-- then run the tests."),
        ("lua block", "--[[ Install the packages\n   then run the tests. ]]"),
        ("haskell", "-- Install the packages\n-- then run the tests."),
        ("haskell block", "{- Install the packages\n   then run the tests. -}"),
        ("r", "# Install the packages\n# then run the tests."),
        ("perl", "# Install the packages\n# then run the tests."),
        ("matlab", "% Install the packages\n% then run the tests."),
        ("latex", "%% Install the packages\n%% then run the tests."),
        ("erlang", "%% Install the packages\n%% then run the tests."),
        ("visual basic", "' Install the packages\n' then run the tests."),
        ("fortran", "! Install the packages\n! then run the tests."),
        ("assembly", "; Install the packages\n; then run the tests."),
        ("clojure", ";; Install the packages\n;; then run the tests."),
        ("common lisp block", "#| Install the packages\n   then run the tests. |#"),
        ("ocaml", "(* Install the packages\n   then run the tests. *)"),
        ("julia block", "#= Install the packages\n   then run the tests. =#"),
        ("yaml", "# Install the packages\n# then run the tests."),
        ("toml", "# Install the packages\n# then run the tests."),
        ("python docstring",
         '"""Install the packages\n    then run the tests.\n    """'),
        ("python single-quote docstring",
         "'''Install the packages\nthen run the tests.'''"),
        # Web languages.
        ("html", "<!-- Install the packages\n     then run the tests. -->"),
        ("xml", "<!--\n  Install the packages\n  then run the tests.\n-->"),
        ("css", "/* Install the packages\n   then run the tests. */"),
        ("scss", "// Install the packages\n// then run the tests."),
        ("jsdoc", "  /**\n   * Install the packages\n   * then run the tests.\n   */"),
        ("jsx", "{/* Install the packages\n    then run the tests. */}"),
        ("vue/svelte", "<!-- Install the packages then run the tests. -->"),
        # Not a language: quoted email.
        ("email quote", "> Install the packages\n> then run the tests."),
        ("nested quote", "> > Install the packages\n> > then run the tests."),
    ])
    def test_markers_dropped(self, lang, text):
        assert spoken(text) == "Install the packages then run the tests."

    def test_single_line(self):
        assert spoken("# Install the packages.") == "Install the packages."

    def test_marker_only_line_keeps_paragraphs(self):
        assert (spoken("// First paragraph.\n//\n// Second paragraph.")
                == "First paragraph.\nSecond paragraph.")

    def test_rust_doc_keeps_inner_code_spans(self):
        assert (spoken("/// Returns `None` when\n/// the basket is empty.")
                == "Returns `None` when the basket is empty.")

    @pytest.mark.parametrize("text", [
        # Your own prefixes are not markers.
        "jj hello my\njj name is freddie",
        # Code anywhere in the selection: read as is.
        "# Read the config\ncfg = load_config()",
        "// Count the fruits\nlet n = basket.len();",
        "/* first */ int x = 1; /* second */",
        "<!-- nav --><nav>Home</nav><!-- /nav -->",
        '"""Docstring."""\ndef f(): pass',
        # Trailing comments are not stripped.
        "x = 1  # the count",
        # Different markers on different lines.
        "// first line\n# second line",
        # A marker not followed by a space is not a comment.
        "#include <stdio.h>\n#include <stdlib.h>",
        "--verbose  print more\n--quiet  print less",
        "#rust is great",
        "#!/bin/bash",
        "'Tis the season",
        "!important",
        # A markdown list: "* " lines are bullets, not block comment lines.
        "* this is\n* a list\n* of items",
        # Prose.
        "Save 50% today -- offer ends Friday.",
        "Just a sentence.",
        "",
    ])
    def test_left_alone(self, text):
        assert speak.strip_comment_markers(text) == (text, False)

    def test_comment_joined_even_with_unwrap_off(self, tmp_path, monkeypatch):
        out = tmp_path / "out"
        fake = tmp_path / "espeak-ng"
        fake.write_text(f"#!/bin/sh\ncat > {out}\n")
        fake.chmod(0o755)
        monkeypatch.setenv("PATH", f"{tmp_path}:/usr/bin:/bin")
        monkeypatch.setenv("XDG_CONFIG_HOME", str(tmp_path / "cfg"))
        monkeypatch.setattr(speak, "RUNTIME", str(tmp_path))
        monkeypatch.setattr(speak, "PIDFILE", tmp_path / "speak.pid")
        monkeypatch.setattr(speak, "CONFIG_FILE", tmp_path / "cfg" / "config")
        speak.main(["--engine", "espeak", "--no-unwrap", FRUITS])
        pid = int((tmp_path / "speak.pid").read_text())
        os.waitpid(pid, 0)
        assert out.read_text().strip() == FRUITS_SPOKEN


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


class TestEngineSetting:
    """One setting picks the engine for every caller that names none."""

    @pytest.fixture
    def run(self, tmp_path, monkeypatch):
        """Run speak with fake kokoro and espeak-ng; return which one spoke."""
        used = tmp_path / "used"
        for name in ("kokoro", "espeak-ng"):
            fake = tmp_path / name
            fake.write_text(f"#!/bin/sh\n[ \"$1\" = --ready ] && exit 0\n"
                            f"cat >/dev/null\necho {name} > {used}\n")
            fake.chmod(0o755)
        monkeypatch.setenv("PATH", f"{tmp_path}:/usr/bin:/bin")
        monkeypatch.setattr(speak, "RUNTIME", str(tmp_path))
        monkeypatch.setattr(speak, "PIDFILE", tmp_path / "speak.pid")
        monkeypatch.setattr(speak, "LOGFILE", tmp_path / "speak.log")
        monkeypatch.setattr(speak, "CONFIG_FILE", tmp_path / "cfg" / "config")
        monkeypatch.setattr(speak, "notify", lambda *a, **k: None)
        # "Online", with edge-tts usable: auto would pick edge.
        monkeypatch.setattr(speak, "online", lambda *a, **k: True)
        monkeypatch.setattr(speak, "edge_tts_cmd", lambda: ["false"])
        real_which = speak.which
        monkeypatch.setattr(
            speak, "which", lambda c: "/usr/bin/mpv" if c == "mpv" else real_which(c))

        def run(*argv):
            speak.main(list(argv))
            os.waitpid(int((tmp_path / "speak.pid").read_text()), 0)
            return used.read_text().strip() if used.exists() else None
        return run

    def test_setting_picks_the_engine_while_online(self, run):
        speak.set_setting("engine=kokoro")
        assert run("hello") == "kokoro"

    def test_toggle_caller_follows_the_setting_too(self, run, monkeypatch):
        """Emacs calls `speak --toggle -` with the text on stdin."""
        import io
        speak.set_setting("engine=kokoro")
        monkeypatch.setattr("sys.stdin", io.StringIO("hello"))
        assert run("--toggle", "-") == "kokoro"

    def test_flag_beats_the_setting(self, run):
        speak.set_setting("engine=kokoro")
        assert run("--engine", "espeak", "hello") == "espeak-ng"

    def test_auto_is_edge_while_online(self, run):
        speak.set_setting("engine=auto")
        assert run("hello") is None   # neither local engine spoke

    def test_shipped_config_is_auto(self):
        shipped = os.path.join(os.path.dirname(get_bin_path("speak")),
                               "..", "..", ".config", "speak", "config")
        assert open(shipped).read() == "engine=auto\n"

    def test_bad_engine_is_refused(self, run, capsys):
        with pytest.raises(SystemExit):
            speak.set_setting("engine=festival")
        assert "engine must be" in capsys.readouterr().err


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

    def test_toggle_with_text_only_stops(self, pidfile, monkeypatch):
        import subprocess
        ours = subprocess.Popen(
            ["sleep", "30"], start_new_session=True,
            env={**os.environ, "SPEAK_PIPELINE": "1"},
        )
        pidfile.write_text(str(ours.pid))

        def no_engine():
            raise AssertionError("went on to speak the given text")
        monkeypatch.setattr(speak, "edge_tts_cmd", no_engine)
        speak.main(["--toggle", "hello"])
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


class TestListItems:
    @pytest.mark.parametrize("text", [
        "- this is\n- a list\n- of items",
        "* this is\n* a list\n* of items",
        "+ this is\n+ a list\n+ of items",
        "  - this is\n  - a list\n  - of items",
        "\u2022 this is\n\u2022 a list\n\u2022 of items",
    ])
    def test_each_item_on_its_own_line(self, text):
        assert speak.unwrap_text(text) == "this is\na list\nof items"

    @pytest.mark.parametrize("text", [
        "1. this is\n2. a list\n3. of items",
        "1) this is\n2) a list\n3) of items",
        "  1.  this is\n  2.  a list\n  3.  of items",
    ])
    def test_numbers_are_kept(self, text):
        sep = text.strip()[1]
        assert (speak.unwrap_text(text)
                == f"1{sep} this is\n2{sep} a list\n3{sep} of items")

    def test_wrapped_item_is_joined(self):
        assert (speak.unwrap_text("- a long item\n  that wraps\n- next")
                == "a long item that wraps\nnext")

    def test_list_after_paragraph(self):
        assert (speak.unwrap_text("You need:\n\n- apples\n- pears")
                == "You need:\napples\npears")

    def test_list_in_a_comment(self):
        assert (spoken("# You need:\n# - apples\n# - pears")
                == "You need:\napples\npears")

    @pytest.mark.parametrize("text, expected", [
        ("the total is\n-5 degrees", "the total is -5 degrees"),
        ("version\n1.5 is out", "version 1.5 is out"),
    ])
    def test_not_list_items(self, text, expected):
        assert speak.unwrap_text(text) == expected

    def test_star_block_comment_still_stripped(self):
        assert (spoken("/*\n * Install the packages\n * then run the tests.\n */")
                == "Install the packages then run the tests.")


class TestUnderscores:
    @pytest.mark.parametrize("text, spoken", [
        ("usagi_mimi: hi", "usagi mimi: hi"),
        ("m_a_r_k", "m a r k"),
        ("kanzure_: hi", "kanzure: hi"),
        ("__init__ and _qw", "init and qw"),
        ("some__name", "some name"),
    ])
    def test_in_a_word_they_are_not_read(self, text, spoken):
        assert speak.clean_text(text) == spoken

    @pytest.mark.parametrize("text", [
        "_ => 1", "let (_, y) = p", "fill in the ____ here",
    ])
    def test_standing_alone_they_are_kept(self, text):
        assert speak.clean_text(text) == text
