"""Tests for the window-stool sticky-context functions in fff-lisp/fff-ui.el.

Like VS Code's sticky scroll, the context shows the scope the window's top
line is inside, and nothing when it is not inside one.
"""

import shutil
import subprocess
from pathlib import Path

import pytest

FFF_UI = (Path(__file__).resolve().parent.parent / "dotfiles-overlay" / "home"
          / "new-user" / ".config" / "emacs" / "fff-lisp" / "fff-ui.el")
MARKDOWN_BUILD = (Path.home() / ".config" / "emacs" / "straight" / "build"
                  / "markdown-mode")

pytestmark = pytest.mark.skipif(shutil.which("emacs") is None,
                                reason="emacs not installed")

PYTHON = """\
import os
import re


def foo(a):
    x = 1

    return x


class Bar:
    y = 2

    def m(self):
        pass

    z = 3


w = 4
"""


MARKDOWN = """\
intro text

# Top

para

## Sub

text

# Second

end
"""


STOOL_ELISP = """;;; -*- lexical-binding: t; -*-
(progn
  (add-to-list 'load-path "{markdown}")
  (load "{fff_ui}" nil t)
  (require 'markdown-mode nil t)
  (with-current-buffer (find-file-noselect "{sample}")
    (markdown-mode)
    (dotimes (i (count-lines (point-min) (point-max)))
      (let ((ctx (save-excursion
                   (fff-window-stool-outline-context
                    (save-excursion (goto-char (point-min)) (forward-line i)
                                    (point))))))
        (message "CTX %d %s" (1+ i)
                 (if ctx (string-replace "\\n" "|" (apply #'concat ctx))
                   "nil"))))))
"""


@pytest.mark.skipif(not MARKDOWN_BUILD.exists(),
                    reason="markdown-mode not installed")
def test_window_stool_outline_context(tmp_path):
    sample = tmp_path / "sample.md"
    sample.write_text(MARKDOWN)
    probe = tmp_path / "probe.el"
    probe.write_text(STOOL_ELISP.format(markdown=MARKDOWN_BUILD, fff_ui=FFF_UI,
                                        sample=sample))
    result = subprocess.run(["emacs", "--batch", "-Q", "-l", str(probe)],
                            capture_output=True, text=True, timeout=60)
    assert result.returncode == 0, result.stderr[-4000:]
    got = {int(line.split(" ", 2)[1]): line.split(" ", 2)[2]
           for line in result.stderr.splitlines() if line.startswith("CTX ")}
    assert got == {1: "nil", 2: "nil",
                   3: "# Top|", 4: "# Top|", 5: "# Top|", 6: "# Top|",
                   7: "# Top|## Sub|", 8: "# Top|## Sub|",
                   9: "# Top|## Sub|", 10: "# Top|## Sub|",
                   11: "# Second|", 12: "# Second|", 13: "# Second|"}


WINDOW_STOOL_BUILD = (Path.home() / ".config" / "emacs" / "straight" / "build"
                      / "window-stool")

NUMBERED_ELISP = """;;; -*- lexical-binding: t; -*-
(progn
  (add-to-list 'load-path "{stool}")
  (require 'window-stool)
  (load "{fff_ui}" nil t)
  (with-current-buffer (find-file-noselect "{sample}")
    (python-mode)
    (setq-local window-stool-valid-indentation-ctx-regex
                ".*[[:alnum:]][[:alnum:]].*")
    (dolist (line '({lines}))
      (let ((ctx (fff-window-stool--line-numbered
                  #'window-stool-get-indentation-context-from
                  (save-excursion (goto-char (point-min))
                                  (forward-line (1- line)) (point)))))
        (message "CTX %d %s" line
                 (mapconcat (lambda (s)
                              (format "%d:%s" (get-text-property 0 'fff-line s)
                                      (string-trim (substring-no-properties s))))
                            ctx "|"))))))
"""


@pytest.mark.skipif(not WINDOW_STOOL_BUILD.exists(),
                    reason="window-stool not installed")
def test_window_stool_context_carries_line_numbers(tmp_path):
    """Each context line is tagged with its own line number, outermost
    first, and the list ends with the line asked about."""
    sample = tmp_path / "sample.py"
    sample.write_text(PYTHON)
    probe = tmp_path / "probe.el"
    probe.write_text(NUMBERED_ELISP.format(stool=WINDOW_STOOL_BUILD,
                                           fff_ui=FFF_UI, sample=sample,
                                           lines="7 8 15 17 19"))
    result = subprocess.run(["emacs", "--batch", "-Q", "-l", str(probe)],
                            capture_output=True, text=True, timeout=60)
    assert result.returncode == 0, result.stderr[-4000:]
    got = {int(line.split(" ", 2)[1]): line.split(" ", 2)[2]
           for line in result.stderr.splitlines() if line.startswith("CTX ")}
    assert got == {
        7: "5:def foo(a):|7:",          # blank top line, appended
        8: "5:def foo(a):|8:return x",
        15: "11:class Bar:|14:def m(self):|15:pass",
        # window-stool alone gives class, def m, pass: it skips "z = 3"
        # as too short.  Only lines whose block is still open are kept.
        17: "11:class Bar:|17:z = 3",
        19: "19:",                      # top level: no context
    }


TOP_COMMENT = """\
// hello



package deck

func f() {
\tx := 1
}
"""


@pytest.mark.skipif(not WINDOW_STOOL_BUILD.exists(),
                    reason="window-stool not installed")
def test_window_stool_top_level_has_no_context(tmp_path):
    """A comment at the top of the file is not context for the top-level
    lines below it (window-stool shows it when the top line is blank)."""
    sample = tmp_path / "sample.go"
    sample.write_text(TOP_COMMENT)
    probe = tmp_path / "probe.el"
    probe.write_text(NUMBERED_ELISP.format(stool=WINDOW_STOOL_BUILD,
                                           fff_ui=FFF_UI, sample=sample,
                                           lines="3 5 8")
                     .replace("(python-mode)", "(prog-mode)"))
    result = subprocess.run(["emacs", "--batch", "-Q", "-l", str(probe)],
                            capture_output=True, text=True, timeout=60)
    assert result.returncode == 0, result.stderr[-4000:]
    got = {int(line.split(" ", 2)[1]): line.split(" ", 2)[2]
           for line in result.stderr.splitlines() if line.startswith("CTX ")}
    assert got == {3: "3:", 5: "5:package deck", 8: "7:func f() {|8:x := 1"}
