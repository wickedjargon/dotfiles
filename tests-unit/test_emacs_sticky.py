"""Tests for the sticky-context functions of our window-stool fork.

They run against the installed package (~/.config/emacs/straight/build).

Like VS Code's sticky scroll, the context shows the scope the window's top
line is inside, and nothing when it is not inside one.
"""

import os
import shutil
import subprocess
from pathlib import Path

import pytest

# WINDOW_STOOL_DIR=~/d/projects/window-stool tests the fork's working copy
# before it is pushed and installed.
WINDOW_STOOL_BUILD = Path(os.environ.get(
    "WINDOW_STOOL_DIR",
    Path.home() / ".config" / "emacs" / "straight" / "build" / "window-stool"))
MARKDOWN_BUILD = (Path.home() / ".config" / "emacs" / "straight" / "build"
                  / "markdown-mode")

pytestmark = pytest.mark.skipif(
    shutil.which("emacs") is None or not WINDOW_STOOL_BUILD.exists(),
    reason="emacs or the window-stool package not installed")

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
  (add-to-list 'load-path "{stool}")
  (require 'window-stool)
  (require 'markdown-mode nil t)
  (with-current-buffer (find-file-noselect "{sample}")
    (markdown-mode)
    (dotimes (i (count-lines (point-min) (point-max)))
      (let ((ctx (save-excursion
                   (window-stool-get-outline-context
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
    probe.write_text(STOOL_ELISP.format(markdown=MARKDOWN_BUILD,
                                        stool=WINDOW_STOOL_BUILD,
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


NUMBERED_ELISP = """;;; -*- lexical-binding: t; -*-
(progn
  (add-to-list 'load-path "{stool}")
  (require 'window-stool)
  (with-current-buffer (find-file-noselect "{sample}")
    (python-mode)
    (setq-local window-stool-valid-indentation-ctx-regex
                ".*[[:alnum:]][[:alnum:]].*")
    (dolist (line '({lines}))
      (let ((ctx (window-stool--line-numbered
                  #'window-stool-get-indentation-context-from
                  (save-excursion (goto-char (point-min))
                                  (forward-line (1- line)) (point)))))
        (message "CTX %d %s" line
                 (mapconcat (lambda (s)
                              (format "%d:%s" (get-text-property 0 'window-stool-line s)
                                      (string-trim (substring-no-properties s))))
                            ctx "|"))))))
"""


def test_window_stool_context_carries_line_numbers(tmp_path):
    """Each context line is tagged with its own line number, outermost
    first, and the list ends with the line asked about."""
    sample = tmp_path / "sample.py"
    sample.write_text(PYTHON)
    probe = tmp_path / "probe.el"
    probe.write_text(NUMBERED_ELISP.format(stool=WINDOW_STOOL_BUILD,
                                           sample=sample,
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


def test_window_stool_top_level_has_no_context(tmp_path):
    """A comment at the top of the file is not context for the top-level
    lines below it (window-stool shows it when the top line is blank)."""
    sample = tmp_path / "sample.go"
    sample.write_text(TOP_COMMENT)
    probe = tmp_path / "probe.el"
    probe.write_text(NUMBERED_ELISP.format(stool=WINDOW_STOOL_BUILD,
                                           sample=sample,
                                           lines="3 5 8")
                     .replace("(python-mode)", "(prog-mode)"))
    result = subprocess.run(["emacs", "--batch", "-Q", "-l", str(probe)],
                            capture_output=True, text=True, timeout=60)
    assert result.returncode == 0, result.stderr[-4000:]
    got = {int(line.split(" ", 2)[1]): line.split(" ", 2)[2]
           for line in result.stderr.splitlines() if line.startswith("CTX ")}
    assert got == {3: "3:", 5: "5:package deck", 8: "7:func f() {|8:x := 1"}
