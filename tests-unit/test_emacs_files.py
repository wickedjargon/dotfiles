"""Tests for the file commands (fff-lisp/fff-files.el).

The library is loaded on its own in a batch Emacs.
"""

import shutil
import subprocess
from pathlib import Path

import pytest

FFF_LISP = (Path(__file__).resolve().parent.parent / "dotfiles-overlay"
            / "home" / "new-user" / ".config" / "emacs" / "fff-lisp")

pytestmark = pytest.mark.skipif(shutil.which("emacs") is None,
                                reason="emacs not installed")


def run(elisp):
    """Run ELISP with the library loaded; return its output."""
    result = subprocess.run(
        ["emacs", "--batch", "-L", str(FFF_LISP), "-l", "fff-files",
         "--eval", f"(progn {elisp})"],
        capture_output=True, text=True, timeout=60, stdin=subprocess.DEVNULL,
    )
    assert result.returncode == 0, result.stderr[-2000:]
    return result.stdout


def test_saving_makes_the_missing_directories_without_asking(tmp_path):
    target = tmp_path / "new" / "deeper" / "file.txt"
    run(f"""
      (add-hook 'before-save-hook #'fff-make-parent-directory)
      (find-file "{target}")
      ;; Batch Emacs leaves the buffer of a file in a missing
      ;; directory read-only; an interactive one does not.
      (setq buffer-read-only nil)
      (insert "text")
      (save-buffer)""")
    assert target.read_text().strip() == "text"


def test_saving_without_the_hook_asks_first(tmp_path):
    # What the hook is for: Emacs asks, and batch Emacs has no answer.
    target = tmp_path / "new" / "file.txt"
    with pytest.raises(AssertionError):
        run(f"""
          (find-file "{target}")
          (setq buffer-read-only nil)
          (insert "text")
          (save-buffer)""")
    assert not target.exists()


# A new script gets its major mode when it is saved with its #! line.

SCRIPT_MODE_SETUP = """
  (add-hook 'after-save-hook #'fff-set-script-mode-after-save)
  (defun save-as (file text)
    (find-file file)
    (insert text)
    (setq-local kept 42)
    (save-buffer)
    (princ (format "%s %s" major-mode (and (local-variable-p 'kept) kept))))"""


def script_mode(tmp_path, name, text, more=""):
    return run(f"""{SCRIPT_MODE_SETUP}
      (save-as "{tmp_path / name}" "{text}") {more}""").strip()


@pytest.mark.parametrize("line, mode", [
    ("#!/usr/bin/env python3", "python-mode"),
    ("#!/bin/sh", "sh-mode"),
    ("#!/usr/bin/env -S python3 -u", "python-mode"),
])
def test_new_script_gets_its_mode_when_saved(tmp_path, line, mode):
    assert script_mode(tmp_path, "script", line + "\\n").split()[0] == mode


@pytest.mark.parametrize("text", [
    "just text\\n",                    # no #! line
    "#!/usr/bin/env frobnicate\\n",    # an interpreter Emacs does not know
    "\\n#!/usr/bin/env python3\\n",    # not on the first line
])
def test_other_fundamental_buffers_keep_their_local_settings(tmp_path, text):
    # Setting the mode again would remove the buffer-local settings.
    assert script_mode(tmp_path, "notes", text) == "fundamental-mode 42"


def test_file_with_a_mode_of_its_own_is_left_alone(tmp_path):
    assert script_mode(tmp_path, "notes.txt",
                       "#!/usr/bin/env python3\\n") == "text-mode 42"


def test_later_saves_do_not_set_the_mode_again(tmp_path):
    out = script_mode(tmp_path, "script", "#!/bin/sh\\n", """
      (setq-local kept 7) (insert "x") (save-buffer)
      (princ (format " %s %s" major-mode kept))""")
    assert out.endswith("sh-mode 7")


def test_a_mode_that_fails_is_tried_once(tmp_path):
    out = run(f"""{SCRIPT_MODE_SETUP}
      (defun boom-mode () (error "boom"))
      (add-to-list 'interpreter-mode-alist '("boom" . boom-mode))
      (save-as "{tmp_path / 'script'}" "#!/usr/bin/env boom\\n")
      (setq-local kept 7) (insert "x") (save-buffer)
      (princ (format " %s %s" major-mode kept))""")
    assert out.endswith("fundamental-mode 7")


def test_buffer_not_in_the_selected_window_is_left_alone(tmp_path):
    out = run(f"""{SCRIPT_MODE_SETUP}
      (find-file "{tmp_path / 'script'}")
      (insert "#!/bin/sh\\n")
      (let ((buffer (current-buffer)))
        (switch-to-buffer "*scratch*")
        (with-current-buffer buffer
          (save-buffer)
          (princ major-mode)))""")
    assert out.strip() == "fundamental-mode"
