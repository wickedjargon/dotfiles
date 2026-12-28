"""Tests for the buffer commands (fff-lisp/fff-buffers.el).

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
        ["emacs", "--batch", "-L", str(FFF_LISP), "-l", "fff-buffers",
         "--eval", f"(progn {elisp})"],
        capture_output=True, text=True, timeout=60,
    )
    assert result.returncode == 0, result.stderr[-2000:]
    return result.stdout


def test_last_buffer_toggles_between_the_windows_two_buffers():
    out = run("""
      (switch-to-buffer (get-buffer-create "a"))
      (switch-to-buffer (get-buffer-create "b"))
      (switch-to-buffer (get-buffer-create "c"))
      (dotimes (_ 4)
        (fff-switch-to-last-buffer)
        (princ (buffer-name)))""")
    assert out == "bcbc"


def test_last_buffer_in_a_new_window_goes_to_the_buffer_list_and_back():
    out = run("""
      (get-buffer-create "other")
      (switch-to-buffer (get-buffer-create "a"))
      (select-window (split-window))
      (set-window-prev-buffers nil nil)
      (dotimes (_ 3)
        (fff-switch-to-last-buffer)
        (princ (format "%s " (buffer-name))))
      ;; The first buffer was not one the window had shown.
      (princ (window-prev-buffers))""")
    first, second, third = out.split()[:3]
    assert first != "a"
    assert (second, third) == ("a", first)


REOPEN_SETUP = """
      (add-hook 'kill-buffer-hook #'fff-closed-files-record)
      (setq dir (make-temp-file "reopen" t))
      (defun file (name)
        (let ((path (expand-file-name name dir)))
          (write-region "" nil path nil 'silent)
          path))
      (defun reopen ()
        (condition-case err
            (progn (fff-reopen-closed-file)
                   (princ (format "%s " (buffer-name))))
          (user-error (princ "none "))))"""


def test_reopen_closed_file_goes_back_through_the_closed_files():
    out = run(REOPEN_SETUP + """
      (dolist (name '("a" "b" "c"))
        (find-file (file name))
        (kill-buffer))
      (dotimes (_ 4) (reopen))""")
    assert out == "c b a none "


def test_reopen_closed_file_skips_open_and_deleted_files():
    out = run(REOPEN_SETUP + """
      (dolist (name '("a" "b" "c"))
        (find-file (file name))
        (kill-buffer))
      (find-file (file "c"))
      (delete-file (expand-file-name "b" dir))
      (reopen)""")
    assert out == "a "


def test_reopen_closed_file_ignores_buffers_no_window_showed():
    out = run(REOPEN_SETUP + """
      (kill-buffer (find-file-noselect (file "unseen")))
      (reopen)""")
    assert out == "none "
