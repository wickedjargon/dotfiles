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
