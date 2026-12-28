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
