"""Tests for what `fff-speak' picks to speak (fff-lisp/fff-text.el).

The library is loaded on its own in a batch Emacs, and the text that would go
to the speak script is printed.
"""

import shutil
import subprocess
from pathlib import Path

import pytest

FFF_LISP = (Path(__file__).resolve().parent.parent / "dotfiles-overlay"
            / "home" / "new-user" / ".config" / "emacs" / "fff-lisp")

pytestmark = pytest.mark.skipif(shutil.which("emacs") is None,
                                reason="emacs not installed")

STUBS = """
  (require 'cl-lib)
  (defun spoken (word &optional arg)
    (goto-char (point-min))
    (search-forward word)
    (goto-char (match-beginning 0))
    (cl-letf (((symbol-function 'executable-find) (lambda (&rest _) t))
              ((symbol-function 'call-process-region)
               (lambda (text &rest _) (princ text) (princ "|"))))
      (fff-speak arg)))
"""

# Messages as ERC inserts them: `erc--msg' on the first character, and the
# timestamp in a field of its own, left out when the minute is the same.
ERC = """
  (define-derived-mode erc-mode fundamental-mode "ERC")
  (defvar erc-insert-marker nil)
  (defun msg (text &optional stamp type hidden)
    (let ((start (point)))
      (insert text)
      (when stamp (insert (propertize (concat " " stamp) 'field 'erc-timestamp)))
      (insert "\\n")
      (put-text-property start (1+ start) 'erc--msg (or type 'chan-privmsg))
      (when hidden (put-text-property start (point) 'invisible t))))
  (switch-to-buffer "#test")
  (erc-mode)
  (msg "[Wed Dec 23 2026]" nil 'datestamp)
  (msg "<ann> one" "[04:54]")
  (msg "<ann> two")
  (msg "*** bob has joined" nil 'JOIN t)
  (msg "<@bob> three is\\n      <long>" "[04:55]")
  (msg "* ann waves")
  (setq erc-insert-marker (point-marker))
  (insert "ERC> typed")
"""


def run(elisp):
    """Run ELISP with the library loaded; return its output."""
    result = subprocess.run(
        ["emacs", "--batch", "-L", str(FFF_LISP), "-l", "fff-text",
         "--eval", f"(progn {STUBS} {elisp})"],
        capture_output=True, text=True, timeout=60,
    )
    assert result.returncode == 0, result.stderr[-2000:]
    return result.stdout


def test_erc_speaks_only_the_message_at_point():
    out = run(ERC + """
      (spoken "<ann> one") (spoken "one") (spoken "04:54")
      (spoken "<ann> two") (spoken "two")
      (spoken "three") (spoken "<long>") (spoken "waves")""")
    assert out == ("ann: one|" * 3 + "ann: two|" * 2
                   + "bob: three is\n      <long>|" * 2 + "* ann waves|")


def test_erc_count_skips_hidden_messages_and_stops_at_the_prompt():
    out = run(ERC + """(spoken "two" 2) (spoken "three" 9)""")
    assert out == ("ann: two\n\nbob: three is\n      <long>|"
                   "bob: three is\n      <long>\n\n* ann waves|")


def test_comment_lines_without_the_code():
    out = run("""
      (switch-to-buffer "c")
      (insert "// one\\n// two\\nint a;\\n")
      (c-mode)
      (spoken "// one") (spoken "two") (spoken "int") (spoken "two" 1)""")
    block = "// one\n// two\nint a;|"
    assert out == "// one\n// two|" * 2 + block * 2


def test_count_is_the_total_of_paragraphs():
    out = run("""
      (switch-to-buffer "t")
      (insert "a\\n\\nb\\n\\nc\\n")
      (text-mode)
      (spoken "a") (spoken "a" 2) (spoken "b" 9)""")
    assert out == "a|a\n\nb|b\n\nc|"


def test_blank_lines_end_a_paragraph_in_agent_shell():
    # As agent-shell sets it up: a paragraph runs from prompt to prompt.
    out = run("""
      (require 'comint)
      (define-derived-mode agent-shell-mode comint-mode "Agent"
        (setq-local paragraph-separate "\\\\'"
                    paragraph-start "Claude> "))
      (switch-to-buffer "agent")
      (agent-shell-mode)
      (insert (propertize "Claude> " 'field 'output) "question\\n"
              (propertize "one\\nline two\\n\\nthree\\n  \\nfour\\n"
                          'field 'output))
      (spoken "question") (spoken "one") (spoken "two") (spoken "three")
      (spoken "four") (spoken "three" 2)""")
    first = "Claude> question\none\nline two|"
    assert out == first * 3 + "three|four|three\n  \nfour|"


def test_each_list_item_is_a_paragraph_but_not_in_code():
    out = run("""
      (require 'comint)
      (define-derived-mode agent-shell-mode comint-mode "Agent"
        (setq-local paragraph-separate "\\\\'"
                    paragraph-start "Claude> "))
      (dolist (mode '(text-mode agent-shell-mode))
        (dolist (mark '("•" "-" "*" "12."))
          (with-temp-buffer
            (funcall mode)
            (insert "Intro:\\n" mark " one, 2-3\\n  more\\n  " mark " nested\\n"
                    mark " two\\n\\nend - of it\\nlast\\n")
            (spoken "Intro") (spoken "more") (spoken "nested")
            (spoken "two") (spoken "one" 2) (spoken "last")
            (princ "\\n"))))
      (with-temp-buffer
        (emacs-lisp-mode)
        (insert "(+ 1\\n- 2)\\n")
        (spoken "1"))""")
    expected = "".join(
        f"Intro:|{mark} one, 2-3\n  more|{mark} nested|{mark} two|"
        f"{mark} one, 2-3\n  more\n  {mark} nested|end - of it\nlast|\n"
        for mark in ("•", "-", "*", "12."))
    assert out == expected * 2 + "(+ 1\n- 2)|"


def test_pdf_speaks_the_selection_or_the_page():
    # The buffer of a PDF holds the file; pdf-tools gives the words.
    out = run("""
      (define-derived-mode pdf-view-mode fundamental-mode "PDF")
      (defvar-local pdf-view-active-region nil)
      (defun pdf-view-current-page () 2)
      (defun pdf-info-number-of-pages () 3)
      (defun pdf-info-gettext (page _edges) (format "page %d\\n" page))
      (defun pdf-view-active-region-text () '("picked" "words"))
      (switch-to-buffer "pdf")
      (insert "%PDF-1.5")
      (pdf-view-mode)
      (spoken "%PDF") (spoken "%PDF" 9)
      (setq pdf-view-active-region '(2))
      (spoken "%PDF")
      (setq pdf-view-active-region '(2 (0 0 1 1)))
      (spoken "%PDF") (spoken "%PDF" 1)
      (cl-letf (((symbol-function 'gui-set-selection)
                 (lambda (type text) (princ (list type text)))))
        (fff-pdf-set-primary))""")
    assert out == ("page 2|page 2\n\npage 3|page 2|picked\nwords|page 2|"
                   "(PRIMARY picked\nwords)")
