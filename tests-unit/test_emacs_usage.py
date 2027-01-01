"""Tests for the Emacs usage log (fff-lisp/fff-usage.el).

The library is loaded on its own in a batch Emacs.  The config it reads
and the directory it writes to are in a temporary directory.
"""

import shutil
import subprocess
from pathlib import Path

import pytest

FFF_LISP = (Path(__file__).resolve().parent.parent / "dotfiles-overlay"
            / "home" / "new-user" / ".config" / "emacs" / "fff-lisp")

pytestmark = pytest.mark.skipif(shutil.which("emacs") is None,
                                reason="emacs not installed")

INIT = """
(defun my-top () "Doc." (interactive) 1)
(defmacro my-macro () 1)
;; (defun my-commented () 1)
(use-package my-pkg
  :bind (("C-c p" . my-pkg-run)
         :map my-pkg-map
         ("q" . my-pkg-quit))
  :config
  (defun my-nested () 2)
  (define-key my-pkg-map (kbd "C-c n") #'my-nested))
(use-package my-idle :defer t)
(defvar-keymap fff-leader-map
  :doc "Leader keys."
  "j j" #'my-top
  "x" my-other-map
  "z z" #'my-unused)
(defvar-keymap my-repeat-map :repeat t "H" #'my-top)
(global-set-key (kbd "C-c z") #'my-top)
(global-set-key (kbd "C-c u") #'my-unused)
(global-set-key [remap list-buffers] #'ibuffer)
(keymap-set my-map "<remap> <foo>" #'my-top)
(keymap-set my-map "C-c k" #'my-unused)
(evil-define-key 'normal my-map (kbd "g r") #'my-top (kbd "g s") #'my-nested)
(fff-leader-set-key-for-mode 'my-mode "c '" #'my-nested)
(setq my-data '((defun not-a-function ()) (global-set-key "a" #'my-top)))
"""

MODULE = """
(defun my-module-fn () 3)
(define-minor-mode my-mode "A mode.")
(defun my-unused () (interactive) 4)
"""


def run(tmp_path, elisp):
    """Run ELISP against a small config in TMP_PATH; return its output."""
    config = tmp_path / "config"
    (config / "fff-modules").mkdir(parents=True, exist_ok=True)
    (config / "fff-lisp").mkdir(exist_ok=True)
    (config / "init.el").write_text(INIT)
    (config / "fff-modules" / "my-module.el").write_text(MODULE)
    shutil.copy(FFF_LISP / "fff-usage.el", config / "fff-lisp")
    result = subprocess.run(
        ["emacs", "--batch", "-L", str(FFF_LISP), "-l", "fff-usage",
         # A test's session lasts no time: count it all the same.
         "--eval", f'(setq fff-usage-config-directory "{config}/"'
                   f' fff-usage-directory "{tmp_path}/usage/"'
                   ' fff-usage-minimum-session-seconds 0)',
         "--eval", f"(progn {elisp})"],
        capture_output=True, text=True, timeout=60,
    )
    assert result.returncode == 0, result.stderr[-2000:]
    return result.stdout


def test_scan_finds_functions_wherever_they_are_nested(tmp_path):
    out = run(tmp_path, """
      (princ (seq-remove #'fff-usage--own-p
                         (mapcar #'car (plist-get (fff-usage-scan)
                                                  :functions))))""")
    assert out == "(my-top my-nested my-module-fn my-mode my-unused)"


def test_scan_finds_packages(tmp_path):
    out = run(tmp_path, """
      (princ (mapcar #'car (plist-get (fff-usage-scan) :packages)))""")
    assert out == "(my-pkg my-idle)"


def test_scan_finds_bindings_but_not_remappings_or_quoted_data(tmp_path):
    out = run(tmp_path, """
      (dolist (b (plist-get (fff-usage-scan) :bindings))
        (princ (format "%s|%s|%s\n" (fff-usage--binding-keys b)
                       (plist-get b :command) (plist-get b :map))))""")
    assert out.splitlines() == [
        "C-c p|my-pkg-run|global",
        "q|my-pkg-quit|my-pkg-map",
        "C-c n|my-nested|my-pkg-map",
        "SPC j j|my-top|fff-leader-map",
        "SPC z z|my-unused|fff-leader-map",
        "H|my-top|my-repeat-map",
        "C-c z|my-top|global",
        "C-c u|my-unused|global",
        "C-c k|my-unused|my-map",
        "g r|my-top|my-map",
        "g s|my-nested|my-map",
        "SPC c '|my-nested|my-mode",
    ]


def test_startup_search_finds_the_same_names(tmp_path):
    out = run(tmp_path, """
      (let ((names (fff-usage--scan-names))
            (scan (fff-usage-scan)))
        (princ (list (seq-difference
                      (seq-remove #'fff-usage--own-p
                                  (mapcar #'car (plist-get scan :functions)))
                      (car names))
                     ;; The search also finds a definition in a comment
                     ;; or in quoted data.
                     (seq-difference (car names)
                                     (mapcar #'car
                                             (plist-get scan :functions)))
                     (cdr names))))""")
    assert out == "(nil (not-a-function my-commented) (my-idle my-pkg))"


# Commands run as keys, so that the command loop runs the hooks.
RECORD = """
  (load (expand-file-name "init.el" fff-usage-config-directory) nil t)
  (load (expand-file-name "fff-modules/my-module.el"
                          fff-usage-config-directory) nil t)
  (defun my-m-x ()
    "Run `my-unused' as M-x does."
    (interactive)
    (setq this-command 'my-unused real-this-command 'my-unused)
    (my-unused))
  (global-set-key (kbd "C-c m") #'my-m-x)
  (global-set-key (kbd "C-c j j") #'my-top)
  (execute-kbd-macro (kbd "C-c z C-c z C-c j j C-c m a"))
"""

# Stand-ins for what the test config names but does not define.
STUBS = """
  (defmacro use-package (&rest _) nil)
  (defmacro evil-define-key (&rest _) nil)
  (defun fff-leader-set-key-for-mode (&rest _) nil)
  (defvar my-other-map (make-sparse-keymap))
  (defvar my-map (make-sparse-keymap))
"""


def test_commands_are_recorded_with_their_keys(tmp_path):
    out = run(tmp_path, STUBS + "(fff-usage-mode 1)" + RECORD + """
      (let (rows)
        (maphash (lambda (entry count)
                   (push (format "%s|%s|%d" (car entry) (cdr entry) count)
                         rows))
                 fff-usage--commands)
        (princ (string-join (sort rows #'string<) "\n")))""")
    assert out.splitlines() == [
        "my-m-x|C-c m|1",
        "my-top|C-c j j|1",
        "my-top|C-c z|2",
        "my-unused|nil|1",        # run by another command: no keys
        "self-insert-command||1",
    ]


# A command that reads from the minibuffer enters a recursive edit, where
# the command loop runs the hooks again with the command that entered.
# Batch Emacs has no minibuffer to type in, so the stand-ins enter the
# recursive edit themselves; C-M-c leaves it.
RECURSIVE = """
  (defun my-reader ()
    "Read, as a command that asks in the minibuffer does."
    (interactive)
    (recursive-edit)
    (recursive-edit))
  (defun my-m-x-reader ()
    "Run `my-unused' as M-x does, a `my-unused' that reads twice."
    (interactive)
    (setq this-command 'my-unused real-this-command 'my-unused)
    (recursive-edit)
    (recursive-edit))
  (global-set-key (kbd "C-c r") #'my-reader)
  (global-set-key (kbd "C-c R") #'my-m-x-reader)
"""


def recorded(tmp_path, keys):
    """Return what is recorded for KEYS, as "command|keys|count" lines."""
    out = run(tmp_path, STUBS + "(fff-usage-mode 1)" + RECORD + RECURSIVE + f"""
      (clrhash fff-usage--commands)
      (execute-kbd-macro (kbd "{keys}"))
      (let (rows)
        (maphash (lambda (entry count)
                   (push (format "%s|%s|%d" (car entry) (cdr entry) count)
                         rows))
                 fff-usage--commands)
        (princ (string-join (sort rows #'string<) "\n")))""")
    return out.splitlines()


def test_a_command_that_reads_is_counted_once(tmp_path):
    assert recorded(tmp_path, "C-c r a C-M-c b C-M-c C-c z") == [
        "exit-recursive-edit|C-M-c|2",
        "my-reader|C-c r|1",       # and not again with no keys
        "my-top|C-c z|1",
        "self-insert-command||2",
    ]


def test_a_command_run_with_no_keys_that_reads_is_counted_once(tmp_path):
    assert recorded(tmp_path, "C-c R a C-M-c b C-M-c C-c R C-M-c C-M-c") == [
        "exit-recursive-edit|C-M-c|4",
        "my-m-x-reader|C-c R|2",
        "my-unused|nil|2",         # once for each C-c R
        "self-insert-command||2",
    ]


def test_calls_are_counted_also_of_functions_defined_later(tmp_path):
    out = run(tmp_path, STUBS + "(fff-usage-mode 1)" + RECORD + """
      (my-module-fn) (my-module-fn) (my-macro)
      (princ (list (gethash 'my-top fff-usage--calls)
                   (gethash 'my-module-fn fff-usage--calls)
                   (gethash 'my-unused fff-usage--calls)
                   (gethash 'my-nested fff-usage--calls)
                   (gethash 'my-macro fff-usage--calls)
                   (advice-member-p 'fff-usage 'my-macro)
                   (advice-member-p 'fff-usage 'fff-usage-save)))""")
    assert out == "(3 2 1 nil nil nil nil)"


def test_turning_the_mode_off_removes_the_advice_and_saves(tmp_path):
    out = run(tmp_path, STUBS + "(fff-usage-mode 1)" + RECORD + """
      (fff-usage-mode -1)
      (princ (list (advice-member-p 'fff-usage 'my-top)
                   (memq 'fff-usage--pre-command pre-command-hook)
                   (length (directory-files fff-usage-directory nil
                                            "\\\\.eld\\\\'"))))""")
    assert out == "(nil nil 1)"


def test_nothing_is_written_when_nothing_was_recorded(tmp_path):
    run(tmp_path, "(fff-usage-mode 1) (fff-usage-save)")
    assert not (tmp_path / "usage").exists()


def test_a_short_session_is_not_written_until_it_is_long_enough(tmp_path):
    out = run(tmp_path, STUBS + "(fff-usage-mode 1)" + RECORD + """
      (setq fff-usage-minimum-session-seconds 120)
      (fff-usage-save)
      (princ (file-directory-p fff-usage-directory))
      (setq fff-usage--start (- (float-time) 200))
      (fff-usage-save)
      (princ (length (directory-files fff-usage-directory nil
                                      "\\\\.eld\\\\'")))""")
    assert out == "nil1"


def test_report_leaves_out_short_sessions(tmp_path):
    write_sessions(tmp_path)
    (tmp_path / "usage" / "short.eld").write_text(
        SESSION.format(start=5000.0, end=5060.0))
    out = run(tmp_path, """
      (setq fff-usage-minimum-session-seconds 120)
      (let ((totals (fff-usage--totals)))
        (princ (list (plist-get totals :sessions)
                     (fff-usage--command-count 'my-top totals))))""")
    assert out == "(2 16)"


SESSION = """(:start {start} :end {end}
 :commands ((my-top "SPC j j" 5) (my-top "H" 2) (my-top nil 1)
            (my-unused nil 3) (my-pkg-run "C-c p" 4))
 :calls ((my-top . 8) (my-module-fn . 6))
 :loaded (my-pkg))
"""


def write_sessions(tmp_path):
    usage = tmp_path / "usage"
    usage.mkdir()
    (usage / "a.eld").write_text(SESSION.format(start=1000.0, end=2000.0))
    (usage / "b.eld").write_text(SESSION.format(start=90000.0, end=180000.0))
    (usage / "broken.eld").write_text("(:start 5.0 :commands ((")


def test_sessions_are_added_up_and_a_broken_file_is_skipped(tmp_path):
    write_sessions(tmp_path)
    out = run(tmp_path, """
      (let ((totals (fff-usage--totals)))
        (princ (list (plist-get totals :sessions)
                     (plist-get totals :start)
                     (plist-get totals :end)
                     (fff-usage--command-count 'my-top totals)
                     (fff-usage--function-count 'my-top totals)
                     (fff-usage--function-count 'my-unused totals)
                     (gethash 'my-pkg (plist-get totals :loaded)))))""")
    assert out == "(2 1000.0 180000.0 16 16 6 2)"


def test_report_tells_used_from_unused(tmp_path):
    write_sessions(tmp_path)
    out = run(tmp_path, """
      (defun my-pkg-run () (interactive))
      (push (list "/x/straight/build/my-pkg/my-pkg.el"
                  '(defun . my-pkg-run))
            load-history)
      (fff-usage-report)
      (with-current-buffer fff-usage-report-buffer-name
        (princ (replace-regexp-in-string
                " +" " "
                (buffer-substring-no-properties (point-min) (point-max)))))
      """)
    sections = {}
    for line in out.splitlines()[1:]:
        if line.startswith("* "):
            title = line[2:]
            sections[title] = []
        elif line.strip():
            sections[title].append(line.strip())
    assert out.splitlines()[0].startswith(
        "Usage of my Emacs config: 2 sessions, ")
    assert out.splitlines()[0].endswith(", 30 commands run")
    assert sections == {
        "Key bindings not used (9)": [
            "q my-pkg-quit my-pkg-map",
            "C-c n my-nested my-pkg-map",
            # Run 6 times, but never by this key.
            "SPC z z my-unused fff-leader-map"
            " command run 6 times another way",
            "C-c z my-top global command run 16 times another way",
            "C-c u my-unused global command run 6 times another way",
            "C-c k my-unused my-map command run 6 times another way",
            "g r my-top my-map command run 16 times another way",
            "g s my-nested my-map",
            "SPC c ' my-nested my-mode",
        ],
        "Key bindings used (3)": [
            "10 SPC j j my-top fff-leader-map",
            "8 C-c p my-pkg-run global",
            "4 H my-top my-repeat-map",
        ],
        "Functions not used (2)": [
            "my-nested init.el",
            "my-mode my-module.el",
        ],
        "Functions used (3)": [
            "16 my-top init.el",
            "12 my-module-fn my-module.el",
            "6 my-unused my-module.el",
        ],
        "Packages never loaded (1)": [
            "my-idle loaded in 0 of 2 sessions init.el",
        ],
        "Packages loaded, none of their commands run (may work without) (0)":
            [],
        "Packages used (1)": [
            "8 my-pkg loaded in 2 of 2 sessions init.el",
        ],
    }
