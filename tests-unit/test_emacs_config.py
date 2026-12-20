"""Startup test for the repo's emacs config.

Loads a temporary copy of dotfiles-overlay/home/new-user/.config/emacs in
batch mode, using the packages already installed in ~/.config/emacs, and
fails if any module or use-package block fails to load, or any package
is missing.  The copy keeps eln-cache, recentf and the like out of the
repo.
"""

import re
import shutil
import subprocess
from pathlib import Path

import pytest

REPO_EMACS_DIR = (Path(__file__).resolve().parent.parent / "dotfiles-overlay"
                  / "home" / "new-user" / ".config" / "emacs")
STRAIGHT_BASE_DIR = Path.home() / ".config" / "emacs"
STRAIGHT_BOOTSTRAP = (STRAIGHT_BASE_DIR / "straight" / "repos"
                      / "straight.el" / "bootstrap.el")

# Printed after init, one line per loaded fff-emacs-* module.
CHECK_ELISP = """;;; -*- lexical-binding: t; -*-
(progn
  (run-hooks 'after-init-hook 'emacs-startup-hook)
  (dolist (f features)
    (when (string-prefix-p "fff-emacs-" (symbol-name f))
      (message "LOADED-MODULE %s" f)))
  ;; topsy loads on its mode hooks; load it to run its use-package :config.
  (require 'topsy nil t)
  (require 'window-stool nil t)
  (dolist (mode '(markdown-mode gfm-mode))
    (message "WINDOW-STOOL-FN %s %s" mode
             (and (boundp 'window-stool-major-mode-functions-alist)
                  (alist-get mode window-stool-major-mode-functions-alist))))
  (dolist (mode '(nil emacs-lisp-mode markdown-mode gfm-mode))
    (message "TOPSY-FN %s %s" mode
             (and (boundp 'topsy-mode-functions)
                  (alist-get mode topsy-mode-functions))))
  ;; Every tty alternative is bound, whether the frame is graphic or not.
  (dolist (entry fff-tty-keys)
    (when-let* ((feature (plist-get entry :after)))
      (require feature nil t))
    (let* ((tty (plist-get entry :tty))
           (var (plist-get entry :set))
           (want (if (plist-get entry :value)
                     (symbol-value (plist-get entry :command))
                   (plist-get entry :command)))
           ;; lookup-key resolves a filtered menu-item to what it opens.
           (want (if (and (eq (car-safe want) 'menu-item)
                          (plist-get (nthcdr 3 want) :filter))
                     (funcall (plist-get (nthcdr 3 want) :filter) (nth 2 want))
                   want))
           (map (and (not var)
                     (symbol-value (or (plist-get entry :map) 'global-map))))
           (states (ensure-list (plist-get entry :state)))
           (ok (cond (var (member tty (ensure-list (symbol-value var))))
                     (states
                      (seq-every-p
                       (lambda (s)
                         (equal (lookup-key (evil-get-auxiliary-keymap map s)
                                            (kbd tty))
                                want))
                       states))
                     (t (equal (lookup-key map (kbd tty)) want)))))
      (unless ok
        (message "TTY-KEY-MISSING %s -> %S" tty (or var want))))))
"""

pytestmark = pytest.mark.skipif(
    shutil.which("emacs") is None or not STRAIGHT_BOOTSTRAP.exists(),
    reason="emacs or straight.el packages (~/.config/emacs) not installed",
)


@pytest.fixture(scope="module")
def startup_output(tmp_path_factory):
    config = tmp_path_factory.mktemp("emacs") / "emacs"
    shutil.copytree(
        REPO_EMACS_DIR, config,
        ignore=shutil.ignore_patterns("eln-cache", "straight", "history",
                                      "recentf", "auto-save-list"))
    check_file = config.parent / "check.el"
    check_file.write_text(CHECK_ELISP)
    result = subprocess.run(
        ["emacs", "--batch", f"--init-directory={config}",
         "--eval",
         f'(setq straight-base-dir "{STRAIGHT_BASE_DIR}/" treesit-extra-load-path (list "{STRAIGHT_BASE_DIR}/tree-sitter"))',
         "-l", str(config / "early-init.el"),
         "-l", str(config / "init.el"),
         "-l", str(check_file)],
        capture_output=True, text=True, timeout=180,
    )
    return result


def test_emacs_exits_cleanly(startup_output):
    assert startup_output.returncode == 0, startup_output.stderr[-4000:]


# fff-require, fff-configure and the missing package and grammar reports
# warn with type `fff'; use-package reports errors in its own blocks.
WARNING_RE = re.compile(r"^(Warning|Error) \((fff|use-package)\)")


def test_no_load_failures_or_missing_packages(startup_output):
    problems = [line for line in startup_output.stderr.splitlines()
                if WARNING_RE.match(line)]
    assert not problems, startup_output.stderr[-4000:]


def test_tty_keys_are_bound(startup_output):
    missing = [line for line in startup_output.stderr.splitlines()
               if line.startswith("TTY-KEY-MISSING ")]
    assert not missing, "\n".join(missing)


def test_every_module_loads(startup_output):
    expected = {p.stem for p in (REPO_EMACS_DIR / "fff-modules").glob(
        "fff-emacs-*.el")}
    loaded = {line.split()[1] for line in startup_output.stderr.splitlines()
              if line.startswith("LOADED-MODULE ")}
    assert expected - loaded == set(), startup_output.stderr[-4000:]


def test_topsy_uses_sticky_scroll_functions(startup_output):
    fns = dict(line.split()[1:3] for line in startup_output.stderr.splitlines()
               if line.startswith("TOPSY-FN "))
    assert fns == {"nil": "fff-topsy-enclosing-defun",
                   "emacs-lisp-mode": "fff-topsy-enclosing-defun",
                   "markdown-mode": "fff-topsy-outline-heading",
                   "gfm-mode": "fff-topsy-outline-heading"}


def test_window_stool_uses_outline_context_in_markdown(startup_output):
    fns = dict(line.split()[1:3] for line in startup_output.stderr.splitlines()
               if line.startswith("WINDOW-STOOL-FN "))
    assert fns == {"markdown-mode": "fff-window-stool-outline-context",
                   "gfm-mode": "fff-window-stool-outline-context"}
