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
CHECK_ELISP = """
(progn
  (run-hooks 'after-init-hook 'emacs-startup-hook)
  (dolist (f features)
    (when (string-prefix-p "fff-emacs-" (symbol-name f))
      (message "LOADED-MODULE %s" f))))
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
    result = subprocess.run(
        ["emacs", "--batch", f"--init-directory={config}",
         "--eval",
         f'(setq straight-base-dir "{STRAIGHT_BASE_DIR}/" treesit-extra-load-path (list "{STRAIGHT_BASE_DIR}/tree-sitter"))',
         "-l", str(config / "early-init.el"),
         "-l", str(config / "init.el"),
         "--eval", CHECK_ELISP],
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


def test_every_module_loads(startup_output):
    expected = {p.stem for p in (REPO_EMACS_DIR / "fff-modules").glob(
        "fff-emacs-*.el")}
    loaded = {line.split()[1] for line in startup_output.stderr.splitlines()
              if line.startswith("LOADED-MODULE ")}
    assert expected - loaded == set(), startup_output.stderr[-4000:]
