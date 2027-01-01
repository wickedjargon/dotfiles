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
  (require 'window-stool nil t)
  (dolist (mode '(markdown-mode gfm-mode))
    (message "WINDOW-STOOL-FN %s %s" mode
             (and (boundp 'window-stool-major-mode-functions-alist)
                  (alist-get mode window-stool-major-mode-functions-alist))))
  ;; The header line shows the project-relative path in every file buffer,
  ;; whatever its major mode (.gitignore is not a prog- or text-mode file).
  (let* ((root (make-temp-file "fff-proj" t))
         (file (expand-file-name ".gitignore" root)))
    (make-directory (expand-file-name ".git" root))
    (with-temp-file file (insert "x\n"))
    (with-current-buffer (find-file-noselect file)
      (message "HEADER-LINE %s"
               (and (equal header-line-format
                           '((:eval (fff-header-line--render))))
                    (fff-header-line--render)))))
  ;; The mode line takes the header line's font and text size.
  (message "MODE-LINE-FONT %s"
           (and (equal (face-attribute 'mode-line :height)
                       (face-attribute 'fff-header-line :height))
                (equal (face-attribute 'mode-line :family)
                       (face-attribute 'fff-header-line :family))
                (floatp (face-attribute 'mode-line :height))))
  ;; The mode line names the tab, once the frame has more than one.
  ;; Batch Emacs draws no mode line, so no window is the selected one
  ;; of a mode line: say which is, as redisplay does.
  (cl-letf* ((selected t)
             ((symbol-function 'mode-line-window-selected-p)
              (lambda () selected)))
    (let ((one (fff-mode-line--tab)))
      (tab-bar-new-tab)
      (tab-bar-rename-tab "notes")
      (message "MODE-LINE-TAB %s %s %s %s" one
               (substring-no-properties (or (fff-mode-line--tab) "none"))
               (and (string-search
                     "notes" (substring-no-properties (fff-mode-line-right)))
                    t)
               ;; Not in a window that is not selected.
               (progn (setq selected nil) (fff-mode-line--tab)))
      (tab-bar-close-tab)))
  ;; The home page is the first buffer, and its item keys are bound.
  (message "HOME-PAGE %s %s"
           initial-buffer-choice
           (mapcar (lambda (key)
                     (lookup-key (evil-get-auxiliary-keymap fff-home-mode-map
                                                            'normal)
                                 (kbd key)))
                   '("j" "k" "n" "p" "C-n" "C-p" "RET")))
  ;; A Rust example from a devdocs page becomes a file in a scratch Cargo
  ;; project: made on demand, written anew, others swept unless open.
  (let* ((fff-rust-examples-dir (make-temp-file "fff-rust-examples" t))
         (old (fff-rust-examples--file "old" "fn main() {}"))
         (kept (fff-rust-examples--file "kept" "fn main() {}"))
         (buffer (find-file-noselect kept)))
    (with-current-buffer buffer (insert "// edited\n"))
    (let ((new (fff-rust-examples--file "kept" "fn main() { }")))
      (message "RUST-EXAMPLES %s"
               (list (file-exists-p (expand-file-name "Cargo.toml"
                                                      fff-rust-examples-dir))
                     (file-exists-p (expand-file-name ".project"
                                                      fff-rust-examples-dir))
                     (file-exists-p old)
                     (buffer-live-p buffer)
                     (with-temp-buffer (insert-file-contents new)
                                       (buffer-string))
                     (fff-rust-examples-file-p new)
                     (fff-rust-examples-file-p "/etc/hostname")))))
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
  ;; rustc and cargo errors in a compilation buffer are links.
  (require 'compile)
  (with-temp-buffer
    (insert "Compilation started\n\n"
            "error[E0308]: mismatched types\n"
            "  --> src/main.rs:11:34\n"
            "   |\n"
            "note: function defined here\n"
            "  --> src/main.rs:1:4\n"
            "\n"
            "warning: unused variable: `unused`\n"
            " --> src/main.rs:2:9\n"
            "\n"
            "thread 'main' (51) panicked at src/main.rs:4:21:\n"
            "index out of bounds\n"
            ;; The line that says error or warning was not seen with it.
            "\n"
            "  --> src/lib.rs:7:1\n"
            ;; A second file, a backtrace and dbg!; not a time.
            " ::: src/other.rs:1:1\n"
            "             at ./src/run.rs:2:66\n"
            "[src/run.rs:2:21] 2 + 3 = 5\n"
            "[12:30:05] started\n")
    (compilation-mode)
    (compilation--ensure-parse (point-max))
    (let ((pos (point-min)) seen found)
      (while (setq pos (next-single-property-change pos 'compilation-message))
        (when-let* ((m (get-text-property pos 'compilation-message))
                    ((not (memq m seen))))
          (push m seen)
          (let ((loc (compilation--message->loc m)))
            (push (list (compilation--message->type m)
                        (car (compilation--file-struct->file-spec
                              (compilation--loc->file-struct loc)))
                        (compilation--loc->line loc)
                        (compilation--loc->col loc))
                  found))))
      (message "RUST-ERRORS %S" (nreverse found))))
  ;; A build started below a Cargo.toml also looks for files from there.
  (let* ((root (file-name-as-directory (make-temp-file "fff-cargo" t)))
         (default-directory (expand-file-name "src/bin/" root)))
    (make-directory default-directory t)
    (write-region "" nil (expand-file-name "Cargo.toml" root))
    (with-temp-buffer
      (compilation-mode)
      (message "CARGO-SEARCH %S"
               (equal compilation-search-path (list nil root)))))
  ;; A devdocs code block right after its caption, as in the Rust book.
  (require 'devdocs)
  (with-temp-buffer
    (let ((shr-width 80)
          (shr-external-rendering-functions '((pre . devdocs--tag-pre))))
      (shr-insert-document
       '(figure nil (span nil "Filename: src/lib.rs") "\\n"
                (pre ((data-language . "emacs-lisp"))
                     (code nil "(one)\\n(two)")))))
    (goto-char (point-min))
    (search-forward "two")
    (message "DEVDOCS-CODE %S" (fff-devdocs-block-code)))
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


def test_header_line_shows_project_path_in_any_mode(startup_output):
    lines = [line for line in startup_output.stderr.splitlines()
             if line.startswith("HEADER-LINE ")]
    assert len(lines) == 1, startup_output.stderr[-4000:]
    assert re.fullmatch(r"HEADER-LINE \s*fff-proj\w* › \.gitignore\s*", lines[0])


def test_mode_line_takes_header_line_font(startup_output):
    assert "MODE-LINE-FONT t" in startup_output.stderr.splitlines(), (
        startup_output.stderr[-4000:])


def test_mode_line_names_the_tab_when_there_are_several(startup_output):
    lines = [line for line in startup_output.stderr.splitlines()
             if line.startswith("MODE-LINE-TAB ")]
    assert len(lines) == 1, startup_output.stderr[-4000:]
    # Nothing with one tab; the name with two, on the right side; and
    # nothing in a window that is not the selected one.
    assert lines[0] == "MODE-LINE-TAB nil notes t nil"


def test_window_stool_uses_outline_context_in_markdown(startup_output):
    fns = dict(line.split()[1:3] for line in startup_output.stderr.splitlines()
               if line.startswith("WINDOW-STOOL-FN "))
    assert fns == {"markdown-mode": "window-stool-get-outline-context",
                   "gfm-mode": "window-stool-get-outline-context"}


def test_home_page_is_the_first_buffer(startup_output):
    assert ("HOME-PAGE fff-home-initial-buffer (fff-home-next fff-home-previous"
            " fff-home-next fff-home-previous fff-home-next fff-home-previous"
            " fff-home-open)") in startup_output.stderr


def test_rust_examples_go_to_a_scratch_cargo_project(startup_output):
    assert ("RUST-EXAMPLES (t t nil nil fn main() { }\n t nil)"
            in startup_output.stderr), startup_output.stderr[-4000:]


def test_devdocs_code_is_copied_without_its_caption(startup_output):
    assert 'DEVDOCS-CODE "(one)\n(two)"\n' in startup_output.stderr, (
        startup_output.stderr[-4000:])


def test_rust_errors_are_links_in_a_compilation_buffer(startup_output):
    # (type file line column); type 2 is an error, 1 a warning, 0 a note.
    assert ('RUST-ERRORS ((2 "src/main.rs" 11 34) (0 "src/main.rs" 1 4)'
            ' (1 "src/main.rs" 2 9) (2 "src/main.rs" 4 21)'
            ' (2 "src/lib.rs" 7 1) (0 "src/other.rs" 1 1)'
            ' (0 "./src/run.rs" 2 66) (0 "src/run.rs" 2 21))') in startup_output.stderr, (
        startup_output.stderr[-4000:])


def test_a_build_below_cargo_toml_finds_files_from_there(startup_output):
    assert "CARGO-SEARCH t" in startup_output.stderr.splitlines(), (
        startup_output.stderr[-4000:])
