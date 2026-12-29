"""Tests for the Emacs home page (fff-lisp/fff-home.el).

The library is loaded on its own in a batch Emacs, with its items set by
a configuration file in a temporary directory that is also a project (it
has a .git).
"""

import shutil
import subprocess
from pathlib import Path

import pytest

FFF_LISP = (Path(__file__).resolve().parent.parent / "dotfiles-overlay"
            / "home" / "new-user" / ".config" / "emacs" / "fff-lisp")

pytestmark = pytest.mark.skipif(shutil.which("emacs") is None,
                                reason="emacs not installed")

ITEMS = """((file "{dir}/notes/")
        (devdocs "rust-by-example" "Rust by Example")
        (file "{dir}/book.txt"))"""

# The page's text, without text properties.
PAGE_TEXT = "(buffer-substring-no-properties (point-min) (point-max))"


def run(tmp_path, elisp, items=ITEMS):
    """Run ELISP with the home page's items set up; return its output."""
    config_file = tmp_path / "config.el"
    schedule_file = tmp_path / "schedule.eld"
    if items is not None:
        config_file.write_text(";; before\n(setq fff-home-items\n      '"
                               + items.format(dir=tmp_path)
                               + ")\n;; after\n")
    (tmp_path / ".git").mkdir(exist_ok=True)
    (tmp_path / "notes").mkdir(exist_ok=True)
    (tmp_path / "book.txt").write_text("a book\n")
    result = subprocess.run(
        ["emacs", "--batch", "-L", str(FFF_LISP), "-l", "fff-home",
         "--eval", (f'(setq fff-home-config-files (list "{config_file}")'
                    f' fff-home-schedule-file "{schedule_file}")'),
         "--eval", f'(load "{config_file}" t t)',
         "--eval", f"(progn {elisp})"],
        capture_output=True, text=True, timeout=60,
    )
    assert result.returncode == 0, result.stderr[-2000:]
    return result.stdout


def test_page_lists_the_items_and_nothing_else(tmp_path):
    out = run(tmp_path, f"""
      (with-current-buffer (fff-home-buffer)
        (princ (format "%s|%S" {PAGE_TEXT} buffer-read-only)))""")
    project = tmp_path.name
    assert out == (f"{project} › notes\nRust by Example\n"
                   f"{project} › book.txt|t")


def test_file_outside_a_project_is_shown_from_home(tmp_path):
    home = Path.home()
    out = run(tmp_path, f"""
      (princ (substring-no-properties
              (fff-home--path-label "{home}/no-such-dir-xyz/a.txt")))
      ;; Plain text: no faces.
      (princ (text-properties-at 0 (fff-home--path-label "/usr/bin")))
      (princ (substring-no-properties (fff-home--path-label "/usr/bin")))""")
    assert out == "~ › no-such-dir-xyz › a.txtnil/ › usr › bin"


def test_list_is_centered_in_its_window(tmp_path):
    out = run(tmp_path, f"""
      (switch-to-buffer (fff-home-buffer))
      (fff-home--center)
      (princ (list (let ((space (overlay-get fff-home--top-space
                                             'before-string)))
                     ;; One line, as tall as half the window's free space:
                     ;; the page has three items.
                     (and (equal (substring-no-properties space) " \n")
                          (equal (get-text-property 0 'display space)
                                 '(space :height (0.5 . (- text 3))))))
                   (overlay-start fff-home--top-space)
                   (car line-prefix) (cadr line-prefix)
                   (car (nth 2 line-prefix)) (cadr (nth 2 line-prefix))
                   (= (nth 2 (nth 2 line-prefix))
                      (/ (string-width "{tmp_path.name} › book.txt") 2.0))))""")
    assert out == "(t 1 space :align-to - center t)"


def test_list_is_centered_in_a_terminal_window_too(tmp_path):
    """A terminal ignores the height of the top line, so it is one row:
    blank lines for that window make up the rest.  (A batch Emacs has a
    text frame.)"""
    out = run(tmp_path, f"""
      (switch-to-buffer (fff-home-buffer))
      (fff-home--center)
      (fff-home--center)   ; again: the overlays are replaced, not added to
      (let* ((window (selected-window))
             (overlays fff-home--terminal-space)
             (rows (length (overlay-get (car overlays) 'before-string))))
        (princ (list (length overlays)
                     (eq (overlay-get (car overlays) 'window) window)
                     (overlay-start (car overlays))
                     ;; With the one row of the top line: half of what the
                     ;; window has left over after the three items.
                     (= (1+ rows) (/ (- (window-body-height window) 3) 2))
                     (> rows 0)
                     (length (seq-filter (lambda (o) (overlay-get o 'window))
                                         (overlays-in 1 2))))))""")
    assert out == "(1 t 1 t t 1)"


def test_startup_time_is_under_the_list_and_not_buffer_text(tmp_path):
    out = run(tmp_path, f"""
      (switch-to-buffer (fff-home-buffer))
      (fff-home--center)
      (let ((footer (overlay-get fff-home--footer 'after-string)))
        (princ (list (substring-no-properties footer 0 20)
                     (equal (get-text-property 2 'line-prefix footer)
                            line-prefix)
                     (get-text-property 2 'face footer)
                     (overlay-start fff-home--footer) (point-max)
                     (string-match-p "launched" {PAGE_TEXT}))))""")
    assert out.startswith("(\n\nEmacs launched in ")
    start, end = out.split()[-3:-1]
    assert out.endswith(f" t font-lock-comment-face {start} {start} nil)")
    assert start == end


def test_cursor_stays_in_the_list(tmp_path):
    out = run(tmp_path, """
      (switch-to-buffer (fff-home-buffer))
      (let (lines)
        (dolist (command '(fff-home-previous fff-home-next fff-home-next
                           fff-home-next fff-home-next end-of-buffer
                           beginning-of-buffer))
          (call-interactively command)
          (run-hooks 'post-command-hook)
          (push (list (line-number-at-pos) (bolp)) lines))
        (princ (nreverse lines)))""")
    assert out == "((1 t) (2 t) (3 t) (3 t) (3 t) (3 t) (1 t))"


def test_open_visits_the_item_under_the_cursor(tmp_path):
    out = run(tmp_path, """
      (switch-to-buffer (fff-home-buffer))
      (fff-home-next) (fff-home-next)
      (fff-home-open)
      (princ (file-name-nondirectory buffer-file-name))""")
    assert out == "book.txt"


def test_select_lists_the_items_and_opens_the_chosen_one(tmp_path):
    project = tmp_path.name
    out = run(tmp_path, f"""
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (_prompt table &rest _)
                   (princ (all-completions "" table))
                   "{project} › book.txt")))
        (call-interactively #'fff-home-select))
      (princ (file-name-nondirectory buffer-file-name))""")
    assert out == (f"({project} › notes Rust by Example {project} › book.txt)"
                   "book.txt")


def test_add_and_remove_rewrite_the_form_in_the_config(tmp_path):
    (tmp_path / "new.txt").write_text("new\n")
    project = tmp_path.name
    out = run(tmp_path, f"""
      (find-file "{tmp_path}/new.txt")
      (cl-letf (((symbol-function 'read-file-name)
                 (lambda (&rest _) buffer-file-name)))
        (fff-home-add))
      (fff-home-remove "{project} › notes")
      (princ (with-current-buffer (fff-home-buffer) {PAGE_TEXT}))""")
    assert out == (f"Rust by Example\n{project} › book.txt\n"
                   f"{project} › new.txt")
    text = (tmp_path / "config.el").read_text()
    assert text.startswith(";; before\n(setq fff-home-items\n      '((devdocs ")
    assert text.endswith('new.txt")))\n;; after\n')
    assert '\n        (file "' in text
    assert "notes" not in text


def test_add_without_a_config_file_changes_nothing(tmp_path):
    out = run(tmp_path, f"""
      (setq fff-home-config-files (list "{tmp_path}/missing.el"))
      (find-file "{tmp_path}/notes/")
      (princ (condition-case err (fff-home-remove "Rust by Example")
               (error (error-message-string err))))
      (princ (length (fff-home-items)))""")
    assert "exists" in out
    assert out.endswith("3")


def test_add_refuses_an_item_twice(tmp_path):
    out = run(tmp_path, f"""
      (find-file "{tmp_path}/book.txt")
      (cl-letf (((symbol-function 'read-file-name)
                 (lambda (&rest _) buffer-file-name)))
        (princ (condition-case err (fff-home-add)
                 (user-error (error-message-string err)))))
      (princ (length (fff-home-items)))""")
    assert "already has" in out
    assert out.endswith("3")


def test_no_items_or_broken_items_give_an_empty_page(tmp_path):
    for items in (None, "((oops))"):
        out = run(tmp_path, """
          (with-current-buffer (fff-home-buffer)
            (princ (format "%S" (buffer-string))))""", items=items)
        assert out == '""'


def test_initial_buffer_is_home_unless_a_file_was_given(tmp_path):
    out = run(tmp_path, f"""
      (princ (buffer-name (fff-home-initial-buffer)))
      (find-file-noselect "{tmp_path}/book.txt")
      (princ (format " %s" (buffer-name (fff-home-initial-buffer))))
      ;; Once Emacs is up (a later emacsclient -c), always the home page.
      (run-hooks 'emacs-startup-hook)
      (princ (format " %s" (buffer-name (fff-home-initial-buffer))))""")
    assert out == "*home* book.txt *home*"


# Friday 2026-12-25, 12:00 local time, and an event N hours from then.
NOW = "(float-time (encode-time '(0 0 12 25 12 2026 nil -1 nil)))"
EVENT = "(list (+ now (* 3600 {})) (+ now (* 3600 {})) {} \"{}\")"


def schedule_lines(tmp_path, events, extra=""):
    listed = " ".join(EVENT.format(*event) for event in events)
    return run(tmp_path, f"""
      (setq system-time-locale "C")
      (let ((now {NOW}))
        (setq fff-home--schedule (cons now (list {listed})))
        {extra}
        (princ (string-join (fff-home--schedule-lines now) "\\n")))""")


def test_schedule_is_grouped_by_day_without_past_events(tmp_path):
    out = schedule_lines(tmp_path, [
        (-60, 36, "t", "Trip"), (-3, -2, "nil", "Over"),
        (-1, 1, "nil", "Lunch"), (2, 3, "nil", "Dentist"),
        (22, 23, "nil", "Call"), (48, 49, "nil", "Gym")])
    assert out.split("\n") == [
        "Today       all day  Trip",
        "           11:00 AM  Lunch",
        "            2:00 PM  Dentist",
        "Tomorrow   10:00 AM  Call",
        "Sun Dec 27 12:00 PM  Gym"]


def test_schedule_says_when_it_is_empty_long_or_out_of_date(tmp_path):
    assert schedule_lines(tmp_path, []) == "Nothing scheduled this week"
    out = schedule_lines(tmp_path, [(1, 2, "nil", "A")] * 5,
                         "(setq fff-home-schedule-max 3)")
    assert out.split("\n")[3].strip() == "2 more"
    out = schedule_lines(tmp_path, [(1, 2, "nil", "A")],
                         '(setq fff-home--schedule-error "offline")')
    assert out.split("\n")[1] == ("Schedule from Fri 12:00 PM; "
                                  "could not update it")


def test_schedule_is_fetched_saved_and_kept_when_a_fetch_fails(tmp_path):
    good = tmp_path / "good"
    good.write_text("#!/bin/sh\necho 'a warning'\necho '[{\"start\": 1, "
                    "\"end\": 99999999999, \"all_day\": true, "
                    "\"title\": \"Café  x\"}]'\n")
    bad = tmp_path / "bad"
    bad.write_text("#!/bin/sh\necho 'Error: offline' >&2\nexit 1\n")
    good.chmod(0o755)
    bad.chmod(0o755)
    out = run(tmp_path, f"""
      (switch-to-buffer (fff-home-buffer))
      (dolist (command '("{good}" "{bad}"))
        (setq fff-home-schedule-command (list command)
              fff-home-schedule-minutes -1)
        (let ((noninteractive nil)) (fff-home--schedule-refresh))
        (while (process-live-p fff-home--schedule-process)
          (accept-process-output nil 0.05))
        (accept-process-output nil 0.1)
        (princ (format "%S %S %s\\n" (cdr fff-home--schedule)
                       fff-home--schedule-error
                       (and (string-match-p
                             "Café x"
                             (overlay-get fff-home--footer 'after-string))
                            t))))
      (princ (string-match-p "Café" {PAGE_TEXT}))""")
    event = '((1 99999999999 t "Café x"))'
    assert out == f'{event} nil t\n{event} "Error: offline" t\nnil'
    saved = tmp_path / "schedule.eld"
    assert "Café x" in saved.read_text()
    assert saved.stat().st_mode & 0o777 == 0o600


def test_coming_back_keeps_the_item_and_a_killed_page_is_made_again(tmp_path):
    out = run(tmp_path, """
      (fff-home)
      (fff-home-next)
      (switch-to-buffer "other")
      (fff-home)
      (princ (list (buffer-name) (line-number-at-pos)))
      (kill-buffer)
      (switch-to-buffer "other")
      (fff-home)
      (princ (list (buffer-name) (line-number-at-pos) major-mode))""")
    assert out == "(*home* 2)(*home* 1 fff-home-mode)"


MAIL_ITEMS = """((file "{dir}/book.txt")
        (mail "tag:unread" "Email"))"""


def test_mail_item_shows_the_count_and_fetches_in_the_background(tmp_path):
    # A notmuch whose fetch adds a message, or fails once "offline" exists,
    # and as gpg does without a passphrase once "locked" exists.
    # The library only fetches when ~/.mail has an index.
    (tmp_path / ".mail" / ".notmuch").mkdir(parents=True)
    (tmp_path / "count").write_text("2\n")
    notmuch = tmp_path / "notmuch"
    notmuch.write_text(f"""#!/bin/sh
cd {tmp_path} || exit 1
case $1 in
  count) echo "$2" > query; cat count ;;
  new) echo "$PASSWORD_STORE_GPG_OPTS" > gpg-opts
       if [ -e locked ]; then
         echo "gpg: decryption failed: No pinentry" >&2; exit 1
       fi
       [ ! -e offline ] || exit 1
       echo 3 > count ;;
esac
""")
    notmuch.chmod(0o755)
    out = run(tmp_path, f"""
      (setenv "HOME" "{tmp_path}")
      (setenv "PATH" (concat "{tmp_path}:" (getenv "PATH")))
      (push "{tmp_path}" exec-path)
      (setq fff-home-schedule-command nil
            fff-home-mail-minutes -1)
      (switch-to-buffer (fff-home-buffer))
      (let ((show (lambda ()
                    (princ (format "%s\n" (get-text-property
                                           (pos-bol 2) 'display)))))
            (fetch (lambda ()
                     (let ((noninteractive nil)) (fff-home--mail-refresh))
                     (fff-home-mail-wait)
                     (accept-process-output nil 0.1))))
        (funcall show)
        (funcall fetch)
        (funcall show)
        (write-region "" nil "{tmp_path}/offline")
        (funcall fetch)
        (funcall show)
        (write-region "" nil "{tmp_path}/locked")
        (funcall fetch)
        (funcall show)
        (delete-file "{tmp_path}/locked")
        (delete-file "{tmp_path}/offline")
        (funcall fetch)
        (funcall show))
      (princ (car (last (split-string {PAGE_TEXT} "\n"))))""",
              items=MAIL_ITEMS)
    assert out.split("\n") == ["Email (2 new)", "Email (3 new)",
                               "Email (3 new, could not fetch)",
                               "Email (3 new, locked)", "Email (3 new)",
                               "Email"]
    assert (tmp_path / "query").read_text() == "tag:unread\n"
    assert (tmp_path / "gpg-opts").read_text() == "--pinentry-mode error\n"


def test_opening_the_mail_item_fetches_and_opens_mail(tmp_path):
    out = run(tmp_path, """
      (defun fff-mail-fetch () (princ "fetched"))
      (switch-to-buffer (fff-home-buffer))
      (fff-home-next)
      (fff-home-open)""", items=MAIL_ITEMS)
    assert out == "fetched"


def test_command_item_shows_its_note_and_runs_the_command(tmp_path):
    out = run(tmp_path, """
      (defun my-command () (interactive) (princ "ran"))
      (switch-to-buffer (fff-home-buffer))
      (princ (get-text-property 1 'display))
      (setq fff-home-command-notes '(("my-command" . (lambda () "2 open"))))
      (fff-home--shown)
      (princ (format " %s " (get-text-property 1 'display)))
      (fff-home-open)""", items='((command "my-command" "Mine"))')
    assert out == "nil Mine (2 open) ran"
