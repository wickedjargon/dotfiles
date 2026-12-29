;;; fff-home.el --- A list of what I am working on, shown at startup -*- lexical-binding: t; -*-

;;; Commentary:

;; The home page: the buffer *home*, a plain list of the things I am
;; working on now, one per line, in the middle of the window, with the
;; week's Google Calendar events and the time Emacs took to start under
;; it.  It is the
;; first buffer of `emacs' and of `emacsclient -c' when no file is given
;; (see `fff-home-initial-buffer').
;;
;; The items are the value of `fff-home-items', which my configuration
;; sets (in fff-modules/fff-emacs-buffers.el), so they are part of the
;; dotfiles and outlive a reinstall:
;;
;;   (setq fff-home-items
;;         '((file "~/d/notes/life/")
;;           (devdocs "rust-by-example" "Rust by Example")
;;           (file "~/d/books/ultralearning.pdf")))
;;
;; `fff-home-add' and `fff-home-remove' rewrite that form in the
;; configuration (see `fff-home-config-files'): commit the change.
;;
;; Each item is (TYPE TARGET) or (TYPE TARGET LABEL).  TYPE is `file'
;; (TARGET is a file or directory name), `devdocs' (TARGET is the slug
;; of an installed devdocs document, the name of its directory in
;; `devdocs-data-dir'), `mail' (TARGET is a notmuch search; the number
;; of messages it finds is shown after the label) or `command' (TARGET
;; is the name of a command to run; `fff-home-command-notes' can show
;; something after the label).  LABEL is the line shown.  A file needs
;; none: it is shown as the header line shows a path, from its
;; project's root (notes › life).  Outside a project, one in
;; `fff-base-directory' is shown from there (books ›
;; ultralearning.pdf), and any other from the home directory (~ ›
;; .config › emacs).
;;
;; A `devdocs' item opens its book where I stopped reading it: at the
;; page, and the place on it, where the cursor last was in that book.
;; `fff-home-places-file' keeps those places.  (A PDF opens at its last page too, however it
;; is opened: saveplace-pdf-view, in fff-emacs-apps.el.)
;;
;; The events come from the script `google-calendar', which runs in the
;; background when the page is shown.  Until it is done, or when it fails
;; (no network...), the page shows the events of the last time, which are
;; kept in `fff-home-schedule-file'.
;;
;; With a `mail' item, showing the page also fetches mail in the
;; background, and opening the item fetches mail and opens notmuch (see
;; fff-emacs-email.el).
;;
;; Commands:
;;   M-x fff-home         show the page
;;   M-x fff-home-open    open the item under the cursor (RET in the page)
;;   M-x fff-home-select  pick an item from a list and open it, anywhere
;;   M-x fff-home-add     add the current file, directory or devdocs book
;;   M-x fff-home-remove  remove an item
;;
;; In the page the cursor only moves from item to item.  The keys for
;; that are bound where the mode is set up, in fff-emacs-buffers.el.

;;; Code:

(require 'seq)
(require 'fff-ui)                       ; `fff-short-path' and the like

(defvar devdocs--stack)
(declare-function devdocs--doc-metadata "devdocs")
(declare-function devdocs-goto-page "devdocs")
(declare-function fff-mail-fetch "fff-emacs-email")
(declare-function fff-devdocs-go-to-place "fff-emacs-docs" (position text))

(defvar fff-home-items nil
  "The home page's items, in the page's order.
Each is (TYPE TARGET) or (TYPE TARGET LABEL); see the commentary of
fff-home.el.  My configuration sets this with a form that begins a line
with \"(setq fff-home-items\"; `fff-home-add' and `fff-home-remove'
rewrite that form.")

(defvar fff-home-config-files
  (let ((module "fff-modules/fff-emacs-buffers.el"))
    (list (expand-file-name
           (concat "dotfiles-overlay/home/new-user/.config/emacs/" module)
           (or (getenv "DSYNC_REPO") "~/d/projects/dotfiles"))
          (expand-file-name module user-emacs-directory)))
  "Files whose \"(setq fff-home-items ...)\" form holds the items.
The one in the dotfiles repository, which git tracks, and the copy of it
that Emacs loads.  `fff-home-add' and `fff-home-remove' rewrite the form
in each of these that exists.")

(defvar fff-home-schedule-file
  (expand-file-name "fff-data/schedule.eld" user-emacs-directory)
  "File that keeps the schedule last fetched.
It is in fff-data, the directory in the Emacs directory for the files
my own libraries write.  Git ignores that directory.")

(defconst fff-home-buffer-name "*home*"
  "Name of the home page's buffer.")

;;;; Items

(defun fff-home--check (items)
  "Signal an error unless ITEMS is a list of well-formed items."
  (unless (and (listp items)
               (seq-every-p
                (lambda (item)
                  (pcase item
                    ((or `(,(or 'file 'devdocs 'mail 'command) ,(pred stringp))
                         `(,(or 'file 'devdocs 'mail 'command) ,(pred stringp)
                           ,(pred stringp)))
                     t)))
                items))
    (error "Each item must be (file|devdocs|mail|command \"TARGET\" [\"LABEL\"])"))
  items)

(defun fff-home-items ()
  "Return the home page's items, the value of the variable `fff-home-items'."
  (fff-home--check fff-home-items))

(defun fff-home--config-form (items)
  "Return the text of the form that sets `fff-home-items' to ITEMS."
  (let ((print-escape-newlines t))
    (concat "(setq fff-home-items\n      '("
            (mapconcat #'prin1-to-string items "\n        ")
            "))")))

(defun fff-home--write-config (file items)
  "Rewrite the form that sets `fff-home-items' in FILE, to set ITEMS."
  (with-temp-buffer
    (insert-file-contents file)
    (unless (re-search-forward "^(setq fff-home-items[ \n]" nil t)
      (error "%s has no (setq fff-home-items ...) form" file))
    (let ((start (match-beginning 0)))
      (goto-char start)
      (read (current-buffer))           ; moves over the form
      (delete-region start (point))
      (insert (fff-home--config-form items)))
    (write-region nil nil file nil 'silent)))

(defun fff-home--save (items)
  "Make ITEMS the home page's items, here and in my configuration.
Rewrite the form in each of `fff-home-config-files' that exists, and
redraw the page."
  (fff-home--check items)
  (let ((files (seq-filter #'file-exists-p fff-home-config-files)))
    (unless files
      (error "None of `fff-home-config-files' exists"))
    (dolist (file files)
      (fff-home--write-config file items)))
  (setq fff-home-items items)
  (when (get-buffer fff-home-buffer-name)
    (fff-home-buffer)))

(defun fff-home--path-label (name)
  "Return the file or directory NAME as the header line shows a path.
That is `fff-short-path': from the root of its project, or else from
the directory in `fff-base-directory' that holds it, or else abbreviated
(~/...), with the parts joined by \" › \".  Only the separator is the
header line's: the text is plain, with no faces."
  (let* ((name (directory-file-name (expand-file-name name)))
         (root (fff-project-root (if (file-directory-p name)
                                     name
                                   (file-name-directory name))))
         (path (fff-short-path name root))
         (parts (split-string path "/" t))
         ;; Keep the leading slash of an absolute path as its own part.
         (parts (if (string-prefix-p "/" path) (cons "/" parts) parts)))
    (mapconcat #'identity parts " › ")))

(defun fff-home--label (item)
  "Return the line shown for ITEM."
  (pcase item
    (`(,_ ,_ ,label) label)
    (`(file ,name) (fff-home--path-label name))
    (`(,_ ,target) target)))

(defun fff-home--find (label items)
  "Return the one of ITEMS that is shown as LABEL, or nil."
  (seq-find (lambda (item)
              (equal (substring-no-properties (fff-home--label item)) label))
            items))

;;;; Schedule

(defvar fff-home-schedule-command
  '("google-calendar" "list" "--days" "6" "--json")
  "Command that prints today's events and those of the next six days.
Nil for no schedule.")

(defvar fff-home-schedule-minutes 15
  "Fetch the schedule again when it is older than this many minutes.")

(defvar fff-home-schedule-max 14
  "Show at most this many events.")

(defvar fff-home--schedule nil
  "The events last fetched, as (TIME . EVENTS), or nil.
Each event is (START END ALL-DAY TITLE); the times are Unix times.")

(defvar fff-home--schedule-error nil
  "Why the last fetch failed, or nil if it did not.")

(defvar fff-home--schedule-tried 0
  "Unix time of the last fetch, failed or not.")

(defvar fff-home--schedule-process nil
  "The process that is fetching the schedule.")

(defun fff-home--schedule-load ()
  "Read the schedule that was last saved, by this Emacs or another."
  (setq fff-home--schedule
        (ignore-errors
          (with-temp-buffer
            (insert-file-contents fff-home-schedule-file)
            (read (current-buffer))))))

(defun fff-home--schedule-parse ()
  "Return the events in the current buffer, the output of the command."
  (goto-char (point-min))
  ;; Python may print warnings before the line of JSON.
  (re-search-forward "^\\[")
  (goto-char (match-beginning 0))
  (mapcar (lambda (event)
            (let-alist event
              (list .start .end .all_day
                    (string-join (split-string .title) " "))))
          (json-parse-buffer :object-type 'alist :array-type 'list
                             :false-object nil)))

(defun fff-home--schedule-done (process _event)
  "Save and show the schedule that PROCESS has fetched."
  (unless (process-live-p process)
    (let ((buffer (process-buffer process)))
      (when (buffer-live-p buffer)
        (condition-case err
            (with-current-buffer buffer
              (unless (eq 0 (process-exit-status process))
                (error "%s" (or (car (last (split-string (buffer-string)
                                                         "\n" t " +")))
                                "it took too long")))
              (let ((schedule (cons (floor (float-time))
                                    (fff-home--schedule-parse))))
                ;; Appointments are private: readable by me only.
                (make-directory (file-name-directory fff-home-schedule-file) t)
                (with-file-modes #o600
                  (with-temp-file fff-home-schedule-file
                    (prin1 schedule (current-buffer))))
                (setq fff-home--schedule schedule
                      fff-home--schedule-error nil)))
          (error (setq fff-home--schedule-error (error-message-string err))))
        (kill-buffer buffer)))
    (fff-home--center)))

(defun fff-home--schedule-refresh ()
  "Fetch the schedule in the background if it is old."
  (let ((default-directory temporary-file-directory)
        (now (float-time)))
    (when (and (not noninteractive)
               fff-home-schedule-command
               (not (process-live-p fff-home--schedule-process))
               (> (- now (max fff-home--schedule-tried
                              (or (car fff-home--schedule) 0)))
                  (* 60 fff-home-schedule-minutes))
               (executable-find (car fff-home-schedule-command)))
      (setq fff-home--schedule-tried now)
      (let ((process (make-process
                      :name "fff-home-schedule"
                      :buffer (generate-new-buffer " *fff-home-schedule*")
                      :command fff-home-schedule-command
                      :connection-type 'pipe
                      :coding 'utf-8
                      :noquery t
                      :sentinel #'fff-home--schedule-done)))
        (setq fff-home--schedule-process process)
        (run-at-time 60 nil (lambda ()
                              (when (process-live-p process)
                                (delete-process process))))))))

(defun fff-home--schedule-day (time now)
  "Return the name of the day of TIME, as seen from NOW."
  (let ((day (format-time-string "%F" time))
        (days (lambda (n)
                (let ((date (decode-time now)))
                  (setf (decoded-time-day date) (+ n (decoded-time-day date))
                        (decoded-time-dst date) -1)
                  (format-time-string "%F" (encode-time date))))))
    (cond ((equal day (funcall days 0)) "Today")
          ((equal day (funcall days 1)) "Tomorrow")
          (t (format-time-string "%a %b %-d" time)))))

(defun fff-home--schedule-lines (&optional now)
  "Return the lines of the schedule as of NOW, a Unix time.
Events that are over are left out.  One that began before today is
listed under today."
  (let* ((now (or now (float-time)))
         (comment (lambda (string &rest args)
                    (propertize (truncate-string-to-width
                                 (apply #'format string args) 70 nil nil t)
                                'face 'font-lock-comment-face)))
         (events (seq-filter (lambda (event) (> (nth 1 event) now))
                             (cdr fff-home--schedule)))
         (hidden (- (length events) fff-home-schedule-max))
         (last-day nil))
    (append
     (mapcar
      (pcase-lambda (`(,start ,_ ,all-day ,title))
        (let* ((day (fff-home--schedule-day (max start now) now))
               (time (cond (all-day "all day")
                           ((equal day (fff-home--schedule-day start now))
                            (format-time-string "%-I:%M %p" start))
                           (t "now"))))
          (prog1 (concat (funcall comment "%-11s%8s  "
                                  (if (equal day last-day) "" day) time)
                         (truncate-string-to-width title 50 nil nil t))
            (setq last-day day))))
      (seq-take events fff-home-schedule-max))
     (when (> hidden 0)
       (list (funcall comment "%21s%d more" "" hidden)))
     (when (and fff-home--schedule (not events) (not fff-home--schedule-error))
       (list (funcall comment "Nothing scheduled this week")))
     (when fff-home--schedule-error
       (list (if fff-home--schedule
                 (funcall comment "Schedule from %s; could not update it"
                          (format-time-string "%a %-I:%M %p"
                                              (car fff-home--schedule)))
               (funcall comment "No schedule: %s"
                        fff-home--schedule-error)))))))

;;;; Mail

(defvar fff-home-mail-command '("notmuch" "new")
  "Command that fetches and indexes mail.  Nil to not fetch it.")

(defvar fff-home-mail-minutes 15
  "Fetch mail again when the last fetch was more than this many minutes ago.")

(defvar fff-home--mail-tried 0
  "Unix time of the last background fetch, failed or not.")

(defvar fff-home--mail-failed nil
  "Why the last fetch failed, or nil if it did not.
`locked' if it needed the password store's passphrase, or else t.")

(defvar fff-home--mail-process nil
  "The process that is fetching mail.")

(defun fff-home--mail-count (query)
  "Return the number of messages QUERY finds, or nil if notmuch fails."
  (let ((default-directory temporary-file-directory))
    (ignore-errors
      (string-to-number (car (process-lines "notmuch" "count" query))))))

(defun fff-home--mail-note (query)
  "Return the note of a `mail' item: how many messages QUERY finds."
  (let ((count (fff-home--mail-count query)))
    (concat (if count (format "%d new" count) "no mail index")
            (pcase fff-home--mail-failed
              ('nil "")
              ('locked ", locked")
              (_ ", could not fetch")))))

(defun fff-home--mail-done (process _event)
  "Show the new number of messages when PROCESS has fetched mail."
  (unless (process-live-p process)
    (let ((buffer (process-buffer process)))
      (setq fff-home--mail-failed
            (cond ((eq 0 (process-exit-status process)) nil)
                  ;; What gpg says when it may not ask for the passphrase.
                  ((and (buffer-live-p buffer)
                        (with-current-buffer buffer
                          (goto-char (point-min))
                          (search-forward "No pinentry" nil t)))
                   'locked)
                  (t t)))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))
    (fff-home--notes-show)))

(defun fff-home--mail-refresh ()
  "Fetch mail in the background if the page has a `mail' item.
Do nothing if the last fetch was recent, or before the first fetch,
which M-x fff-mail does.  This never asks for the password store's
passphrase: if that is needed, the fetch fails and the item's note says
\"locked\"."
  (let ((default-directory temporary-file-directory)
        (now (float-time)))
    (when (and (not noninteractive)
               fff-home-mail-command
               (seq-some (lambda (item) (eq (car-safe item) 'mail))
                         fff-home-items)
               (not (process-live-p fff-home--mail-process))
               (> (- now fff-home--mail-tried) (* 60 fff-home-mail-minutes))
               (file-directory-p "~/.mail/.notmuch")
               (executable-find (car fff-home-mail-command)))
      (setq fff-home--mail-tried now)
      (let ((process-environment
             (cons "PASSWORD_STORE_GPG_OPTS=--pinentry-mode error"
                   process-environment)))
        (setq fff-home--mail-process
              (make-process :name "fff-home-mail"
                            :buffer (generate-new-buffer " *fff-home-mail*")
                            :command fff-home-mail-command
                            :connection-type 'pipe
                            :noquery t
                            :sentinel #'fff-home--mail-done))))))

(defun fff-home-mail-wait ()
  "Wait for the background fetch, if there is one.
Two fetches can't run at once: mbsync locks the mail directory."
  (when (process-live-p fff-home--mail-process)
    (message "Waiting for the mail fetch that is running...")
    (while (process-live-p fff-home--mail-process)
      (accept-process-output fff-home--mail-process 0.1))))

;;;; Places in devdocs books

(defvar fff-home-places-file
  (expand-file-name "fff-data/places.eld" user-emacs-directory)
  "File that keeps the place I stopped reading each devdocs book at.")

(defvar fff-home--places 'unread
  "Where I stopped reading each devdocs book of the page.
An alist of (SLUG PATH POSITION TEXT): the page's path in the document
SLUG, the cursor's position on it and the text there.  The symbol `unread' before
`fff-home-places-file' has been read.")

(defvar fff-home--places-timer nil
  "Timer that writes `fff-home-places-file', when there is a place to save.")

(defun fff-home--places ()
  "Return the places, reading `fff-home-places-file' the first time."
  (when (eq fff-home--places 'unread)
    (setq fff-home--places
          (ignore-errors
            (with-temp-buffer
              (insert-file-contents fff-home-places-file)
              (read (current-buffer))))))
  fff-home--places)

(defun fff-home--places-write ()
  "Write the places to `fff-home-places-file', if any is not saved yet."
  (when (timerp fff-home--places-timer)
    (cancel-timer fff-home--places-timer)
    (setq fff-home--places-timer nil)
    (ignore-errors
      (make-directory (file-name-directory fff-home-places-file) t)
      (with-temp-file fff-home-places-file
        (prin1 fff-home--places (current-buffer))))))

(defun fff-home--place-record ()
  "Remember the cursor's place in the devdocs book being read.
Only for a book that is an item of the page.  For `post-command-hook'
in devdocs buffers; the file is written a little later, when Emacs is
idle, and when Emacs exits."
  (let-alist (car devdocs--stack)
    (when (and .doc.slug .path
               (seq-some (lambda (item)
                           (and (eq (car-safe item) 'devdocs)
                                (equal (cadr item) .doc.slug)))
                         fff-home-items))
      (let ((place (list .path (point)
                         (buffer-substring-no-properties
                          (point) (min (point-max) (+ (point) 80)))))
            (places (fff-home--places)))
        (unless (equal place (cdr (assoc .doc.slug places)))
          (setf (alist-get .doc.slug fff-home--places nil nil #'equal) place)
          (unless fff-home--places-timer
            (setq fff-home--places-timer
                  (run-with-idle-timer 5 nil #'fff-home--places-write))))))))

(defun fff-home--places-track ()
  "Remember the cursor's place in this devdocs buffer after each command."
  (add-hook 'post-command-hook #'fff-home--place-record nil t))

(add-hook 'devdocs-mode-hook #'fff-home--places-track)
(add-hook 'kill-emacs-hook #'fff-home--places-write)

(defun fff-home--devdocs-open (slug)
  "Show the devdocs document SLUG where I stopped reading it.
That is its first page if it has no place yet, or if the page of its
place is gone."
  (require 'devdocs)
  (pcase-let ((doc (devdocs--doc-metadata slug))
              (`(,path ,position ,text) (cdr (assoc slug (fff-home--places)))))
    (pop-to-buffer-same-window
     (or (and path (ignore-errors (devdocs-goto-page doc path)))
         (progn (setq position nil)
                (devdocs-goto-page doc 0))))
    (when (and position (fboundp 'fff-devdocs-go-to-place))
      (fff-devdocs-go-to-place position text))))

;;;; Notes after the labels

(defvar fff-home-command-notes nil
  "What to show after the labels of `command' items.
An alist of (COMMAND . FUNCTION).  COMMAND is a command's name, a
string; FUNCTION takes no arguments and returns a string, or nil to show
nothing.  It is called each time the page is shown, so it must be fast.")

(defun fff-home--note (item)
  "Return the text to show in parentheses after ITEM's label, or nil."
  (pcase item
    (`(mail ,query . ,_) (fff-home--mail-note query))
    (`(command ,name . ,_)
     (when-let* ((function (cdr (assoc name fff-home-command-notes))))
       (ignore-errors (funcall function))))))

(defun fff-home--notes-show ()
  "Show the current note of each item of the page that has one.
The note is a display property: the text stays the item's label."
  (when-let* ((buffer (get-buffer fff-home-buffer-name)))
    (with-current-buffer buffer
      (save-excursion
        (goto-char (point-min))
        (while (not (eobp))
          (when-let* ((item (get-text-property (point) 'fff-home-item)))
            (let ((note (fff-home--note item)))
              (with-silent-modifications
                (put-text-property
                 (point) (line-end-position) 'display
                 (and note (format "%s (%s)" (fff-home--label item) note))))))
          (forward-line 1))))))

;;;; The page

(defvar-local fff-home--top-space nil
  "Overlay whose blank space puts the list in the middle of the window.")

(defvar-local fff-home--terminal-space nil
  "Overlays that put the list in the middle of its windows in a terminal.
One for each window of a text frame that shows the page.")

(defvar-local fff-home--footer nil
  "Overlay that shows the schedule and the startup time under the list.")

(defun fff-home--footer-text ()
  "Return the line under the list: the time Emacs took to start.
Nil before Emacs has finished loading its init file."
  (and after-init-time
       (format "Emacs launched in %s seconds" (emacs-init-time "%.2f"))))

(defun fff-home--center (&rest _)
  "Put the list in the middle of its window, both ways.
Sideways, every line starts half the longest line's width left of the
window's center.  Downwards, one blank line that is not buffer text (the
cursor cannot go there) fills the top of the window.  Its height is a
display specification, half of what the window has left over, which
Emacs works out for each window as it draws it.  So the list is in the
middle the first time a window shows it, whatever the window's height:
blank lines counted here, for one window, were wrong in a new daemon's
first frame until this function ran again, and the list was drawn too
high for a moment.

A terminal cannot draw a line of another height: there that line is one
row.  Each window of a text frame gets the rest as blank lines of its
own, counted from that window's height.

The schedule goes one blank line under the list, and the startup time
one blank line under that, starting where the items start.  They are not
buffer text either."
  (when-let* ((buffer (get-buffer fff-home-buffer-name)))
    (with-current-buffer buffer
      (let* ((schedule (fff-home--schedule-lines))
             (lines (+ (count-lines (point-min) (point-max))
                       (if schedule (1+ (length schedule)) 0)))
             (width (apply #'max 0 (mapcar #'string-width schedule))))
        (save-excursion
          (goto-char (point-min))
          (while (not (eobp))
            (setq width (max width (string-width
                                    (buffer-substring (point)
                                                      (line-end-position)))))
            (forward-line 1)))
        (setq line-prefix
              `(space :align-to (- center ,(/ width 2.0))))
        (unless (overlayp fff-home--top-space)
          (setq fff-home--top-space (make-overlay 1 1)))
        (move-overlay fff-home--top-space (point-min) (point-min))
        ;; `text' is the height of the window's text area and a number
        ;; is that many lines; (0.5 . X) is half of X.
        (overlay-put fff-home--top-space 'before-string
                     (concat (propertize
                              " " 'display
                              `(space :height (0.5 . (- text ,lines))))
                             "\n"))
        (mapc #'delete-overlay fff-home--terminal-space)
        (setq fff-home--terminal-space nil)
        (dolist (window (get-buffer-window-list buffer nil t))
          (unless (display-graphic-p (window-frame window))
            (let ((overlay (make-overlay (point-min) (point-min))))
              ;; Shown in this window only.  One row less: the line
              ;; above is one row here.
              (overlay-put overlay 'window window)
              (overlay-put overlay 'before-string
                           (make-string
                            (max 0 (1- (/ (- (window-body-height window)
                                             lines)
                                          2)))
                            ?\n))
              (push overlay fff-home--terminal-space))))
        (unless (overlayp fff-home--footer)
          (setq fff-home--footer (make-overlay 1 1)))
        (move-overlay fff-home--footer (point-max) (point-max))
        (overlay-put
         fff-home--footer 'after-string
         (propertize
          (concat
           (when schedule
             (concat "\n\n" (string-join schedule "\n")))
           (when-let* ((text (fff-home--footer-text)))
             (propertize (concat "\n\n" text)
                         'face 'font-lock-comment-face)))
          ;; The items' own prefix: the same left edge.
          'line-prefix line-prefix))))))

(defun fff-home--shown (&rest _)
  "Draw the schedule and the items' notes as of now.
Fetch the schedule and mail if the last fetch is old."
  (fff-home--notes-show)
  (fff-home--center)
  (fff-home--schedule-refresh)
  (fff-home--mail-refresh))

(defun fff-home--snap ()
  "Keep the cursor at the start of an item's line.
The buffer holds the items and nothing else, so the cursor cannot leave
the list; this keeps it from wandering along a line as well."
  (unless (bolp)
    (beginning-of-line)))

(define-derived-mode fff-home-mode nil "Home"
  "Major mode of the home page, a list of what I am working on.
See the commentary of fff-home.el."
  (setq buffer-read-only t
        truncate-lines t)
  (add-hook 'post-command-hook #'fff-home--snap nil t)
  ;; Center again when the page gets a window or its window is resized.
  (add-hook 'window-buffer-change-functions #'fff-home--shown nil t)
  (add-hook 'window-size-change-functions #'fff-home--center nil t))

(defun fff-home-buffer ()
  "Return the home page's buffer, drawn afresh from `fff-home-items'."
  (let ((buffer (get-buffer-create fff-home-buffer-name)))
    (with-current-buffer buffer
      (unless (derived-mode-p 'fff-home-mode)
        (fff-home-mode))
      (let ((inhibit-read-only t)
            (line (line-number-at-pos))
            (items (condition-case err
                       (fff-home-items)
                     (error
                      (message "fff-home-items: %s"
                               (error-message-string err))
                      nil))))
        (erase-buffer)
        ;; No newline after the last item: every line is an item.
        (insert (mapconcat (lambda (item)
                             (propertize (fff-home--label item)
                                         'fff-home-item item))
                           items "\n"))
        (goto-char (point-min))
        (forward-line (1- line))
        (beginning-of-line))
      (fff-home--notes-show)
      (fff-home--schedule-load)
      (fff-home--center))
    buffer))

(defun fff-home ()
  "Show the home page, the list of what I am working on."
  (interactive)
  (let* ((buffer (fff-home-buffer))
         (item (with-current-buffer buffer (point))))
    (switch-to-buffer buffer)
    ;; `switch-to-buffer' goes back to where the cursor was in this
    ;; window, a place that drawing the page afresh has moved to the top.
    (goto-char item)))

(defvar fff-home--startup-done nil
  "Non-nil once Emacs has started up.")

(add-hook 'emacs-startup-hook (lambda () (setq fff-home--startup-done t)))

(defun fff-home-initial-buffer ()
  "Return the buffer a new Emacs or a new client frame starts in.
For `initial-buffer-choice'.  That is the home page, unless files or
directories were given on the command line: then it is one of those.
Without this `emacs FILE' would show FILE and the home page side by
side.  (`emacsclient -c FILE' never asks.)"
  (or (and (not fff-home--startup-done)
           (seq-find (lambda (buffer)
                       (or (buffer-file-name buffer)
                           (with-current-buffer buffer
                             (derived-mode-p 'dired-mode))))
                     (buffer-list)))
      (fff-home-buffer)))

;;;; Commands

(defun fff-home--item-at-point ()
  "Return the item on the current line of the home page, or nil."
  (and (derived-mode-p 'fff-home-mode)
       (get-text-property (line-beginning-position) 'fff-home-item)))

(defun fff-home-next ()
  "Move to the next item; stay on the last one."
  (interactive)
  (unless (= (line-end-position) (point-max))
    (forward-line 1)))

(defun fff-home-previous ()
  "Move to the previous item; stay on the first one."
  (interactive)
  (forward-line -1))

(defun fff-home--open (item)
  "Open ITEM.
Visit the file, show the devdocs document where I stopped reading it,
fetch mail and open notmuch, or run the command."
  (pcase item
    (`(file ,name . ,_) (find-file name))
    (`(devdocs ,slug . ,_) (fff-home--devdocs-open slug))
    (`(mail . ,_)
     (fff-mail-fetch)
     (setq fff-home--mail-failed nil
           fff-home--mail-tried (float-time)))
    (`(command ,name . ,_) (call-interactively (intern name)))))

(defun fff-home-open ()
  "Open the item under the cursor in the home page."
  (interactive)
  (fff-home--open (or (fff-home--item-at-point)
                      (user-error "No home page item here"))))

(defun fff-home--read-label (prompt items)
  "Read the label of one of ITEMS in the minibuffer, with PROMPT.
The items are listed in the page's order.  In the page, the item under
the cursor is the default."
  (let* ((labels (mapcar (lambda (item)
                           (substring-no-properties (fff-home--label item)))
                         items))
         (at-point (fff-home--item-at-point))
         (default (and at-point
                       (substring-no-properties (fff-home--label at-point)))))
    (completing-read
     (format-prompt prompt default)
     ;; Keep the page's order: do not let the completion UI sort them.
     (lambda (string predicate action)
       (if (eq action 'metadata)
           '(metadata (display-sort-function . identity)
                      (cycle-sort-function . identity))
         (complete-with-action action labels string predicate)))
     nil t nil nil default)))

(defun fff-home-select (label)
  "Pick one of the home page's items by its LABEL and open it.
Works from any buffer; the page need not be shown."
  (interactive
   (list (fff-home--read-label "Open"
                               (or (fff-home-items)
                                   (user-error "The home page has no items")))))
  (fff-home--open (or (fff-home--find label (fff-home-items))
                      (user-error "The home page has no `%s'" label))))

(defun fff-home-add ()
  "Add an item to the home page.
In a devdocs buffer, add the document being read.  Anywhere else, ask
for a file or directory, the current one by default."
  (interactive)
  (let* ((items (fff-home-items))
         (doc (and (derived-mode-p 'devdocs-mode)
                   (alist-get 'doc (car devdocs--stack))))
         (item
          (if doc
              (list 'devdocs (alist-get 'slug doc) (alist-get 'name doc))
            (let ((current (or buffer-file-name
                               (and (derived-mode-p 'dired-mode)
                                    default-directory))))
              (list 'file
                    (abbreviate-file-name
                     (expand-file-name
                      (read-file-name "Add to the home page: "
                                      nil current t
                                      (and buffer-file-name
                                           (file-name-nondirectory
                                            buffer-file-name)))))))))
         (label (substring-no-properties (fff-home--label item))))
    (when (fff-home--find label items)
      (user-error "The home page already has `%s'" label))
    (fff-home--save (append items (list item)))
    (message "Added `%s' to the home page" label)))

(defun fff-home-remove (label)
  "Remove the item shown as LABEL from the home page.
In the page, the item under the cursor is the default."
  (interactive
   (list (fff-home--read-label "Remove from the home page"
                               (or (fff-home-items)
                                   (user-error "The home page has no items")))))
  (let* ((items (fff-home-items))
         (item (or (fff-home--find label items)
                   (user-error "The home page has no `%s'" label))))
    (fff-home--save (remq item items))
    (message "Removed `%s' from the home page" label)))

(provide 'fff-home)
;;; fff-home.el ends here
