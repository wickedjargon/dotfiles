;;; fff-usage.el --- Which keys, functions and packages of my config I use -*- lexical-binding: t; -*-

;;; Commentary:

;; A log of what I use, to find what I don't: the key bindings to
;; unmap, and the functions and packages to remove from my config.
;;
;;   M-x fff-usage-report   show what is used and what is not
;;
;; `fff-usage-mode' records three things while Emacs runs:
;;
;; - Commands: each command run, with the keys that ran it.  A command
;;   run another way (M-x, embark) is recorded with no keys, so a
;;   binding counts as used only when its keys were pressed.
;; - Calls: each call of a function my config defines, counted by an
;;   advice.  This sees the functions run by hooks and timers too.
;; - Packages: which `use-package' packages are loaded.
;;
;; What my config defines is found by reading its source files (see
;; `fff-usage-scan'): the functions, the key bindings and the
;; `use-package' forms, wherever they are nested.
;;
;; Each Emacs session writes its own file in `fff-usage-directory', when
;; Emacs is idle and when it exits, so two sessions never write the same
;; file.  The report adds all the files up.
;;
;; A package with no commands seen is not always unused: a theme or a
;; completion UI works without commands.  The report lists those apart.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)

;;; Options

(defvar fff-usage-directory
  (expand-file-name "fff-data/usage/" user-emacs-directory)
  "Directory of the usage files, one per Emacs session.")

(defvar fff-usage-config-directory user-emacs-directory
  "Directory of the config whose use is recorded.
Its files are init.el, early-init.el and the .el files of the
directories fff-lisp and fff-modules.")

(defvar fff-usage-leader-maps '(fff-leader-map)
  "Keymaps (symbols) whose keys are pressed after a leader key.")

(defvar fff-usage-leader-keys '("SPC" "C-SPC" "C-@")
  "The leader keys, as `key-description' shows them.")

(defvar fff-usage-save-idle-seconds 60
  "Seconds of idle time after which the session's usage is written.")

(defvar fff-usage-minimum-session-seconds 120
  "A session shorter than this many seconds is not counted.
Its usage is not written, and the report leaves out the files of such
sessions that are there already.  They are Emacs started to look at
one thing, or by a script: counted, they would make a package look
less used than it is (\"loaded in 3 of 40 sessions\").")

;;; Recording

(defconst fff-usage--definers
  '(defun cl-defun
    define-minor-mode define-derived-mode define-globalized-minor-mode
    evil-define-command evil-define-motion evil-define-operator
    evil-define-text-object)
  "The forms that define a function, named by their second element.")

(defvar fff-usage--commands (make-hash-table :test #'equal)
  "Commands run in this session: (COMMAND . KEYS) -> count.
KEYS is a key description, or nil when no keys ran COMMAND.")

(defvar fff-usage--calls (make-hash-table :test #'eq)
  "Calls of my config's functions in this session: FUNCTION -> count.")

(defvar fff-usage--dirty nil
  "Non-nil when something was recorded since the last save.")

(defvar fff-usage--pending nil
  "Alist of (RECURSION-DEPTH . COMMAND): the commands now running.
Each is the last command that keys ran at that depth.  There is more
than one while a command reads from the minibuffer: the command, and
the last one run in the minibuffer.")

(defvar fff-usage--other nil
  "Alist of (RECURSION-DEPTH . COMMAND): commands run with no keys.
COMMAND is what the command pending at that depth ran in its place,
as M-x does.  It is counted once, and noted here so as not to be
counted again.")

(defvar fff-usage--last nil
  "The last command that keys ran, at any depth.")

(defvar fff-usage--names nil
  "What `fff-usage--scan-names' found when `fff-usage-mode' was turned on.")

(defvar fff-usage--start (float-time)
  "When this session's recording started.")

(defvar fff-usage--timer nil)

(defun fff-usage--count (command keys)
  "Count one run of COMMAND by KEYS."
  (let ((entry (cons command keys)))
    (puthash entry (1+ (gethash entry fff-usage--commands 0))
             fff-usage--commands))
  (setq fff-usage--dirty t))

(defun fff-usage--keys (command)
  "Return the description of the keys that ran COMMAND.
Typed text is one entry, not one per character."
  (if (string-search "self-insert" (symbol-name command))
      ""
    (key-description (this-single-command-keys))))

(defun fff-usage--forget-deeper (depth)
  "Forget the commands noted at a recursion depth of more than DEPTH."
  (setq fff-usage--pending
        (seq-remove (lambda (entry) (> (car entry) depth))
                    fff-usage--pending)
        fff-usage--other
        (seq-remove (lambda (entry) (> (car entry) depth))
                    fff-usage--other)))

(defun fff-usage--pre-command ()
  "Record the command about to run, with its keys."
  (let ((command real-this-command)
        (depth (recursion-depth)))
    (fff-usage--forget-deeper depth)
    (setf (alist-get depth fff-usage--pending) command
          (alist-get depth fff-usage--other) nil)
    (setq fff-usage--last command)
    (when (and command (symbolp command))
      (fff-usage--count command (fff-usage--keys command)))))

(defun fff-usage--minibuffer-exit ()
  "Forget the commands run in the minibuffer that is being left.
The next minibuffer is at the same depth, and is another one."
  (fff-usage--forget-deeper (1- (recursion-depth))))

(defun fff-usage--post-command ()
  "Record the command that ran, if it is not one that keys ran.
That is the case after M-x: the keys ran `execute-extended-command',
which ran another command.

This hook runs at other times than the end of a command, with a
command that keys did run and that is counted already:
- when a command starts to read from the minibuffer (or enters
  another recursive edit), with that command;
- after C-g in a minibuffer, with the command that quit.
A command run with no keys is seen more than once too, if it reads
from the minibuffer.  It is counted the first time."
  (let* ((command real-this-command)
         (depth (recursion-depth))
         ;; The depth of the command that keys ran, and that ran this
         ;; one: here, or one up when a recursive edit just began.
         (owner (if (assq depth fff-usage--pending) depth (1- depth))))
    (when (and command (symbolp command)
               (not (eq command fff-usage--last))
               (not (seq-some (lambda (entry)
                                (and (<= (car entry) depth)
                                     (eq (cdr entry) command)))
                              fff-usage--pending))
               (not (eq command (alist-get owner fff-usage--other))))
      (setf (alist-get owner fff-usage--other) command)
      (fff-usage--count command nil))))

(defun fff-usage--advise (function)
  "Count the calls of FUNCTION, now or once it is defined.
Not if it is a macro: the search for names can find one."
  (unless (or (macrop function) (special-form-p function))
    (advice-add function :before
                (lambda (&rest _)
                  (puthash function
                           (1+ (gethash function fff-usage--calls 0))
                           fff-usage--calls)
                  (setq fff-usage--dirty t))
                '((name . fff-usage)))))

(defun fff-usage--own-p (function)
  "Return non-nil if FUNCTION is one of this library's."
  (string-prefix-p "fff-usage" (symbol-name function)))

(defun fff-usage--scan-names ()
  "Return (FUNCTIONS . PACKAGES): the names my config defines.
Found by a search of the source files, which takes a millisecond or
two: this runs at startup.  A definition in a comment is found too,
which does no harm here.  The report reads the files properly, with
`fff-usage-scan'."
  (let ((definition
         (concat "(" (regexp-opt (mapcar #'symbol-name
                                         (cons 'use-package
                                               fff-usage--definers))
                                 t)
                 "[ \t\n]+\\([^][ \t\n()\"';`,]+\\)"))
        functions packages)
    (with-temp-buffer
      (dolist (file (seq-remove
                     (lambda (file)
                       (equal (file-name-nondirectory file) "fff-usage.el"))
                     (fff-usage--config-files)))
        (erase-buffer)
        (insert-file-contents file)
        (while (re-search-forward definition nil t)
          (let ((name (intern (match-string 2))))
            (cond ((equal (match-string 1) "use-package")
                   (push name packages))
                  ((not (fff-usage--own-p name))
                   (push name functions)))))))
    (cons (delete-dups functions) (delete-dups packages))))

;;; Saving

(defun fff-usage--session-file ()
  "Return the name of this session's usage file."
  (expand-file-name
   (format "%s-%d.eld"
           (format-time-string "%Y%m%dT%H%M%S" fff-usage--start)
           (emacs-pid))
   fff-usage-directory))

(defun fff-usage--loaded-packages ()
  "Return the scanned `use-package' packages that are loaded."
  (let ((built (make-hash-table :test #'equal)))
    (dolist (entry load-history)
      (when (and (stringp (car entry))
                 (string-match "/straight/build/\\([^/]+\\)/" (car entry)))
        (puthash (match-string 1 (car entry)) t built)))
    (seq-filter (lambda (package)
                  (or (featurep package)
                      (gethash (symbol-name package) built)))
                (cdr fff-usage--names))))

(defun fff-usage--long-enough-p (start end)
  "Return non-nil if a session from START to END is one to count."
  (>= (- end start) fff-usage-minimum-session-seconds))

(defun fff-usage-save ()
  "Write this session's usage to its file, if there is anything new.
Not while the session is shorter than
`fff-usage-minimum-session-seconds': what it recorded is kept, and
written once it is long enough."
  (when (and fff-usage--dirty
             (fff-usage--long-enough-p fff-usage--start (float-time)))
    (let (commands calls)
      (maphash (lambda (entry count)
                 (push (list (car entry) (cdr entry) count) commands))
               fff-usage--commands)
      (maphash (lambda (function count) (push (cons function count) calls))
               fff-usage--calls)
      (make-directory fff-usage-directory t)
      (with-temp-file (fff-usage--session-file)
        (let ((print-length nil) (print-level nil))
          (insert ";;; -*- lisp-data -*-\n")
          (prin1 (list :start fff-usage--start
                       :end (float-time)
                       :commands commands
                       :calls calls
                       :loaded (fff-usage--loaded-packages))
                 (current-buffer))
          (insert "\n"))))
    (setq fff-usage--dirty nil)))

;;;###autoload
(define-minor-mode fff-usage-mode
  "Record the commands, functions and packages I use.
See `fff-usage-report'."
  :global t
  :group 'convenience
  (when (timerp fff-usage--timer)
    (cancel-timer fff-usage--timer)
    (setq fff-usage--timer nil))
  (cond
   (fff-usage-mode
    (setq fff-usage--names (fff-usage--scan-names))
    (mapc #'fff-usage--advise (car fff-usage--names))
    (add-hook 'pre-command-hook #'fff-usage--pre-command)
    (add-hook 'post-command-hook #'fff-usage--post-command)
    (add-hook 'minibuffer-exit-hook #'fff-usage--minibuffer-exit)
    (add-hook 'kill-emacs-hook #'fff-usage-save)
    (setq fff-usage--timer
          (run-with-idle-timer fff-usage-save-idle-seconds t
                               #'fff-usage-save)))
   (t
    (fff-usage-save)
    (dolist (function (car fff-usage--names))
      (advice-remove function 'fff-usage))
    (remove-hook 'pre-command-hook #'fff-usage--pre-command)
    (remove-hook 'post-command-hook #'fff-usage--post-command)
    (remove-hook 'minibuffer-exit-hook #'fff-usage--minibuffer-exit)
    (remove-hook 'kill-emacs-hook #'fff-usage-save))))

;;; Reading the Config

;; Filled by `fff-usage-scan', newest first.
(defvar fff-usage--found-functions nil)
(defvar fff-usage--found-bindings nil)
(defvar fff-usage--found-packages nil)

(defun fff-usage--config-files ()
  "Return the source files of the config."
  (let ((dir fff-usage-config-directory))
    (append
     (seq-filter #'file-readable-p
                 (list (expand-file-name "early-init.el" dir)
                       (expand-file-name "init.el" dir)))
     (seq-mapcat (lambda (sub)
                   (let ((sub (expand-file-name sub dir)))
                     (and (file-directory-p sub)
                          (directory-files sub t "\\`[^.].*\\.el\\'"))))
                 '("fff-lisp" "fff-modules")))))

(defun fff-usage--key (form kbd-syntax)
  "Return the description of the key that FORM stands for, or nil.
FORM is as written in a binding: a string, a vector or (kbd STRING).
With KBD-SYNTAX a string is in the syntax of `kbd', as `keymap-set'
takes it.  Nil for a remapping and for a key worked out when run."
  (let ((key (ignore-errors
               (pcase form
                 (`(kbd ,(and string (pred stringp)))
                  (key-description (kbd string)))
                 ((pred stringp)
                  (key-description (if kbd-syntax (kbd form) form)))
                 ((pred vectorp) (key-description form))))))
    (and key
         (not (string-empty-p key))
         (not (string-prefix-p "<remap>" key))
         key)))

(defun fff-usage--command (form)
  "Return the command that FORM names: #\\='COMMAND or \\='COMMAND."
  (pcase form
    (`(,(or 'function 'quote) ,(and command (pred symbolp))) command)))

(defun fff-usage--found-binding (key command map leader file pos)
  "Note that KEY runs COMMAND in MAP, as written in FILE at POS.
KEY and COMMAND are as `fff-usage--key' and `fff-usage--command'
return them: nothing is noted when either is nil.  LEADER is non-nil
when KEY is pressed after a leader key."
  (when (and key command)
    (push (list :key key :command command :map map :leader leader
                :file file :pos pos)
          fff-usage--found-bindings)))

(defun fff-usage--scan-bind (spec file pos)
  "Note the bindings of SPEC, the value of a `use-package' :bind."
  (let ((items (if (and (consp spec)
                        (or (stringp (car spec)) (vectorp (car spec))))
                   (list spec)
                 spec))
        (map 'global))
    (while (consp items)
      (let ((item (pop items)))
        (cond ((eq item :map) (setq map (pop items)))
              ((keywordp item) (pop items))
              ((and (consp item) (symbolp (cdr item)))
               (fff-usage--found-binding
                (fff-usage--key (car item) t) (cdr item) map nil
                file pos)))))))

(defun fff-usage--scan-pairs (pairs map leader kbd-syntax file pos)
  "Note the bindings of PAIRS, a list KEY COMMAND KEY COMMAND..."
  (while (consp (cdr-safe pairs))
    (fff-usage--found-binding
     (fff-usage--key (car pairs) kbd-syntax)
     (fff-usage--command (cadr pairs))
     map leader file pos)
    (setq pairs (cddr pairs))))

(defconst fff-usage--binders
  '(use-package defvar-keymap global-set-key keymap-global-set
    local-set-key define-key keymap-set evil-define-key evil-define-key*
    fff-leader-set-key-for-mode fff-set-run-key)
  "The forms that bind keys, and `use-package'.")

(defun fff-usage--scan-form (form file pos)
  "Note what FORM defines, and what the forms inside it define.
FORM was read from FILE, in a top-level form that starts at POS."
  (when (or (memq (car form) fff-usage--definers)
            (memq (car form) fff-usage--binders))
    (fff-usage--scan-form-1 form file pos))
  ;; The forms inside: a `defun' in a `use-package', a binding in a
  ;; `with-eval-after-load'.  Not into quoted data.
  (unless (memq (car form) '(quote function))
    (while (consp form)
      (when (consp (car form))
        (fff-usage--scan-form (car form) file pos))
      (setq form (cdr form)))))

(defun fff-usage--scan-form-1 (form file pos)
  "Note what FORM itself defines.
FORM was read from FILE, in a top-level form that starts at POS."
  (pcase form
    (`(,(and definer (guard (memq definer fff-usage--definers)))
       ,(and name (pred symbolp)) . ,_)
     (when name
       (push (list name file pos) fff-usage--found-functions)))
    (`(use-package ,(and name (pred symbolp)) . ,args)
     (push (list name file pos) fff-usage--found-packages)
     (while (consp args)
       (when (memq (car args) '(:bind :bind*))
         (fff-usage--scan-bind (car-safe (cdr args)) file pos))
       (setq args (cdr args))))
    (`(defvar-keymap ,(and name (pred symbolp)) . ,rest)
     (while (keywordp (car-safe rest))
       (setq rest (cddr rest)))
     (fff-usage--scan-pairs rest name (memq name fff-usage-leader-maps)
                            t file pos))
    (`(,(or 'global-set-key 'keymap-global-set 'local-set-key) ,key ,def)
     (fff-usage--found-binding
      (fff-usage--key key (eq (car form) 'keymap-global-set))
      (fff-usage--command def)
      (if (eq (car form) 'local-set-key) 'local 'global) nil file pos))
    (`(,(or 'define-key 'keymap-set) ,map ,key ,def)
     (fff-usage--found-binding
      (fff-usage--key key (eq (car form) 'keymap-set))
      (fff-usage--command def) map nil file pos))
    (`(,(or 'evil-define-key 'evil-define-key*) ,_state ,map . ,pairs)
     (fff-usage--scan-pairs pairs (or (fff-usage--command map) map)
                            nil nil file pos))
    (`(fff-leader-set-key-for-mode ,mode ,key ,def)
     (fff-usage--found-binding
      (fff-usage--key key t) (fff-usage--command def)
      (or (fff-usage--command mode) mode) t file pos))
    (`(fff-set-run-key ,mode ,map ,def)
     (fff-usage--found-binding
      "c c" (fff-usage--command def) (or (fff-usage--command mode) mode) t
      file pos)
     (fff-usage--found-binding
      "C-c c" (fff-usage--command def) map nil file pos))))

(defun fff-usage-scan ()
  "Read the config's source files; return what they define.
A plist, each value in the order of the source:
  :functions  list of (NAME FILE POS)
  :packages   list of (NAME FILE POS), the `use-package' forms
  :bindings   list of plists with :key (a key description), :command,
              :map, :leader (non-nil if pressed after a leader key),
              :file and :pos
POS is where the top-level form that holds the definition starts."
  (let (fff-usage--found-functions
        fff-usage--found-bindings
        fff-usage--found-packages)
    (dolist (file (fff-usage--config-files))
      (with-temp-buffer
        (insert-file-contents file)
        (with-syntax-table emacs-lisp-mode-syntax-table
          (condition-case nil
              (while t
                (forward-comment (point-max))
                (let* ((pos (point))
                       (form (read (current-buffer))))
                  (when (consp form)
                    (fff-usage--scan-form form file pos))))
            (error nil)))))
    (list :functions (nreverse fff-usage--found-functions)
          :packages (nreverse fff-usage--found-packages)
          :bindings (nreverse fff-usage--found-bindings))))

;;; Adding Up

(defun fff-usage--read-file (file)
  "Return the usage data in FILE, or nil if it cannot be read."
  (ignore-errors
    (with-temp-buffer
      (insert-file-contents file)
      (read (current-buffer)))))

(defun fff-usage--totals ()
  "Add up the usage files.  Return a plist:
  :sessions  how many sessions
  :start     when the first one started
  :end       when the last one was written
  :commands  hash table COMMAND -> alist of (KEYS . count)
  :calls     hash table FUNCTION -> count
  :loaded    hash table PACKAGE -> number of sessions that loaded it"
  (let ((commands (make-hash-table :test #'eq))
        (calls (make-hash-table :test #'eq))
        (loaded (make-hash-table :test #'eq))
        (sessions 0) start end)
    (dolist (file (and (file-directory-p fff-usage-directory)
                       (directory-files fff-usage-directory t "\\.eld\\'")))
      (when-let* ((data (fff-usage--read-file file))
                  ((plist-get data :start))
                  ((plist-get data :end))
                  ((fff-usage--long-enough-p (plist-get data :start)
                                             (plist-get data :end))))
        (cl-incf sessions)
        (setq start (min (or start (plist-get data :start))
                         (plist-get data :start))
              end (max (or end (plist-get data :end))
                       (plist-get data :end)))
        (pcase-dolist (`(,command ,keys ,count) (plist-get data :commands))
          (cl-incf (alist-get keys (gethash command commands) 0 nil #'equal)
                   count))
        (pcase-dolist (`(,function . ,count) (plist-get data :calls))
          (cl-incf (gethash function calls 0) count))
        (dolist (package (plist-get data :loaded))
          (cl-incf (gethash package loaded 0)))))
    (list :sessions sessions :start start :end end
          :commands commands :calls calls :loaded loaded)))

(defun fff-usage--command-count (command totals)
  "Return how many times COMMAND was run, by any means, in TOTALS."
  (apply #'+ (mapcar #'cdr (gethash command (plist-get totals :commands)))))

(defun fff-usage--binding-count (binding totals)
  "Return how many times the keys of BINDING ran its command in TOTALS."
  (let* ((key (plist-get binding :key))
         (leader-keys (and (plist-get binding :leader)
                           (mapcar (lambda (leader) (concat leader " " key))
                                   fff-usage-leader-keys)))
         (count 0))
    (pcase-dolist (`(,keys . ,n)
                   (gethash (plist-get binding :command)
                            (plist-get totals :commands)))
      (when (and keys
                 (if leader-keys
                     (member keys leader-keys)
                   ;; After a prefix too: a key of a map that is bound
                   ;; under C-c, or under the leader key.
                   (or (equal keys key)
                       (string-suffix-p (concat " " key) keys))))
        (cl-incf count n)))
    count))

(defun fff-usage--function-count (function totals)
  "Return how many times FUNCTION was called or run in TOTALS."
  (max (gethash function (plist-get totals :calls) 0)
       (fff-usage--command-count function totals)))

(defun fff-usage--command-packages (command)
  "Return the names (strings) COMMAND's package may have.
They are the name of its directory, if straight.el built it, and the
name of its file."
  (when-let* ((file (ignore-errors (symbol-file command 'defun)))
              (file (if (file-name-absolute-p file)
                        file
                      (or (locate-library file) file))))
    (delq nil
          (list (and (string-match "/straight/build/\\([^/]+\\)/" file)
                     (match-string 1 file))
                (string-remove-suffix
                 "-autoloads"
                 (file-name-base (string-remove-suffix ".gz" file)))))))

(defun fff-usage--package-counts (totals)
  "Return a hash table: package name (string) -> commands run in TOTALS."
  (let ((counts (make-hash-table :test #'equal)))
    (maphash (lambda (command _)
               (let ((count (fff-usage--command-count command totals)))
                 (dolist (name (seq-uniq
                                (fff-usage--command-packages command)))
                   (cl-incf (gethash name counts 0) count))))
             (plist-get totals :commands))
    counts))

;;; Report

(defconst fff-usage-report-buffer-name "*usage*"
  "Name of the report's buffer.")

(defun fff-usage--visit (file pos text)
  "Show FILE at the first TEXT after POS."
  (find-file-other-window file)
  (goto-char (min pos (point-max)))
  (when (and text (search-forward text nil t))
    (goto-char (match-beginning 0))))

(defun fff-usage--row (count columns file pos text)
  "Insert a report line: COUNT, then COLUMNS, each padded to a width.
COUNT is nil in a list of what is not used.  COLUMNS is a list of
\(STRING . WIDTH).  The line is a button that shows FILE at the first
TEXT after POS."
  (let ((start (point)))
    (insert (if count (format "%7d  " count) "  "))
    (pcase-dolist (`(,string . ,width) columns)
      (insert (string-pad string width) " "))
    (delete-horizontal-space t)
    (make-text-button
     start (point) 'face 'default 'follow-link t
     'help-echo "Show where this is defined"
     'action (lambda (_) (fff-usage--visit file pos text)))
    (insert "\n")))

(defun fff-usage--section (title rows)
  "Insert the heading TITLE with the number of ROWS, then call each row.
ROWS is a list of functions that insert one line each."
  (insert (format "\n* %s (%d)\n" title (length rows)))
  (mapc #'funcall rows))

(defun fff-usage--by-count (rows)
  "Sort ROWS, a list of (COUNT . ROW), by COUNT; return the rows only."
  (mapcar #'cdr (sort rows (lambda (a b) (> (car a) (car b))))))

(defun fff-usage--binding-keys (binding)
  "Return the keys of BINDING as the report shows them."
  (if (plist-get binding :leader)
      (concat (car fff-usage-leader-keys) " " (plist-get binding :key))
    (plist-get binding :key)))

(defun fff-usage--binding-rows (scan totals)
  "Return (UNUSED . USED): the rows of the bindings in SCAN."
  (let (unused used)
    (dolist (binding (plist-get scan :bindings))
      (let* ((command (plist-get binding :command))
             (count (fff-usage--binding-count binding totals))
             (other (- (fff-usage--command-count command totals) count))
             (file (plist-get binding :file))
             (pos (plist-get binding :pos))
             (columns
              (list (cons (fff-usage--binding-keys binding) 14)
                    (cons (symbol-name command) 40)
                    (cons (format "%s" (plist-get binding :map)) 28)
                    (cons (if (and (zerop count) (> other 0))
                              (format "command run %d times another way"
                                      other)
                            "")
                          0)))
             (row (lambda ()
                    (fff-usage--row (and (> count 0) count) columns file pos
                                    (symbol-name command)))))
        (if (zerop count)
            (push row unused)
          (push (cons count row) used))))
    (cons (nreverse unused) (fff-usage--by-count used))))

(defun fff-usage--function-rows (scan totals)
  "Return (UNUSED . USED): the rows of the functions in SCAN."
  (let (unused used seen)
    (pcase-dolist (`(,function ,file ,pos) (plist-get scan :functions))
      (unless (or (memq function seen) (fff-usage--own-p function))
        (push function seen)
        (let* ((count (fff-usage--function-count function totals))
               (columns (list (cons (symbol-name function) 44)
                              (cons (file-name-nondirectory file) 0)))
               (row (lambda ()
                      (fff-usage--row (and (> count 0) count) columns
                                      file pos (symbol-name function)))))
          (if (zerop count)
              (push row unused)
            (push (cons count row) used)))))
    (cons (nreverse unused) (fff-usage--by-count used))))

(defun fff-usage--package-rows (scan totals)
  "Return (NEVER-LOADED LOADED USED): the rows of the packages in SCAN."
  (let ((counts (fff-usage--package-counts totals))
        (sessions (plist-get totals :sessions))
        never loaded used seen)
    (pcase-dolist (`(,package ,file ,pos) (plist-get scan :packages))
      (unless (memq package seen)
        (push package seen)
        (let* ((count (gethash (symbol-name package) counts 0))
               (loads (gethash package (plist-get totals :loaded) 0))
               (columns
                (list (cons (symbol-name package) 30)
                      (cons (format "loaded in %d of %d sessions"
                                    loads sessions)
                            30)
                      (cons (file-name-nondirectory file) 0)))
               (row (lambda ()
                      (fff-usage--row
                       (and (> count 0) count) columns file pos
                       (format "(use-package %s" package)))))
          (cond ((> count 0) (push (cons count row) used))
                ((> loads 0) (push row loaded))
                (t (push row never))))))
    (list (nreverse never) (nreverse loaded) (fff-usage--by-count used))))

;;;###autoload
(defun fff-usage-report ()
  "Show which keys, functions and packages of my config I use.
RET on a line shows where the thing is defined.

A key binding is used when its keys ran its command; a function, when
it was called or run as a command; a package, when one of its commands
was run.  The numbers are how many times."
  (interactive)
  (fff-usage-save)
  (let* ((scan (fff-usage-scan))
         (totals (fff-usage--totals))
         (bindings (fff-usage--binding-rows scan totals))
         (functions (fff-usage--function-rows scan totals))
         (packages (fff-usage--package-rows scan totals))
         (day (lambda (time)
                (if time (format-time-string "%Y-%m-%d" time) "?")))
         (commands 0))
    (maphash (lambda (command _)
               (cl-incf commands (fff-usage--command-count command totals)))
             (plist-get totals :commands))
    (with-current-buffer (get-buffer-create fff-usage-report-buffer-name)
      (outline-mode)
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (format "Usage of my Emacs config: %d sessions, %s to %s, \
%d commands run\n"
                        (plist-get totals :sessions)
                        (funcall day (plist-get totals :start))
                        (funcall day (plist-get totals :end))
                        commands))
        (fff-usage--section "Key bindings not used" (car bindings))
        (fff-usage--section "Key bindings used" (cdr bindings))
        (fff-usage--section "Functions not used" (car functions))
        (fff-usage--section "Functions used" (cdr functions))
        (fff-usage--section "Packages never loaded" (nth 0 packages))
        (fff-usage--section
         "Packages loaded, none of their commands run (may work without)"
         (nth 1 packages))
        (fff-usage--section "Packages used" (nth 2 packages)))
      (setq buffer-read-only t
            truncate-lines t)
      (goto-char (point-min))
      (pop-to-buffer (current-buffer)))))

(provide 'fff-usage)

;;; fff-usage.el ends here
