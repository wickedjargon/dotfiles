;;; fff-misc.el --- Commands that fit no other fff library -*- lexical-binding: t; -*-

;;; Commentary:

;; Personal commands, split out of the old fff-functions.el.

;;; Code:

;;;; Miscellaneous


(defun fff-Info-search-previous ()
  "Search for previous regexp from a previous `Info-search' command."
  (interactive nil Info-mode)
  (let ((case-fold-search Info-search-case-fold))
    (if Info-search-history
        (Info-search-backward (car Info-search-history))
      (call-interactively 'Info-search))))

;; Section headers that every Emacs Lisp file has, not categories.
(defconst fff--package-list-skip-headers
  "\\`\\(?:Commentary:\\|Code:\\|.*\\.el\\b.*\\)\\'"
  "Regexp of `;;; ' headers that `fff-find-packages-with-categories' ignores.")

(defun fff--use-package-straight-p (form)
  "Non-nil if the `use-package' FORM has a non-nil `:straight' value.
A body is not a plist (`:config' takes several forms), so walk it."
  (let ((rest (cddr form)) found)
    (while rest
      (if (eq (car rest) :straight)
          (setq found (cadr rest) rest nil)
        (setq rest (cdr rest))))
    found))

(defun fff--package-list-scan (file)
  "Return the `;;;' headers and `use-package' forms of FILE, in order.
Each item is (category NAME) for a `;;; NAME' header or
\(package NAME LINE BUILT-IN) for a `use-package' form; BUILT-IN is
non-nil when the form has no non-nil `:straight'."
  (let (items)
    (with-temp-buffer
      (insert-file-contents file)
      (with-syntax-table emacs-lisp-mode-syntax-table
        (goto-char (point-min))
        (while (re-search-forward
                "^;;;[ \t]+\\(.*?\\)[ \t]*$\\|(use-package[ \t\n]" nil t)
          (let ((start (match-beginning 0))
                (header (match-string 1)))
            (cond
             (header
              (unless (string-match-p fff--package-list-skip-headers header)
                (push (list 'category header) items)))
             ;; Skip `(use-package' inside comments and strings.
             ((nth 8 (syntax-ppss start)))
             (t
              (goto-char start)
              (condition-case nil
                  (let ((form (read (current-buffer)))
                        (line (line-number-at-pos start)))
                    (when (symbolp (cadr form))
                      (push (list 'package (symbol-name (cadr form)) line
                                  (not (fff--use-package-straight-p form)))
                            items)))
                (error (goto-char (1+ start))))))))))
    (nreverse items)))

(defun fff-package-list-open ()
  "Open the `use-package' form of the package on the current line."
  (interactive)
  (let ((button (save-excursion
                  (beginning-of-line)
                  (next-button (point) (line-end-position)))))
    (if (and button (< (button-start button) (line-end-position)))
        (push-button (button-start button))
      (user-error "No package on this line"))))

(defvar-keymap fff-package-list-line-map
  :doc "Keymap on every package line of `fff-find-packages-with-categories'.
A text property, so RET works anywhere on the line, in any evil state."
  :parent button-map
  "RET" #'fff-package-list-open)

(defun fff-find-packages-with-categories (&optional all)
  "List the packages the config installs, under their `;;;' headers.
Scans init.el and fff-modules/*.el, one file after another, and
lists every `use-package' form with `:straight'.  With prefix argument
ALL, list built-in packages too, marked \"(built-in)\".
RET anywhere on a package's line, or a click on its name, opens its
`use-package' form."
  (interactive "P")
  (let* ((modules (expand-file-name "fff-modules" user-emacs-directory))
         (files (cons (expand-file-name "init.el" user-emacs-directory)
                      (directory-files modules t "\\.el\\'")))
         (count 0))
    (with-current-buffer (get-buffer-create "*Packages & Categories*")
      (let ((inhibit-read-only t))
        (erase-buffer)
        (dolist (file files)
          (let (pending-file pending-category)
            (setq pending-file (file-name-nondirectory file))
            (pcase-dolist (`(,type ,name ,line ,built-in)
                           (fff--package-list-scan file))
              (if (eq type 'category)
                  (setq pending-category name)
                (when (or all (not built-in))
                  (when pending-file
                    (insert (propertize (format "%s\n" pending-file)
                                        'face 'bold))
                    (setq pending-file nil))
                  (when pending-category
                    (insert (format "  ;;; %s\n" pending-category))
                    (setq pending-category nil))
                  (let ((line-start (point)))
                    (insert "    ")
                    (insert-text-button
                     name
                     'follow-link t     ; a left click opens it too
                     'action (lambda (_)
                               ;; Same window, like the other full-screen
                               ;; buffers (`display-buffer-base-action').
                               (find-file file)
                               (goto-char (point-min))
                               (forward-line (1- line))))
                    (insert (if built-in " (built-in)\n" "\n"))
                    (put-text-property line-start (point) 'keymap
                                       fff-package-list-line-map))
                  (setq count (1+ count)))))
            (unless pending-file (insert "\n"))))
        (goto-char (point-min))
        (insert (format "%d packages%s\n\n" count
                        (if all " (built-in included)" " installed")))
        (special-mode)
        (goto-char (point-min))))
    (pop-to-buffer "*Packages & Categories*")))



(defun fff-reload-config ()
  "Load init.el and every fff-lisp and fff-modules file again.
Changes take effect without restarting Emacs.  Reloading only adds:
a removed setting, binding or package stays until a restart, and
hooks added as lambdas run once more for each reload."
  (interactive)
  (let ((files (append
                (directory-files
                 (expand-file-name "fff-lisp" user-emacs-directory) t "\\.el\\'")
                (directory-files
                 (expand-file-name "fff-modules" user-emacs-directory) t "\\.el\\'"))))
    (dolist (file files)
      ;; `fff-require' uses `require', which skips a feature already
      ;; loaded: forget the feature so init.el loads the file again.
      (setq features (delq (intern (file-name-base file)) features))
      ;; `defvar-keymap' keeps an existing map: unbind it so the
      ;; reloaded file defines it afresh, with its new bindings.
      (with-temp-buffer
        (insert-file-contents file)
        (while (re-search-forward "^(defvar-keymap[ \t]+\\([^ \t\n()]+\\)" nil t)
          (makunbound (intern (match-string 1)))))))
  (load user-init-file nil 'nomessage)
  ;; init.el removes this advice from `after-init-hook', which does not
  ;; run again.
  (advice-remove 'straight-use-package #'fff--straight-no-clone-args)
  (message "Reloaded %s" (abbreviate-file-name user-init-file)))

(defun fff-keyboard-quit-dwim ()
  "Do-What-I-Mean behaviour for a general `keyboard-quit'.

The generic `keyboard-quit' does not do the expected thing when
the minibuffer is open.  Whereas we want it to close the
minibuffer, even without explicitly focusing it.

The DWIM behaviour of this command is as follows:

- When the region is active, disable it.
- When a minibuffer is open, but not focused, close the minibuffer.
- When the Completions buffer is selected, close it.
- When `evil-mode' is active and not already in normal state, return
  to normal state (so this acts as a universal escape).
- In every other case use the regular `keyboard-quit'."
  (interactive)
  (cond
   ((region-active-p)
    (keyboard-quit))
   ((derived-mode-p  'completion-list-mode)
    (delete-completion-window))
   ((>  ( minibuffer-depth)  0)
    (abort-recursive-edit))
   ((and (bound-and-true-p evil-local-mode)
         (not (evil-normal-state-p)))
    (evil-force-normal-state))
   (t
    (keyboard-quit))))

(defun fff-set-tmr-timer-for-time (time-string)
  "Set a TMR timer for the specified TIME-STRING.
TIME-STRING should be in the format \"hh:mm am/pm\"."
  (interactive "sEnter time (e.g., 4:30 pm): ")
  (let* ((current-time (current-time))
         ;; Split the time from the period (am/pm).
         (components (split-string time-string " "))
         (time-part (car components))
         (meridiem (downcase (cadr components)))
         (parsed-time (parse-time-string time-part))
         (hour (nth 2 parsed-time))

         ;; Convert 12-hour format to 24-hour format if needed.
         (hour (if (and (equal meridiem "pm") (< hour 12))
                   (+ 12 hour)
                 (if (and (equal meridiem "am") (= hour 12))
                     0
                   hour)))
         (now (decode-time current-time))
         (target-time (encode-time (nth 0 parsed-time)  ; seconds
                                   (nth 1 parsed-time)  ; minutes
                                   hour                 ; adjusted hour
                                   (nth 3 now)          ; current day
                                   (nth 4 now)          ; current month
                                   (nth 5 now)          ; current year
                                   (nth 8 now))))       ; current timezone
    ;; Adjust if the target time is already passed for today.
    (when (time-less-p target-time current-time)
      (setq target-time (time-add target-time (days-to-time 1))))
    (let ((seconds-until-target (float-time (time-subtract target-time current-time))))
      (if (> seconds-until-target 0)
          (tmr (number-to-string (/ seconds-until-target 60)))
        (error "The specified time is invalid")))))


(provide 'fff-misc)
;;; fff-misc.el ends here
