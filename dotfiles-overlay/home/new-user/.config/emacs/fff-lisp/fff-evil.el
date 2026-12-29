;;; fff-evil.el --- Helpers for evil-mode workflows -*- lexical-binding: t; -*-

;;; Commentary:

;; Personal commands, split out of the old fff-functions.el.

;;; Code:

;;;; Evil Integration

(defun fff-evil-regex-search ()
  (interactive)
  (progn
    (evil-normal-state)
    (evil-ex "%s/")))

(defun fff-evil-paste-and-indent-after ()
  (interactive)
  (evil-with-undo
    (progn
      (evil-paste-after 1)
      (evil-indent (evil-get-marker ?\[) (evil-get-marker ?\])))))

(defun fff-evil-paste-and-indent-before ()
  (interactive)
  (evil-with-undo
    (progn
      (evil-paste-before 1)
      (evil-indent (evil-get-marker ?\[) (evil-get-marker ?\])))))

(defun fff-user-is-in-evil-normal-state ()
  "Check if the user is in Evil's normal state."
  (eq evil-state 'normal))

(defun fff-move-cursor-to-next-line ()
  "Move the cursor to the beginning of the next line, creating a new line if necessary."
  (goto-char (line-beginning-position 2))
  (unless (= (point) (point-max))
    (newline)))

(defun fff-evil-regex-search-forward ()
  "Force a regex search using Evil's search engine, ignoring the global literal setting."
  (interactive)
  ;; We locally let-bind the variable to t (true) just for this command
  (let ((evil-regexp-search t))
    (call-interactively 'evil-search-forward)))

(defun fff-evil-regex-search-backwards ()
  "Force a regex search using Evil's search engine, ignoring the global literal setting."
  (interactive)
  ;; We locally let-bind the variable to t (true) just for this command
  (let ((evil-regexp-search t))
    (call-interactively 'evil-search-backward)))

(defun fff-toggle-evil-regexp-search ()
  "Toggle the value of evil-regexp-search and message the new state."
  (interactive)
  (setq evil-regexp-search (not evil-regexp-search))
  (message "evil-regexp-search is now %s" (if evil-regexp-search "enabled" "disabled")))

;;;; Sections

;; C-j and C-k go to the next and the previous section, in every mode:
;; evil-collection binds them so in the modes that have sections of
;; their own (Info nodes, Magit sections, compilation errors...), and
;; these two are for all the others.  A section is an entry of the
;; buffer's imenu index: a function, a type, a heading.  A buffer with
;; no index moves by paragraphs.  They are bound in fff-emacs-evil.el.

(defvar imenu--index-alist)
(declare-function imenu--make-index-alist "imenu" (&optional noerror))

(defvar-local fff-section--positions nil
  "The starts of this buffer's sections, as (TICK . POSITIONS).
TICK is the buffer's `buffer-chars-modified-tick' when they were found.")

(defun fff-section--positions ()
  "Return the starts of the lines that imenu has an entry on, in order.
The index is made again only after the buffer's text has changed."
  (let ((tick (buffer-chars-modified-tick)))
    (unless (eql (car fff-section--positions) tick)
      (require 'imenu)
      (let ((positions '()))
        (named-let walk ((items (ignore-errors
                                  (setq imenu--index-alist nil)
                                  (imenu--make-index-alist t))))
          (dolist (item items)
            (let* ((place (cdr-safe item))
                   ;; (NAME POSITION FUNCTION ARGUMENT...) is an entry too.
                   (place (if (and (consp place)
                                   (or (integer-or-marker-p (car place))
                                       (overlayp (car place))))
                              (car place)
                            place))
                   (position (cond ((overlayp place) (overlay-start place))
                                   ((markerp place) (marker-position place))
                                   ((integerp place) place))))
              (cond ((consp place) (walk place))
                    ;; Not imenu's own *Rescan* entry, which is at -99.
                    ((and position (<= (point-min) position (point-max)))
                     (push (save-excursion (goto-char position) (pos-bol))
                           positions))))))
        (setq fff-section--positions
              (cons tick (sort (delete-dups positions) #'<)))))
    (cdr fff-section--positions)))

(defun fff-next-section (&optional count)
  "Go to the next section, or COUNT sections on.
A section is an entry of the buffer's imenu index: a function, a type, a
heading.  In a buffer with no index, go to the next paragraph."
  (interactive "p")
  (let ((count (or count 1))
        (positions (fff-section--positions)))
    (cond ((< count 0) (fff-previous-section (- count)))
          ((null positions) (forward-paragraph count))
          (t (dotimes (_ count)
               (let ((line (pos-bol)))
                 (goto-char (or (seq-find (lambda (position) (> position line))
                                          positions)
                                (user-error "No next section")))
                 (back-to-indentation)))))))

(defun fff-previous-section (&optional count)
  "Go to the previous section, or COUNT sections back.
See `fff-next-section'."
  (interactive "p")
  (let ((count (or count 1))
        (positions (reverse (fff-section--positions))))
    (cond ((< count 0) (fff-next-section (- count)))
          ((null positions) (backward-paragraph count))
          (t (dotimes (_ count)
               (let ((line (pos-bol)))
                 (goto-char (or (seq-find (lambda (position) (< position line))
                                          positions)
                                (user-error "No previous section")))
                 (back-to-indentation)))))))

(provide 'fff-evil)
;;; fff-evil.el ends here
