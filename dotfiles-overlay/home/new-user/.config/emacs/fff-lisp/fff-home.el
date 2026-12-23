;;; fff-home.el --- A list of what I am working on, shown at startup -*- lexical-binding: t; -*-

;;; Commentary:

;; The home page: the buffer *home*, a plain list of the things I am
;; working on now, one per line, in the middle of the window, with the
;; time Emacs took to start under it.  It is the
;; first buffer of `emacs' and of `emacsclient -c' when no file is given
;; (see `fff-home-initial-buffer').
;;
;; The items are kept in `fff-home-file', a small file of Lisp data that
;; can be edited by hand:
;;
;;   ((file "~/d/notes/life/")
;;    (devdocs "rust-by-example" "Rust by Example")
;;    (file "~/d/books/ultralearning.pdf"))
;;
;; Each item is (TYPE TARGET) or (TYPE TARGET LABEL).  TYPE is `file'
;; (TARGET is a file or directory name) or `devdocs' (TARGET is the slug
;; of an installed devdocs document, the name of its directory in
;; `devdocs-data-dir').  LABEL is the line shown.  A file needs none: it
;; is shown as the header line shows a path, from its project's root
;; (notes › life) or else from the home directory (~ › d › projects).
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
(require 'fff-ui)                       ; `fff-project-root' and the like

(defvar devdocs--stack)
(declare-function devdocs--doc-metadata "devdocs")
(declare-function devdocs-goto-page "devdocs")

(defvar fff-home-file
  (expand-file-name "fff-data/home.eld" user-emacs-directory)
  "File that holds the home page's items.
It is in fff-data, the directory in the Emacs directory for the files
my own libraries write.  Git ignores that directory.")

(defconst fff-home-buffer-name "*home*"
  "Name of the home page's buffer.")

(defconst fff-home--file-header "\
;;; -*- lisp-data -*-
;; Items of the Emacs home page, one per line: (TYPE TARGET) or
;; (TYPE TARGET LABEL).
;;   (file \"~/some/file-or-directory\")
;;   (devdocs \"slug-of-an-installed-devdocs-document\" \"Its Name\")
;; A file with no LABEL is shown by its path.
;; Edit this by hand, or use M-x fff-home-add and M-x fff-home-remove.
"
  "Comment written at the top of `fff-home-file'.")

;;;; Items

(defun fff-home--check (items)
  "Signal an error unless ITEMS is a list of well-formed items."
  (unless (and (listp items)
               (seq-every-p
                (lambda (item)
                  (pcase item
                    ((or `(,(or 'file 'devdocs) ,(pred stringp))
                         `(,(or 'file 'devdocs) ,(pred stringp)
                           ,(pred stringp)))
                     t)))
                items))
    (error "Each item must be (file|devdocs \"TARGET\" [\"LABEL\"])"))
  items)

(defun fff-home-items ()
  "Return the items in `fff-home-file'; nil if there is no such file."
  (when (file-readable-p fff-home-file)
    (with-temp-buffer
      (insert-file-contents fff-home-file)
      (fff-home--check (read (current-buffer))))))

(defun fff-home--save (items)
  "Write ITEMS to `fff-home-file', one per line, and redraw the page."
  (fff-home--check items)
  (make-directory (file-name-directory (expand-file-name fff-home-file)) t)
  (with-temp-file fff-home-file
    (insert fff-home--file-header "(")
    (let ((print-escape-newlines t)
          (first t))
      (dolist (item items)
        (insert (if first "" "\n ") (prin1-to-string item))
        (setq first nil)))
    (insert ")\n"))
  (when (get-buffer fff-home-buffer-name)
    (fff-home-buffer)))

(defun fff-home--path-label (name)
  "Return the file or directory NAME as the header line shows a path.
From the root of its project, or else abbreviated (~/...), with the
parts joined by \" › \".  Only the separator is the header line's: the
text is plain, with no faces."
  (let* ((name (directory-file-name (expand-file-name name)))
         (root (fff-project-root (if (file-directory-p name)
                                     name
                                   (file-name-directory name))))
         (path (or (and root (fff-project-short-path name root))
                   (abbreviate-file-name name)))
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

;;;; The page

(defvar-local fff-home--top-space nil
  "Overlay whose blank lines put the list in the middle of the window.")

(defvar-local fff-home--footer nil
  "Overlay that shows the startup time under the list.")

(defun fff-home--footer-text ()
  "Return the line under the list: the time Emacs took to start.
Nil before Emacs has finished loading its init file."
  (and after-init-time
       (format "Emacs launched in %s seconds" (emacs-init-time "%.2f"))))

(defun fff-home--center (&rest _)
  "Put the list in the middle of its window, both ways.
Sideways, every line starts half the longest line's width left of the
window's center.  Downwards, blank lines that are not buffer text (the
cursor cannot go there) fill the top of the window.

The startup time goes one blank line under the list, starting where
the items start, in the comment face.  It is not buffer text either."
  (when-let* ((buffer (get-buffer fff-home-buffer-name))
              (window (get-buffer-window buffer)))
    (with-current-buffer buffer
      (let ((lines (count-lines (point-min) (point-max)))
            (width 0))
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
        (overlay-put fff-home--top-space 'before-string
                     (make-string (max 0 (/ (- (window-body-height window)
                                               lines)
                                            2))
                                  ?\n))
        (unless (overlayp fff-home--footer)
          (setq fff-home--footer (make-overlay 1 1)))
        (move-overlay fff-home--footer (point-max) (point-max))
        (overlay-put
         fff-home--footer 'after-string
         (when-let* ((text (fff-home--footer-text)))
           (propertize (concat "\n\n" text)
                       'face 'font-lock-comment-face
                       ;; The items' own prefix: the same left edge.
                       'line-prefix line-prefix)))))))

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
  (add-hook 'window-buffer-change-functions #'fff-home--center nil t)
  (add-hook 'window-size-change-functions #'fff-home--center nil t))

(defun fff-home-buffer ()
  "Return the home page's buffer, drawn afresh from `fff-home-file'."
  (let ((buffer (get-buffer-create fff-home-buffer-name)))
    (with-current-buffer buffer
      (unless (derived-mode-p 'fff-home-mode)
        (fff-home-mode))
      (let ((inhibit-read-only t)
            (line (line-number-at-pos))
            (items (condition-case err
                       (fff-home-items)
                     (error
                      (message "%s: %s" fff-home-file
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
      (fff-home--center))
    buffer))

(defun fff-home ()
  "Show the home page, the list of what I am working on."
  (interactive)
  (switch-to-buffer (fff-home-buffer)))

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
  "Open ITEM: visit the file, or show the devdocs document's first page."
  (pcase item
    (`(file ,name . ,_) (find-file name))
    (`(devdocs ,slug . ,_)
     (require 'devdocs)
     (pop-to-buffer-same-window
      (devdocs-goto-page (devdocs--doc-metadata slug) 0)))))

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
