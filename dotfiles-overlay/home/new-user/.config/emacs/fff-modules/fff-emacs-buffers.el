;;; fff-emacs-buffers.el --- dired, buffers, tabs, windows -*- lexical-binding: t; -*-

;;; Commentary:

;; Extracted from init.el.  Loaded via `fff-require' in init.el, so an
;; error in this file is reported but does not stop the rest of init.

;;; Code:

;;; Buffer Navigation

(use-package dired
  :ensure nil
  :hook ((dired-mode . auto-revert-mode)
         (dired-mode . dired-omit-mode))
  :init
  (setq dired-listing-switches "-ahl --group-directories-first")
  ;; The mode line says just "Dired", not "Dired by name": show the
  ;; first 0 characters of the ls switches in place of the sort order.
  (setq dired-switches-in-mode-line 0)
  (setq dired-omit-files "^\\.$")
  (setq dired-omit-verbose nil)
  (setq dired-omit-extensions nil)
  (setq dired-recursive-copies 'always)
  (setq dired-recursive-deletes 'always)
  (setq dired-dwim-target t)
  (setq dired-clean-confirm-killing-deleted-buffers nil)
  (setq dired-free-space nil)
  (setq delete-by-moving-to-trash t)
  ;; default suggestions for ! and & shell commands on files
  (setq dired-guess-shell-alist-user
        '(("\\.\\(mp4\\|mkv\\|webm\\|avi\\|mov\\|mp3\\|flac\\|opus\\|m4a\\|ogg\\)\\'" "mpv")
          ("\\.\\(png\\|jpe?g\\|gif\\|webp\\|svg\\)\\'" "feh")
          (".*" "xdg-open")))
  :config
  (add-hook 'dired-mode-hook #'dired-hide-details-mode)
  ;; Project helpers `fff-project-root' / `fff-project-short-path' live in
  ;; fff-lisp/fff-ui.el; the header line for file buffers uses the same pair.
  (defun fff-dired-apply-short-headers (&rest _)
    "Rewrite Dired directory headers to short labels.
Project-relative inside a project, else relative to home with ~/, else
the absolute path as it is: the same three forms as the header line of
file buffers.  Only the display changes: the buffer text keeps the
absolute path that Dired's subdir functions read."
    (when (derived-mode-p 'dired-mode)
      (let ((root (fff-project-root default-directory)))
        (save-excursion
          (goto-char (point-min))
          (let ((inhibit-read-only t))
            ;; Same header pattern Dired uses, so names with colons work.
            (while (re-search-forward "^  \\(/.*\\):$" nil t)
              (let* ((dir (match-string-no-properties 1))
                     (label (or (and root (fff-project-short-path dir root))
                                (abbreviate-file-name dir))))
                (unless (string= label dir)
                  (put-text-property (match-beginning 1) (match-end 0)
                                     'display (concat label ":"))))))))))

  ;; Runs on first read, on revert and after inserting a subdir (i).
  (add-hook 'dired-after-readin-hook #'fff-dired-apply-short-headers)

  (defun fff-dired-header-line-refresh (&rest _)
    "Put the Dired directory in the header line, not in the buffer.
Refresh the header-line path (a Dired buffer can change directory) and
hide the buffer's top directory header, which the header line replaces.
The line is only hidden: Dired still reads the directory from it.
Headers of subdirs inserted with \\[dired-maybe-insert-subdir] stay,
since the header line shows one path only."
    (when (bound-and-true-p fff-header-line-mode)
      (fff-header-line-mode 1)
      (add-to-invisibility-spec 'fff-dired-top-header)
      (save-restriction
        ;; Inserting a subdir runs this hook narrowed to that subdir.
        (widen)
        (save-excursion
          (goto-char (point-min))
          (when (looking-at "^  /.*:\n")
            (let ((inhibit-read-only t))
              (put-text-property (match-beginning 0) (match-end 0)
                                 'invisible 'fff-dired-top-header)))))))
  ;; After `fff-dired-apply-short-headers' (depth 90).
  (add-hook 'dired-after-readin-hook #'fff-dired-header-line-refresh 90))

(use-package dired-subtree
  :straight t
  :after dired
  :bind
  ( :map dired-mode-map
    ("<tab>" . dired-subtree-toggle)
    ("TAB" . dired-subtree-toggle)
    ("<backtab>" . dired-subtree-remove)
    ("S-TAB" . dired-subtree-remove))
  :config
  (setq dired-subtree-use-backgrounds nil))

;; TODO: use dired-rainbow. attempt to color binary files, or use for something else

;; Loaded by the first Ibuffer command.
(use-package ibuffer  :ensure nil
  :defer t
  :config
  ;; No header bar when a filter is active (as in the project Ibuffer); the
  ;; active filters are listed in the modeline instead.
  (setq ibuffer-use-header-line nil)
  (setq ibuffer-formats
        '((mark modified read-only " "
                (name 35 35 :left :elide)
                " "
                (size 9 -1 :right)
                " "
                (mode 16 16 :left :elide)
                " " filename-and-process)
          (mark " "
                (name 16 -1)
                " " filename))))

(use-package tab-bar :ensure nil
  :init
  ;; Tabs work, but the bar is never drawn: switch with C-c b (like
  ;; C-x b) or C-<tab> / C-S-<tab> (wrap around; a terminal cannot send
  ;; these).  C-c n makes a tab and C-c w closes one.  The C-c tab
  ;; keys, also under SPC c, are in `fff-c-map' (fff-emacs-evil.el).
  ;; The mode stays on for its C-<tab> bindings.
  (setq tab-bar-show nil)
  (tab-bar-mode 1)
  ;; The first tab of each frame is "Main"; new tabs ask for a name
  ;; (fff-tab-bar-new-tab), so names never follow the buffer shown.
  (add-hook 'emacs-startup-hook #'fff-tab-bar-name-first-tab)
  (add-hook 'after-make-frame-functions #'fff-tab-bar-name-first-tab)
  :custom
  (tab-bar-new-tab-to 'rightmost)
  (tab-bar-new-tab-choice 'empty-buffer))

;; For M-x fff-reopen-closed-file.
(fff-configure
  (add-hook 'kill-buffer-hook #'fff-closed-files-record))

;;; Windows / Frames

(use-package windsize :straight t :defer t)

(use-package winner :ensure nil :defer t
  ;; No keys: use M-x winner-undo and winner-redo.  Must be set before
  ;; winner loads, which is when it builds its keymap.
  :init
  (setq winner-dont-bind-my-keys t)
  (winner-mode +1))

;;; Home page

;; The first buffer of `emacs' and `emacsclient -c' is the home page, a
;; list of what I am working on (fff-lisp/fff-home.el).  The cursor only
;; moves from item to item: n and p, C-n and C-p, and j and k in evil's
;; normal state, where n, p, C-n and C-p would be evil's own commands.
;; RET opens the item under the cursor.
(setq initial-buffer-choice #'fff-home-initial-buffer)

;; The items, in the page's order.  M-x fff-home-add and M-x
;; fff-home-remove rewrite this form, here and in the dotfiles repository.
(setq fff-home-items
      '((file "~/d/projects/tgtg-development-project/")
        (file "~/d/projects/dotfiles/")
        (file "~/d/notes/life/")
        (file "~/d/books/ultralearning.pdf")
        (devdocs "rust-book" "The Rust Programming Language")
        (devdocs "rust-by-example" "Rust by Example")
        (command "fff-switch-or-create-claude" "Claude")
        (command "bookmark-jump" "Bookmarks")
        (mail "tag:inbox and tag:unread" "Email")
        (file "~/.config/emacs/fff-notes/HELP.md" "Help")))
;; The Bookmarks item asks for a bookmark and goes to it.
(defvar bookmark-alist)
(defvar bookmark-watch-bookmark-file)
(declare-function bookmark-maybe-load-default-file "bookmark")

(defun fff-bookmarks-note ()
  "Return how many bookmarks there are, for the home page."
  (require 'bookmark)
  ;; Another Emacs may have saved the file since: showing the page must not
  ;; ask whether to read it again.  Opening the item does.
  (let ((bookmark-watch-bookmark-file nil))
    (bookmark-maybe-load-default-file))
  (format "%d saved" (length bookmark-alist)))


  (add-to-list 'fff-home-command-notes '("bookmark-jump" . fff-bookmarks-note))
(with-eval-after-load 'fff-home
  (define-key fff-home-mode-map (kbd "n") #'fff-home-next)
  (define-key fff-home-mode-map (kbd "p") #'fff-home-previous)
  (define-key fff-home-mode-map (kbd "C-n") #'fff-home-next)
  (define-key fff-home-mode-map (kbd "C-p") #'fff-home-previous)
  (define-key fff-home-mode-map (kbd "RET") #'fff-home-open)
  (with-eval-after-load 'evil
    (evil-define-key 'normal fff-home-mode-map
      (kbd "j") #'fff-home-next
      (kbd "k") #'fff-home-previous
      (kbd "n") #'fff-home-next
      (kbd "p") #'fff-home-previous
      (kbd "C-n") #'fff-home-next
      (kbd "C-p") #'fff-home-previous
      (kbd "RET") #'fff-home-open)))

(provide 'fff-emacs-buffers)
