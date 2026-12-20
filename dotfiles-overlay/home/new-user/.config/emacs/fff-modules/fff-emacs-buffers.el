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
  (defun fff--dired-project-root (dir)
    "Return Git root for DIR if present, else `project.el` root."
    (let ((start (expand-file-name dir)))
      (or (when-let* ((git-dir (locate-dominating-file start ".git")))
            (expand-file-name git-dir))
          (when-let* ((proj (project-current nil start)))
            (expand-file-name (project-root proj))))))

  (defun fff--dired-short-header (dir root)
    "Return `notes` for ROOT or `notes/sub` for a subdir under ROOT."
    (let* ((d (file-name-as-directory (expand-file-name dir)))
           (r (file-name-as-directory (expand-file-name root)))
           (base (file-name-nondirectory (directory-file-name r))))
      (when (string-prefix-p r d)
        (if (string= d r)
            base
          (concat base "/" (directory-file-name (file-relative-name d r)))))))

  (defun fff-dired-apply-short-headers (&rest _)
    "Rewrite Dired directory headers to project-relative labels.
Only the display changes: the buffer text keeps the absolute path that
Dired's subdir functions read."
    (when (derived-mode-p 'dired-mode)
      (when-let* ((root (fff--dired-project-root default-directory)))
        (save-excursion
          (goto-char (point-min))
          (let ((inhibit-read-only t))
            ;; Same header pattern Dired uses, so names with colons work.
            (while (re-search-forward "^  \\(/.*\\):$" nil t)
              (when-let* ((label (fff--dired-short-header (match-string 1) root)))
                (put-text-property (match-beginning 1) (match-end 0)
                                   'display (concat label ":")))))))))

  ;; Runs on first read, on revert and after inserting a subdir (i).
  (add-hook 'dired-after-readin-hook #'fff-dired-apply-short-headers))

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

(use-package casual :straight t :defer t)

(use-package ibuffer  :ensure nil
  :config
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
  ;; C-x b), C-c h/l (stop at the ends) or C-<tab> (wraps around).  The
  ;; mode stays on for its C-<tab> bindings.
  (setq tab-bar-show nil)
  (tab-bar-mode 1)
  ;; The first tab of each frame is "Main"; new tabs ask for a name
  ;; (fff-tab-bar-new-tab), so names never follow the buffer shown.
  (add-hook 'emacs-startup-hook #'fff-tab-bar-name-first-tab)
  (add-hook 'after-make-frame-functions #'fff-tab-bar-name-first-tab)
  :custom
  (tab-bar-new-tab-to 'rightmost)
  (tab-bar-new-tab-choice 'empty-buffer)
  :bind
  (("C-c w" . tab-bar-close-tab)
   ("C-c n" . fff-tab-bar-new-tab)
   ("C-c r" . tab-bar-rename-tab)
   ("C-c b" . tab-switch)
   ("C-c h" . fff-tab-bar-left)
   ("C-c l" . fff-tab-bar-right)))

(use-package popper
  :straight t
  :init
  (setq popper-display-control nil)
  (setq popper-reference-buffers
        '("\\*Messages\\*"
          "Output\\*$"
          "\\*Async Shell Command\\*"
          "^\\*Flymake diagnostics"
          help-mode
          compilation-mode))
  :config
  (popper-mode +1))

;;; Windows / Frames

(use-package windsize :straight t :defer t)

;; TODO: consider removing switch-window.  Nothing binds or calls it;
;; find out why it was added first.
(use-package switch-window :straight t :defer t)

(use-package winner :ensure nil :defer t
  :init (winner-mode +1))

(provide 'fff-emacs-buffers)
