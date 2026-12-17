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
  (add-hook 'dired-mode-hook #'dired-hide-details-mode))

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
  (tab-bar-mode -1) ;; Off by default
  :custom
  (tab-bar-new-tab-to 'rightmost)
  (tab-bar-new-tab-choice 'empty-buffer)
  :bind
  (("C-c w" . my-tab-bar-close-tab)
   ("C-c n" . fff-tab-bar-new-tab)
   ("C-c r" . tab-bar-rename-tab)
   ("C-c h" . tab-bar-switch-to-prev-tab)
   ("C-c l" . tab-bar-switch-to-next-tab))
  :config
  (defun my-tab-bar-close-tab ()
    "Close the current tab. Disable tab-bar-mode if there's only one left."
    (interactive)
    (tab-bar-close-tab)
    (when (= (length (tab-bar-tabs)) 1)
      (tab-bar-mode -1))))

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

(use-package switch-window :straight t :defer t)

(use-package winner :ensure nil :defer t
  :init (winner-mode +1))

(provide 'fff-emacs-buffers)
