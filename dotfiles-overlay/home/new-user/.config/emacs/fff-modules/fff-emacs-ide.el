;;; fff-emacs-ide.el --- diagnostics, LSP, code navigation, editing aids, debugging -*- lexical-binding: t; -*-

;;; Commentary:

;; Extracted from init.el.  Loaded via `fff-require' in init.el, so an
;; error in this file is reported but does not stop the rest of init.

;;; Code:

;;; Diagnostics / LSP

(use-package flymake
  :ensure nil
  :defer t
  ;; run this in all programming modes except emacs lisp mode
  :hook (prog-mode . (lambda ()
                       (unless (derived-mode-p 'emacs-lisp-mode)
                         (flymake-mode +1)))))

(use-package eglot
  :ensure nil
  :hook ((rust-ts-mode
          svelte-mode
          c-ts-mode c++-ts-mode
          c-mode
          csharp-mode
          typescript-ts-mode tsx-ts-mode
          js-ts-mode javascript-mode
          python-mode python-ts-mode
          d-mode
          go-ts-mode
          java-mode java-ts-mode) . eglot-ensure)
  :init
  (setq eglot-ignored-server-capabilities
        '(:inlayHintProvider
          :documentHighlightProvider))
  :config
  (add-to-list 'eglot-server-programs
               '(csharp-mode . ("csharp-ls"))))

(defvar fff-treesit-langs '(rust go gomod typescript tsx)
  "Languages whose files open in their built-in -ts-mode.
No classic major mode is installed for these, so they need their
tree-sitter grammar: scripts/emacs-sync-packages.sh reads this list
and installs the missing ones.")

(use-package treesit-auto :straight t
  :after emacs
  :config
  (treesit-auto-add-to-auto-mode-alist fff-treesit-langs)
  (global-treesit-auto-mode t)
  (add-hook 'emacs-startup-hook
            (lambda ()
              (when-let* ((missing (seq-remove #'treesit-language-available-p
                                               fff-treesit-langs)))
                (display-warning
                 'fff
                 (format "tree-sitter grammar(s) not installed: %s\nInstall them with:\n  ~/d/projects/dotfiles/scripts/emacs-sync-packages.sh"
                         (mapconcat #'symbol-name missing " ")))))))

(use-package editorconfig
  :ensure nil
  :config
  (editorconfig-mode 1))

;;; Code Navigation

(use-package imenu
  :ensure nil
  :init
  (setq imenu-auto-rescan t))

(use-package flimenu :straight t :defer t
  :init
  ;; load on first imenu use (e.g. `SPC i m' consult-imenu)
  (with-eval-after-load 'imenu
    (require 'flimenu)
    (flimenu-global-mode)))

;; jump to definition without ctags in many supported languages
(use-package dumb-jump :straight t
  :init
  (setq dumb-jump-force-searcher 'rg)
  (setq dumb-jump-prefer-searcher 'rg)
  (add-hook 'xref-backend-functions #'dumb-jump-xref-activate)
  ;; Disable aggressive mode to prevent overly broad searches
  (setq dumb-jump-aggressive nil)
  :config
  (setq dumb-jump-selector 'vertico)

  ;; Custom function to limit search scope when not in a project
  (defun fff-dumb-jump-get-project-root (orig-fun &rest args)
    "Wrapper around dumb-jump project detection.
If not in a project, return the directory containing the current file
to limit the search scope to just that directory."
    (or (when-let ((proj (project-current nil)))
          (project-root proj))
        ;; If no project found, use the file's directory
        (file-name-directory (or buffer-file-name default-directory))))

  ;; Apply advice to dumb-jump's project detection
  (advice-add 'dumb-jump-get-project-root :around #'fff-dumb-jump-get-project-root))

;;; Editing Aids

(use-package expand-region :straight t :defer t)

(use-package edit-indirect :straight t :defer t)

(use-package aggressive-indent
  :straight t
  :hook
  ((emacs-lisp-mode lisp-mode lisp-interaction-mode) . aggressive-indent-mode))

;; sets indentation variables
(use-package dtrt-indent :straight t :defer t
  :hook (prog-mode . dtrt-indent-mode)
  :config
  ;; run `dtrt-indent-try-set-offset` whenever running a function that changes the indentation
  (dolist (fn '(eglot-format-buffer
                eglot-format-region
                indent-region
                tabify
                untabify))
    (advice-add fn :after (lambda (&rest _args)
                            (when (called-interactively-p 'any)
                              (dtrt-indent-try-set-offset))))))

;;; Debugging

(use-package realgud :straight t :defer t)

(provide 'fff-emacs-ide)
