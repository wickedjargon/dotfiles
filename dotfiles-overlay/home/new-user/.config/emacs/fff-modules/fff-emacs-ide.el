;;; fff-emacs-ide.el --- diagnostics, LSP, code navigation, editing aids -*- lexical-binding: t; -*-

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

;; rust-ts-mode adds its own Flymake backend (clippy-driver).  Eglot
;; replaces it with rust-analyzer's diagnostics as soon as it connects;
;; a clippy run still in flight then reports to a Flymake that has
;; forgotten it: "Can't find state for rust-ts-flymake".  So it never
;; starts here.
(add-hook 'rust-ts-mode-hook
          (lambda ()
            (remove-hook 'flymake-diagnostic-functions #'rust-ts-flymake t)))

(use-package eglot
  :ensure nil
  :hook ((rust-ts-mode
          c-ts-mode c++-ts-mode
          c-mode c++-mode
          csharp-mode
          typescript-ts-mode tsx-ts-mode
          js-ts-mode js-mode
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
tree-sitter grammar: `emsync install` reads this list
and installs the missing ones.")

(use-package treesit-auto :straight t
  :defer t
  :init
  (fff-load-on-first-file 'treesit-auto)
  :config
  (treesit-auto-add-to-auto-mode-alist fff-treesit-langs)
  (global-treesit-auto-mode t))

(add-hook 'emacs-startup-hook
          (lambda ()
            (when-let* ((missing (seq-remove #'treesit-language-available-p
                                             fff-treesit-langs)))
              (display-warning
               'fff
               (format "tree-sitter grammar(s) not installed: %s\nInstall them with:\n  emsync install"
                       (mapconcat #'symbol-name missing " "))))))

(use-package editorconfig
  :ensure nil
  :defer t
  :hook (fff-first-file . editorconfig-mode))

;;; Code Navigation

(use-package imenu
  :ensure nil
  :defer t
  :init
  (setq imenu-auto-rescan t))

;; jump to definition without ctags in many supported languages
;; Loaded by the first jump: `dumb-jump-xref-activate' is autoloaded.
(use-package dumb-jump :straight t
  :defer t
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

(provide 'fff-emacs-ide)
