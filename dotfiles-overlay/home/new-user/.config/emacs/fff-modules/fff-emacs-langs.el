;;; fff-emacs-langs.el --- programming language modes -*- lexical-binding: t; -*-

;;; Commentary:

;; Extracted from init.el.  Loaded via `fff-require' in init.el, so an
;; error in this file is reported but does not stop the rest of init.

;;; Code:

;;; Web Dev Related Packages

(use-package web-mode
  :straight t
  :mode (("\\.html?\\'" . web-mode)
         ("\\.jinja\\'" . web-mode)
         ("\\.hugo\\'" . web-mode))
  :hook (web-mode . (lambda () (electric-pair-local-mode -1)))
  :config
  (setq web-mode-engines-alist
        '(("django" . "\\.html\\'")
          ("go" . "\\.hugo\\'")))
  (setq web-mode-enable-auto-pairing t)
  (setq web-mode-enable-auto-closing t))

(use-package typescript-mode :straight t :defer t)

(use-package svelte-mode :straight t :mode "\\.svelte\\'")

;; live-reload preview server for HTML
(use-package simple-httpd :straight t :defer t)

(use-package impatient-mode :straight t :defer t
  :init
  (defun fff-imp-open-preview ()
    "Open current buffer in impatient-mode live preview."
    (interactive)
    (browse-url
     (format "http://localhost:8080/imp/live/%s"
             (buffer-name)))))

(use-package emmet-mode
  :straight t
  :defer t
  :hook ((web-mode . emmet-mode)
         (sgml-mode . emmet-mode)
         (html-mode . emmet-mode))
  :config
  (setq emmet-expand-jsx-className? t)
  (define-key emmet-mode-keymap (kbd "C-j") #'emmet-expand-line))

;; export a code file to html
(use-package htmlize :straight t :defer t)

;;; Other Language Support Packages

(use-package go-mode :straight t :defer t)

(use-package asm-mode
  :ensure nil
  :mode ("\\.s\\'" "\\.asm\\'")
  :hook (asm-mode . fff-no-indent-asm)
  :config
  (defun fff-no-indent-asm ()
    ;; 1. Your existing settings (keep these to stop TAB/RET indentation)
    (setq-local indent-line-function #'ignore)
    (setq-local indent-region-function #'ignore)
    (setq-local electric-indent-inhibit t)
    (electric-indent-local-mode -1)

    ;; 2. THE FIX: Stop ':' from triggering asm-colon logic
    (local-set-key (kbd ":") #'self-insert-command)
    (local-set-key (kbd ";") #'self-insert-command)))

(use-package rust-mode :straight t :defer t)

(use-package csharp-mode :ensure nil :defer t
  :hook (csharp-mode . (lambda ()
                         (setq imenu-create-index-function
                               (lambda ()
                                 (let ((imenu-generic-expression
                                        '(("Variables" "^\\s-*[a-zA-Z0-9._ ]* \\([a-zA-Z0-9_]*\\)\\( = \\sw*\\|\\s-*\\);$" 1)
                                          ("Functions" "^\\s-*[^/]* \\([a-zA-Z0-9_]+\\)(.*)\\(\\s-*.*\n\\|\\ *\\)\\s-*{" 1)
                                          ("Classes" "^\\s-*\\(.*\\)class +\\([a-zA-Z0-9_]+\\)" 2)
                                          ("Namespaces" "^namespace +\\([a-z0-9_]*\\)" 1))))
                                   (imenu--generic-function imenu-generic-expression)))))))

(use-package pyvenv :straight t :defer t)

(provide 'fff-emacs-langs)
