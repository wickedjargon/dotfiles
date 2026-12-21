;;; fff-emacs-writing.el --- org, markdown and writing aids -*- lexical-binding: t; -*-

;;; Commentary:

;; Extracted from init.el.  Loaded via `fff-require' in init.el, so an
;; error in this file is reported but does not stop the rest of init.

;;; Code:

;;; Org Packages

(use-package ob-racket
  :straight (ob-racket
	         :type git :host github :repo "hasu/emacs-ob-racket"
	         :files ("*.el" "*.rkt"))
  :after org
  :config
  (add-hook 'ob-racket-pre-runtime-library-load-hook
	        #'ob-racket-raco-make-runtime-library))

(use-package org :ensure nil :defer t
  :hook (org-mode . visual-line-mode)
  :init
  (setq org-babel-default-header-args:python
        '((:results . "output")))
  (setq org-babel-lisp-eval-fn "sly-eval")
  (setq org-confirm-babel-evaluate nil)
  (setq org-startup-with-inline-images t)
  (setq org-babel-lisp-eval-command "sbcl --script")
  (setq org-edit-src-content-indentation 0)
  (setq org-startup-folded t)
  :config
  (org-babel-do-load-languages
   'org-babel-load-languages
   '((python . t)
     (haskell . t)
     (lisp . t)
     (racket . t)
     (ruby . t)
     (C . t)
     (js . t))))

(use-package org-download :straight t :defer t
  :hook (dired-mode . org-download-enable))

;;; Markdown

(use-package markdown-mode
  :straight (:host github :repo "jrblevin/markdown-mode")
  :hook (markdown-mode . visual-line-mode)
  :bind (:map markdown-mode-map
         ;; md-mode's keys.  C-c C-c replaces markdown-mode's prefix for
         ;; compile, preview and export.
         ("M-RET" . fff-markdown-insert-dwim)
         ("C-c C-c" . fff-markdown-dwim))
  :config
  (add-to-list 'markdown-code-lang-modes '("html" . web-mode)))

;; generate markdown toc
(use-package markdown-toc :straight t :defer t)

(use-package gh-md :straight t :defer t)

;;; Writing Aids

(use-package mw-thesaurus :straight t :defer t)

(use-package denote
  :straight t
  :init
  (setq denote-directory (expand-file-name "~/d/notes/life/daily/"))
  (setq denote-file-type 'markdown-yaml)
  (setq denote-save-buffers nil)
  (setq denote-date-prompt-use-org-read-date t)
  :config
  (denote-rename-buffer-mode 1))

(provide 'fff-emacs-writing)
