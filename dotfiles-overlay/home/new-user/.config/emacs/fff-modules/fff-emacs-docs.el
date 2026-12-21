;;; fff-emacs-docs.el --- help, info and documentation lookup -*- lexical-binding: t; -*-

;;; Commentary:

;; Extracted from init.el.  Loaded via `fff-require' in init.el, so an
;; error in this file is reported but does not stop the rest of init.

;;; Code:

;;; Docs / Lookup

(use-package help :ensure nil
  :custom
  (help-window-select t)   ; Focus the help window immediately
  :hook
  (help-fns-describe-function-functions . shortdoc-help-fns-examples-function))

(use-package apropos :ensure nil :defer t
  :custom
  ;; By default `apropos-documentation' (and `apropos-value') only search
  ;; what is preloaded in Emacs itself, never package code: C-u M-x
  ;; apropos-documentation RET epub finds nov-mode, plain M-x doesn't.
  ;; Always search everything; it costs a little speed.
  (apropos-do-all t))

(use-package info :ensure nil :defer t
  :init
  (add-hook 'Info-mode-hook (lambda ()
                              (define-key Info-mode-map  (kbd "M-n") #'Info-search-next)
                              (define-key Info-mode-map (kbd "M-p") #'fff-Info-search-previous))))

(use-package devdocs :straight t :defer t
  :init
  (add-hook 'devdocs-mode-hook (lambda () (visual-line-mode +1)))
  :config
  ;; evil-collection binds ]] / [[ to the next/previous page, but not the
  ;; C-j / C-k pair it gives Info for the same motion; add them.  With
  ;; `rustbooks' documents the pages are in reading order.
  ;;
  ;; gt goes to the book's first page, as evil-collection's gt goes to
  ;; an Info manual's Top node.  In devdocs buffers this replaces evil's
  ;; gt (next tab), as it does in Info.
  (with-eval-after-load 'evil
    (evil-define-key 'normal devdocs-mode-map
      (kbd "C-j") #'devdocs-next-page
      (kbd "C-k") #'devdocs-previous-page
      (kbd "gt") #'devdocs-first-page)))

(provide 'fff-emacs-docs)
