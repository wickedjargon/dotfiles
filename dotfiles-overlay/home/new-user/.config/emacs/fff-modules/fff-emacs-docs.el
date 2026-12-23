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

;; Run the code examples of a Rust book from its devdocs page.  Select
;; an example, then either
;;   M-x quickrun-region       compile and run it as it is, or
;;   M-x edit-indirect-region  open it in a Rust buffer; change it there
;;                             and run the buffer with M-x quickrun.
;; Only whole programs (with a `fn main', no crates) compile.

;; quickrun picks the language from the file name or the major mode; a
;; devdocs buffer has neither, and it would ask.  Name the language
;; while the buffer shows a Rust document.  The one *devdocs* buffer is
;; reused for every document, so this is set at each page, not in
;; `devdocs-mode-hook'.
(defun fff-devdocs-rust-p (buffer)
  "Non-nil if BUFFER shows a page of a Rust devdocs document."
  (and (buffer-live-p buffer)
       (provided-mode-derived-p (buffer-local-value 'major-mode buffer)
                                'devdocs-mode)
       (string-prefix-p
        "rust" (or (car (buffer-local-value 'devdocs-current-docs buffer))
                   ""))))

(defun fff-devdocs-set-quickrun-language (buffer)
  "Tell quickrun that the code in the devdocs BUFFER is Rust, or forget it.
Return BUFFER: this is advice on the return value of `devdocs--render'."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (if (fff-devdocs-rust-p buffer)
          (setq-local quickrun-option-cmdkey "rust")
        (kill-local-variable 'quickrun-option-cmdkey))))
  buffer)

(with-eval-after-load 'devdocs
  (advice-add 'devdocs--render :filter-return
              #'fff-devdocs-set-quickrun-language))

;; The buffer from `edit-indirect-region' has no file name, so the
;; default (`normal-mode') leaves it in Fundamental mode.
(defun fff-edit-indirect-guess-mode (parent beg end)
  "Use Rust mode for code taken from a Rust devdocs document.
Anything else goes to the default, with PARENT, BEG and END."
  (if (fff-devdocs-rust-p parent)
      (rust-ts-mode)
    (edit-indirect-default-guess-mode parent beg end)))

(with-eval-after-load 'edit-indirect
  (setq edit-indirect-guess-mode-function #'fff-edit-indirect-guess-mode))

(use-package quickrun :straight t :defer t
  :config
  ;; quickrun knows these languages by their older modes only.
  (dolist (mode '((rust-ts-mode . "rust")
                  (go-ts-mode . "go")
                  (typescript-ts-mode . "typescript")))
    (add-to-list 'quickrun--major-mode-alist mode)))

(provide 'fff-emacs-docs)
