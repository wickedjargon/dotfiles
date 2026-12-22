;;; fff-emacs-lisp.el --- Common Lisp and Emacs Lisp -*- lexical-binding: t; -*-

;;; Commentary:

;; Extracted from init.el.  Loaded via `fff-require' in init.el, so an
;; error in this file is reported but does not stop the rest of init.

;;; Code:

;;; Common Lisp

(use-package lisp-mode :ensure nil
  :mode (("\\.lisp\\'" . lisp-mode)
         ("\\.lsp\\'" . lisp-mode)
         ("\\.cl\\'" . lisp-mode)))

;; common lisp hyperspec
;; Note: nothing calls clhs; `fff-hyperspec-lookup' below uses hyperspec.
(use-package clhs :straight t :defer t)

;; common lisp documentation
;; Note: sly ships its own hyperspec.el (straight/build/sly/hyperspec.el),
;; so this package could go once sly's copy is confirmed to work here.
(use-package hyperspec :straight t :defer t
  :commands (hyperspec-lookup)
  :init
  (setq common-lisp-hyperspec-root
        (concat "file://" (expand-file-name "~/.local/share/HyperSpec/"))))

;; Outside the `use-package' form, so the command exists before the
;; deferred package loads; `hyperspec-lookup' is autoloaded.
(defun fff-hyperspec-lookup ()
  "Open the HyperSpec entry in EWW instead of the default browser."
  (interactive)
  (let ((browse-url-browser-function 'eww-browse-url))
    (hyperspec-lookup (thing-at-point 'symbol))))

(use-package sly
  :straight t
  :defer t
  :init
  (setq inferior-lisp-program
        (if (eq system-type 'windows-nt)
            "\"c:/Program Files/Steel Bank Common Lisp/sbcl.exe\""
          "/usr/bin/sbcl"))

  (defun my/sly-eldoc-docstring (callback &rest _ignored)
    "Fetch both the arglist signature and docstring for the symbol at point via SLY."
    (when (and (bound-and-true-p sly-mode)
               (sly-connected-p))
      (let ((sym (sly-symbol-at-point)))
        (when sym
          (sly-eval-async
              `(cl:let* ((s (cl:ignore-errors (cl:read-from-string ,sym)))
                         (args (cl:when (cl:and (cl:symbolp s) (cl:fboundp s))
                                        (slynk-backend:arglist s)))
                         (doc (cl:when (cl:symbolp s)
                                       (cl:or (cl:documentation s 'cl:function)
                                              (cl:documentation s 'cl:variable)
                                              (cl:documentation s 'cl:type)))))
                        (cl:when (cl:or args doc)
                                 (cl:format nil "~@[~A~]~@[ — ~A~]"
                                            (cl:when args
                                                     (cl:let ((cl:*print-case* :downcase))
                                                             (cl:format nil "(~A~{ ~A~})" s args)))
                                            doc)))
            (lambda (res)
              (when (and res (not (string-empty-p res)))
                (funcall callback res
                         :thing sym
                         :face 'font-lock-doc-face))))))))

  :config
  (define-key lisp-mode-map (kbd "C-j") #'sly-eval-print-last-expression)
  (define-key lisp-mode-map (kbd "C-<return>") #'sly-eval-print-last-expression)
  (evil-set-initial-state 'sly-mrepl-mode 'normal)

  ;; Combine SLY's arglist output with the custom docstring backend
  (add-hook 'sly-mode-hook
            (lambda ()
              (setq-local eldoc-documentation-strategy #'eldoc-documentation-compose-eagerly)
              ;; Up to 10 lines of ElDoc in the echo area for multi-line
              ;; docstrings, in SLY buffers only.  The echo area itself
              ;; still stops at `max-mini-window-height' (a quarter of
              ;; the frame).
              (setq-local eldoc-echo-area-use-multiline-p 10)
              (add-hook 'eldoc-documentation-functions #'my/sly-eldoc-docstring nil t))))

;; actually used in elisp
(use-package macrostep :straight t :defer t)

(use-package sly-macrostep :defer t :straight t
  :config
  (add-to-list 'sly-contribs 'sly-macrostep 'append))

;;; Elisp Packages

(use-package elisp-mode
  :ensure nil
  ;; Define your binding specifically for the interaction mode (scratch buffer)
  :bind (:map lisp-interaction-mode-map
              ("C-j" . fff-elisp-eval-and-print-last-sexp))
  :init
  (defun fff-emacs-lisp-mode-setup ()
    "Custom setup for `emacs-lisp-mode`."
    (setq imenu-generic-expression
          '(("Functions" "^\\s-*(\\(defun\\|defsubst\\|defalias\\)\\s-+\\([-A-Za-z0-9!$%^&*_=|~`@#<>/]+\\)" 2)
            ("Macros" "^\\s-*(\\(defmacro\\)\\s-+\\([-A-Za-z0-9!$%^&*_=|~`@#<>/]+\\)" 2)
            ("Variables" "^\\s-*(\\(defvar\\|defconst\\)\\s-+\\([-A-Za-z0-9!$%^&*_=|~`@#<>/]+\\)" 2)
            ("Custom Variables" "^\\s-*(\\(defcustom\\)\\s-+\\([-A-Za-z0-9!$%^&*_=|~`@#<>/]+\\)" 2)
            ("Set Variables" "^\\s-*(setq\\s-+(?\\([-A-Za-z0-9!$%^&*_=|~`@#<>/]+\\)" 1)
            ("Use Package" "^\\s-*(use-package\\s-+'?\\([-A-Za-z0-9!$%^&*_=|~`@#<>/]+\\)" 1)
            ("Advice" "^\\s-*(defadvice\\s-+\\([-A-Za-z0-9!$%^&*_=|~`@#<>/]+\\)" 1)
            ("Add Advice" "^\\s-*(advice-add\\s-+\\([-A-Za-z0-9!$%^&*_=|~`@#<>/]+\\)" 1)
            ("Faces" "^\\s-*(defface\\s-+\\([-A-Za-z0-9!$%^&*_=|~`@#<>/]+\\)" 1)
            ("Derived Modes" "^\\s-*(define-derived-mode\\s-+\\([-A-Za-z0-9!$%^&*_=|~`@#<>/]+\\)" 1)
            ("Minor Modes" "^\\s-*(define-minor-mode\\s-+\\([-A-Za-z0-9!$%^&*_=|~`@#<>/]+\\)" 1)
            ("Generic Modes" "^\\s-*(define-generic-mode\\s-+\\([-A-Za-z0-9!$%^&*_=|~`@#<>/]+\\)" 1)
            ("Structs" "^\\s-*(cl-defstruct\\s-+\\([-A-Za-z0-9!$%^&*_=|~`@#<>/]+\\)" 1)
            ("Evil Commands" "^\\s-*(evil-define-command\\s-+\\([-A-Za-z0-9!$%^&*_=|~`@#<>/]+\\)" 1)
            ("Autoloads" "^\\s-*(autoload\\s-+'\\([-A-Za-z0-9!$%^&*_=|~`@#<>/]+\\)" 1)
            ("Category Title" "^;;; \\(.*\\)$" 1)))
    (imenu-add-menubar-index))
  :hook (emacs-lisp-mode . fff-emacs-lisp-mode-setup))

;; inline evaluation.  Loaded eagerly on purpose: deferring it to an
;; emacs-lisp-mode hook means no inline overlays when the first eval
;; happens in a fundamental-mode scratch buffer.
(use-package eros :defer nil :straight t :config (eros-mode +1))

(provide 'fff-emacs-lisp)
