;;; fff-emacs-ui.el --- modeline and visual polish -*- lexical-binding: t; -*-

;;; Commentary:

;; Extracted from init.el.  Loaded via `fff-require' in init.el, so an
;; error in this file is reported but does not stop the rest of init.

;;; Code:

;;; UI Packages

;; The header line (project path) is a breadcrumb bar: dim directories, a
;; bright file name, on a background taken from the theme.  The look is
;; `fff-header-line-variant' (try others with
;; `fff-header-line-select-variant') and lives in the `fff-header-line'
;; face, remapped buffer-locally, so Ibuffer, Info etc. keep their own.
;; Re-apply on theme loads to pick up the new theme's colors.
(add-hook 'enable-theme-functions #'fff-header-line-style)
(fff-header-line-style)

;; The mode line is our own (see "Mode line" in fff-ui.el), as tall as
;; the header line and in its font (`fff-mode-line-match-header', which
;; `fff-header-line-style' ends with).
(setq-default mode-line-format fff-mode-line-format)
;; Buffers that exist already (*Messages*) got a buffer-local copy of
;; the stock mode line when evil started in them: drop it, so they show
;; this one too.
(dolist (buffer (buffer-list))
  (with-current-buffer buffer
    (when (local-variable-p 'mode-line-format)
      (kill-local-variable 'mode-line-format))))

(use-package pulsar :straight t :defer t
  :hook (fff-first-input . pulsar-global-mode)
  :config
  (setq pulsar-pulse t)
  (setq pulsar-delay 0.025)
  (setq pulsar-iterations 10)
  (setq pulsar-face 'evil-ex-lazy-highlight)
  (add-to-list 'pulsar-pulse-functions 'evil-scroll-down)
  (add-to-list 'pulsar-pulse-functions 'evil-scroll-up)
  (add-to-list 'pulsar-pulse-functions 'flymake-goto-next-error)
  (add-to-list 'pulsar-pulse-functions 'flymake-goto-prev-error)
  (add-to-list 'pulsar-pulse-functions 'next-error)
  (add-to-list 'pulsar-pulse-functions 'previous-error)
  (add-to-list 'pulsar-pulse-functions 'evil-yank)
  (add-to-list 'pulsar-pulse-functions 'evil-yank-line)
  (add-to-list 'pulsar-pulse-functions 'evil-delete)
  (add-to-list 'pulsar-pulse-functions 'evil-delete-line)
  (add-to-list 'pulsar-pulse-functions 'evil-jump-item)
  (add-to-list 'pulsar-pulse-functions 'fff-delete-till-beginning-of-line)
  (add-to-list 'pulsar-pulse-functions 'fff-evil-yank-to-eol))

;; Sticky context at the window top, like VS Code's sticky scroll.  The
;; line numbers, highlighting and separator are part of our fork.
(use-package window-stool
  ;; Our fork of jaszhe/window-stool; working copy in ~/d/projects.
  :straight (window-stool :type git :host github :repo "wickedjargon/window-stool")
  :hook ((prog-mode markdown-mode) . window-stool-mode)
  :custom
  ;; 4 context lines, one less than VS Code's default 5: the outermost
  ;; plus the 3 innermost.  The innermost count includes the window's top
  ;; line itself, which the overlay redraws under the context, hence 4.
  (window-stool-n-from-top 1)
  (window-stool-n-from-bottom 4)
  :config
  ;; The fork's version calls `outline-up-heading' until it signals an
  ;; error, which it only does at a level 1 heading.  In a Markdown file
  ;; whose first line is a "## " heading it stays there without one, and
  ;; Emacs hung at the first scroll.  Stop when the level no longer drops.
  ;; Remove this once the fork itself is fixed.
  (defun fff--window-stool-outline-context (pos)
    "Return the outline headings enclosing POS, outermost first.
Replaces `window-stool-get-outline-context'."
    (goto-char pos)
    (when (ignore-errors (outline-back-to-heading t) t)
      (font-lock-ensure (point) pos)
      ;; `outline-level' reads the match data, which fontifying changed.
      (outline-on-heading-p t)
      (let* ((level (funcall outline-level))
             (heading (lambda ()
                        (concat (buffer-substring (point) (pos-eol)) "\n")))
             (headings (list (funcall heading))))
        (while (and (ignore-errors (outline-up-heading 1 t) t)
                    (outline-on-heading-p t)
                    (< (funcall outline-level) level))
          (setq level (funcall outline-level))
          (push (funcall heading) headings))
        headings)))
  (advice-add 'window-stool-get-outline-context :override
              #'fff--window-stool-outline-context))

;; Show each file's project-relative path in the header line, so the modeline
;; can stay minimal (just the basename).  Built in-house from the same project
;; helpers the Dired header uses -- no package needed.  On in every
;; file-visiting buffer, whatever its major mode; see fff-lisp/fff-ui.el.
(fff-global-header-line-mode 1)
;; Let `text-scale-increase'/`-decrease' resize the header line too.  Require
;; face-remap first so its defcustom does not clobber this on first load.
(require 'face-remap)
(setq-default text-scale-remap-header-line t)

(use-package rainbow-mode :straight t :defer t)

;; colorful parentheses
(use-package rainbow-delimiters :straight t :defer t
  :hook (prog-mode . rainbow-delimiters-mode))

(use-package pixel-scroll
  :ensure nil
  :init
  (setq pixel-scroll-precision-use-momentum nil)
  :hook (fff-first-input . pixel-scroll-precision-mode))

(use-package hl-todo :straight t :defer t
  :custom-face
  ;; The package's own face (bold, "#cc9393") plus italic.
  (hl-todo ((t (:weight bold :slant italic :foreground "#cc9393"))))
  :hook ((prog-mode . hl-todo-mode)))

(provide 'fff-emacs-ui)
