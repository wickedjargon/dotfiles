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
  :custom
  ;; No checkbox buttons: a button toggles on RET and on a click.
  ;; C-c C-c toggles instead.
  (markdown-make-gfm-checkboxes-buttons nil)
  :bind (:map markdown-mode-map
         ;; md-mode's keys.  C-c C-c replaces markdown-mode's prefix for
         ;; compile, preview and export.
         ("M-RET" . fff-markdown-insert-dwim)
         ("C-c C-c" . fff-markdown-dwim))
  :config
  (add-to-list 'markdown-code-lang-modes '("html" . web-mode))
  ;; evil-collection binds RET in normal state to `markdown-do', so RET
  ;; on a checklist item toggles it.  Give RET back to evil (next line);
  ;; C-c C-c toggles.  After its setup, which runs when markdown-mode
  ;; loads, whichever of the two loads first.
  (defun fff--markdown-free-evil-ret (&rest _)
    (evil-define-key 'normal markdown-mode-map
      (kbd "RET") nil
      (kbd "<return>") nil))
  (advice-add 'evil-collection-markdown-mode-setup :after
              #'fff--markdown-free-evil-ret)
  (when (fboundp 'evil-define-key)
    (fff--markdown-free-evil-ret))

  ;; Paragraph motions move by blocks of text between blank lines, as in
  ;; other modes.  markdown-mode's own stop at every list item: its
  ;; `paragraph-start' makes each item a paragraph.  That stays for
  ;; filling, so M-q still fills one item; only the motions change.
  ;; Remapped, so {/} and SPC [ / SPC ] (and the [ / ] repeat keys) all
  ;; use them in markdown buffers.
  (with-eval-after-load 'evil
    (evil-define-motion fff-markdown-forward-paragraph (count)
      "Move to the end of the COUNT-th next block of text.
A block is text between blank lines; list items do not split it."
      :jump t
      :type exclusive
      (let ((paragraph-start (default-value 'paragraph-start))
            (paragraph-separate (default-value 'paragraph-separate)))
        (evil-forward-paragraph count)))

    (evil-define-motion fff-markdown-backward-paragraph (count)
      "Move to the beginning of the COUNT-th previous block of text.
A block is text between blank lines; list items do not split it."
      :jump t
      :type exclusive
      (let ((paragraph-start (default-value 'paragraph-start))
            (paragraph-separate (default-value 'paragraph-separate)))
        (evil-backward-paragraph count)))

    ;; Keep [ / ] repeating after them, as after evil's own.
    (put 'fff-markdown-forward-paragraph 'repeat-map 'fff-paragraph-repeat-map)
    (put 'fff-markdown-backward-paragraph 'repeat-map 'fff-paragraph-repeat-map)

    (keymap-set markdown-mode-map "<remap> <markdown-forward-paragraph>"
                #'fff-markdown-forward-paragraph)
    (keymap-set markdown-mode-map "<remap> <markdown-backward-paragraph>"
                #'fff-markdown-backward-paragraph)
    (keymap-set markdown-mode-map "<remap> <evil-forward-paragraph>"
                #'fff-markdown-forward-paragraph)
    (keymap-set markdown-mode-map "<remap> <evil-backward-paragraph>"
                #'fff-markdown-backward-paragraph)))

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
