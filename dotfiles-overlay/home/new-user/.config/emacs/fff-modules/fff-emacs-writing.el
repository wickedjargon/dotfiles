;;; fff-emacs-writing.el --- markdown and writing aids -*- lexical-binding: t; -*-

;;; Commentary:

;; Extracted from init.el.  Loaded via `fff-require' in init.el, so an
;; error in this file is reported but does not stop the rest of init.

;;; Code:

;;; Markdown

;; Emacs 32 adds a built-in `markdown-ts-mode'; evaluate it then.  It is a
;; new tree-sitter mode, not a copy of this one, so the keys and settings
;; here and in fff-lisp/fff-text.el would need porting.
(use-package markdown-mode
  :straight (:host github :repo "jrblevin/markdown-mode")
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
  ;; C-c c and SPC c c run the code block at point too; outside one
  ;; they still call `compile'.  gfm-mode shares markdown-mode's keymap.
  (fff-set-run-key 'markdown-mode markdown-mode-map
                   #'fff-markdown-run-or-compile)
  (fff-leader-set-key-for-mode 'gfm-mode "c c" #'fff-markdown-run-or-compile)
  ;; SPC c ' for C-c ', which opens the block to edit.
  (dolist (mode '(markdown-mode gfm-mode))
    (fff-leader-set-key-for-mode mode "c '" #'markdown-edit-code-block))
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

(use-package gh-md :straight t :defer t)

;;; Org

;; The keys that run code in devdocs and Markdown do it here too.  C-c
;; C-c already runs a source block, and C-c ' opens it; C-c c and SPC c
;; c join them, and outside a block still call `compile'.  Org runs the
;; block itself, so the languages are those of `org-babel-load-languages'.
(with-eval-after-load 'org
  (fff-set-run-key 'org-mode org-mode-map #'fff-org-run-or-compile)
  ;; SPC c ' for C-c '.
  (fff-leader-set-key-for-mode 'org-mode "c '" #'org-edit-special))

;; In the buffer C-c ' opens for one source block, they run the code.
;; Its C-c ', C-c C-k and C-x C-s are also SPC c ', SPC c k and SPC x s.
(with-eval-after-load 'org-src
  (fff-set-run-key 'org-src-mode org-src-mode-map #'quickrun)
  (fff-leader-set-key-for-mode 'org-src-mode "c '" #'org-edit-src-exit)
  (fff-leader-set-key-for-mode 'org-src-mode "c k" #'org-edit-src-abort)
  (keymap-set org-src-mode-map "C-c k" #'org-edit-src-abort)
  (fff-leader-set-key-for-mode 'org-src-mode "x s" #'org-edit-src-save))

;;; Writing Aids

;; Look words up offline: M-x dictionary-search asks dictd, which runs on
;; this machine with the dictionaries of the apt packages dict-gcide and
;; dict-wn.  By default Emacs offers dict.org when dictd does not answer.
(use-package dictionary :ensure nil :defer t
  :custom (dictionary-server "localhost"))

;; Loaded by the first denote command, or by the first visit to a note:
;; `denote-rename-buffer-mode' has to be on to rename that buffer.
(use-package denote
  :straight t
  :defer t
  :init
  (setq denote-directory (expand-file-name "~/d/notes/life/daily/"))
  (setq denote-file-type 'markdown-yaml)
  (setq denote-save-buffers nil)
  (defun fff--denote-load-for-note ()
    "Load denote when the visited file has a Denote identifier."
    (when (and buffer-file-name
               (string-match-p "[0-9]\\{8\\}T[0-9]\\{6\\}"
                               (file-name-nondirectory buffer-file-name)))
      (remove-hook 'find-file-hook #'fff--denote-load-for-note)
      (require 'denote)
      ;; The mode's own `find-file-hook' entry is too late for this buffer.
      (denote-rename-buffer-rename-function-or-fallback)))
  (add-hook 'find-file-hook #'fff--denote-load-for-note)
  :config
  (remove-hook 'find-file-hook #'fff--denote-load-for-note)
  (denote-rename-buffer-mode 1))

(provide 'fff-emacs-writing)
