;;; fff-emacs-ui.el --- modeline and visual polish -*- lexical-binding: t; -*-

;;; Commentary:

;; Extracted from init.el.  Loaded via `fff-require' in init.el, so an
;; error in this file is reported but does not stop the rest of init.

;;; Code:

;;; UI Packages

(use-package doom-modeline :straight t
  :init
  (setq doom-modeline-height 20)
  (setq doom-modeline-hud t)
  (setq doom-modeline-hud-min-height 4)
  (setq doom-modeline-highlight-modified-buffer-name nil)
  (setq doom-modeline-position-line-format '(""))
  (setq doom-modeline-buffer-encoding nil)
  (setq doom-modeline-percent-position '(""))
  (setq doom-modeline-modal t)              ;; Show evil state in modeline (NORMAL, INSERT, etc.)
  (setq doom-modeline-modal-icon nil)       ;; Use text labels instead of icons (better for terminal)
  (setq doom-modeline-env-enable-rust nil)
  ;; Just the basename in the modeline, and no name at all in file and
  ;; Dired buffers: the header line shows their project-relative path (see
  ;; `fff-header-line-mode').
  (setq doom-modeline-buffer-file-name-style 'file-name)
  (setq doom-modeline-time-analogue-clock nil)
  (setq doom-modeline-icon nil)
  :config
  (doom-modeline-mode +1)
  (set-face-attribute 'mode-line nil :box nil)
  (set-face-attribute 'mode-line-inactive nil :box nil)
  (advice-add 'doom-modeline--create-hud-image :filter-args
              (lambda (args)
                (pcase-let ((`(,face1 ,face2 ,width ,height ,top ,bottom) args))
                  (let* ((target-height 20)
                         (total-margin (+ top bottom))
                         (max-margin (max 0 (- target-height doom-modeline-hud-min-height)))
                         (new-total (if (> total-margin 0)
                                        (min max-margin (round (* total-margin (/ (float target-height) height))))
                                      0))
                         (new-top (if (> total-margin 0)
                                      (round (* new-total (/ (float top) total-margin)))
                                    0))
                         (new-bottom (max 0 (- new-total new-top))))
                    (list face1 face2 width target-height new-top new-bottom))))))

;; The header line (project path) is a breadcrumb bar: dim directories, a
;; bright file name, on a background taken from the theme.  The look is
;; `fff-header-line-variant' (try others with
;; `fff-header-line-select-variant') and lives in the `fff-header-line'
;; face, remapped buffer-locally, so Ibuffer, Info etc. keep their own.
;; Re-apply on theme loads to pick up the new theme's colors.
(add-hook 'enable-theme-functions #'fff-header-line-style)
(fff-header-line-style)
;; Some looks take colors from doom-modeline's faces.
(with-eval-after-load 'doom-modeline (fff-header-line-style))

(use-package time
  :ensure nil
  :init
  (setq display-time-default-load-average nil)
  (setq display-time-day-and-date t)
  :config
  (display-time))

;; TODO: see the volatile-highlights note above.
(use-package pulsar :straight t :defer t
  :hook (after-init . pulsar-global-mode)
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

;; TODO: volatile-highlights and pulsar overlap (both briefly highlight
;; what changed).  Investigate whether one of them is enough.
(use-package volatile-highlights :straight t :defer t
  :init
  (volatile-highlights-mode t)
  :config
  (vhl/define-extension 'evil 'evil-paste-after 'evil-paste-before
                        'evil-paste-pop 'evil-move)
  (vhl/install-extension 'evil))

;; Sticky context at the window top, like VS Code's sticky scroll.
(use-package window-stool
  :straight (window-stool :type git :host github :repo "jaszhe/window-stool")
  :hook ((prog-mode markdown-mode) . window-stool-mode)
  :custom
  ;; 4 context lines, one less than VS Code's default 5: the outermost
  ;; plus the 3 innermost.  The innermost count includes the window's top
  ;; line itself, which the overlay redraws under the context, hence 4.
  (window-stool-n-from-top 1)
  (window-stool-n-from-bottom 4)
  :config
  ;; Line numbers, highlighting and a separator for the context rows; see
  ;; fff-window-stool--restyle in fff-lisp/fff-ui.el.
  (add-hook 'window-stool-mode-hook #'fff-window-stool--wrap-fn)
  (advice-add 'window-stool-single-overlay :after #'fff-window-stool--restyle)
  (advice-add 'pixel-scroll-precision :around #'fff-window-stool--pixel-scroll)
  (setf (alist-get 'markdown-mode window-stool-major-mode-functions-alist)
        #'fff-window-stool-outline-context
        (alist-get 'gfm-mode window-stool-major-mode-functions-alist)
        #'fff-window-stool-outline-context))

;; Show each file's project-relative path in the header line, so the modeline
;; can stay minimal (just the basename).  Built in-house from the same project
;; helpers the Dired header uses -- no package needed.  On in every
;; file-visiting buffer, whatever its major mode; see fff-lisp/fff-ui.el.
(fff-global-header-line-mode 1)
;; Let `text-scale-increase'/`-decrease' resize the header line too.  Require
;; face-remap first so its defcustom does not clobber this on first load.
(require 'face-remap)
(setq-default text-scale-remap-header-line t)

(use-package keycast :straight t :defer t)

(use-package posframe
  :defer t
  :straight (posframe :type git :host github :repo "tumashu/posframe"))

(use-package rainbow-mode :straight t :defer t)

;; colorful parentheses
(use-package rainbow-delimiters :straight t :defer t
  :hook (prog-mode . rainbow-delimiters-mode))

(use-package pixel-scroll
  :ensure nil
  :init
  (setq pixel-scroll-precision-use-momentum nil)
  :hook (after-init . pixel-scroll-precision-mode))

(use-package hl-todo :straight t :defer t
  :custom-face
  (hl-todo ((t (:inherit hl-todo :italic t))))
  :hook ((prog-mode . hl-todo-mode)))

;; Note: doom-modeline shows no minor modes while
;; `doom-modeline-minor-modes' is nil (the default), so diminish hides
;; nothing today.  Kept for the day that option is turned on:
;; doom-modeline then builds its list from `minor-mode-alist', which
;; diminish edits.
(use-package diminish :straight t :defer t)

(provide 'fff-emacs-ui)
