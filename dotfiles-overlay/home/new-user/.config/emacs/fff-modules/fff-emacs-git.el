;;; fff-emacs-git.el --- git tooling -*- lexical-binding: t; -*-

;;; Commentary:

;; Extracted from init.el.  Loaded via `fff-require' in init.el, so an
;; error in this file is reported but does not stop the rest of init.

;;; Code:

;;; Git

(use-package magit :straight t :defer t
  :init
  (setq magit-section-initial-visibility-alist
        '(([hunk file staged status] . hide)
          ([file unstaged status] . show)
          ([hunk file unstaged status] . hide))))

;; A commit message wraps at 72 columns, the Git convention, not at
;; the 100 of `fill-column'.
(defun fff-git-commit-fill-column ()
  "Wrap this commit message at 72 columns."
  (setq-local fill-column 72))

;; A new commit message is ready to type into.  One that already has
;; text (an amend, a merge, a revert) opens in normal state as before.
(defun fff-git-commit-insert-state-when-empty ()
  "Start an empty commit message in evil's insert state."
  (when (and (bound-and-true-p evil-local-mode)
             (not (evil-emacs-state-p))
             (bobp) (eolp))
    (evil-insert-state)))

;; Added once git-commit is loaded, and after its own functions.  Adding
;; to the hook earlier would define it, and git-commit would then leave
;; out its defaults (saving the message, auto-fill, the diff...).
(with-eval-after-load 'git-commit
  (add-hook 'git-commit-setup-hook #'fff-git-commit-fill-column t)
  (add-hook 'git-commit-setup-hook #'fff-git-commit-insert-state-when-empty t))

(use-package git-timemachine :defer t
  ;; MELPA's recipe still names the old account, pidu, which redirects here.
  :straight (:host codeberg :repo "nthcdr/git-timemachine"))

(use-package git-gutter :straight t
  :defer t
  :init
  (fff-load-on-first-file 'git-gutter)
  :config
  (global-git-gutter-mode +1)
  ;; A non-zero interval live-diffs the current buffer on idle — including
  ;; freshly opened binary files (e.g. images from dired), where writing
  ;; the git blob to the diff temp file prompts "Select coding system".
  ;; With 0 the gutter still refreshes on save and revert.
  (setq git-gutter:update-interval 0)
  ;; If live updates are ever re-enabled, the diff temp files must be
  ;; written verbatim, not through text encoding.
  (advice-add 'git-gutter:live-update :around
              (lambda (orig &rest args)
                (let ((coding-system-for-write 'binary))
                  (apply orig args))))
  (add-hook 'find-file-hook
            (lambda ()
              (when (and (fboundp 'tramp-tramp-file-p)
                         (tramp-tramp-file-p (or buffer-file-name "")))
                (git-gutter-mode -1)))))

(use-package git-gutter-fringe :straight t
  :after git-gutter
  :config
  (define-fringe-bitmap 'git-gutter-fr:added [224] nil nil '(center repeated))
  (define-fringe-bitmap 'git-gutter-fr:modified [224] nil nil '(center repeated))
  (define-fringe-bitmap 'git-gutter-fr:deleted [128 192 224 240] nil nil 'bottom))

;; Only the latest commit: old demo GIFs make the full history 460 MB.
(use-package consult-gh
  :straight (:depth (1 single-branch))
  :defer t)

(use-package gitignore-mode
  :straight (:host github :repo "magit/git-modes")
  :mode "\\.gitignore\\'"
  :defer t)

(provide 'fff-emacs-git)
