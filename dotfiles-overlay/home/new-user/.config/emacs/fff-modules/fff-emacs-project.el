;;; fff-emacs-project.el --- project management and search -*- lexical-binding: t; -*-

;;; Commentary:

;; Extracted from init.el.  Loaded via `fff-require' in init.el, so an
;; error in this file is reported but does not stop the rest of init.

;;; Code:

;;; Project / Search

(use-package project
  :ensure nil
  :defer t
  :config
  ;; A project is a version-controlled repository (project.el finds
  ;; .git by itself).  For a directory that is not one, or a
  ;; sub-directory that should be its own project, put an empty
  ;; .project file in it.
  (setq project-vc-extra-root-markers '(".project")))

;; Note: nothing binds deadgrep.  `consult-ripgrep' plus embark export
;; and wgrep covers the same ground, so it could go.
(use-package deadgrep :straight t :defer t)

(use-package wgrep :straight t :defer t)

(provide 'fff-emacs-project)
