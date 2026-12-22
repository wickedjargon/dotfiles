;;; fff-emacs-essentials.el --- small built-in modes and session persistence -*- lexical-binding: t; -*-

;;; Commentary:

;; Extracted from init.el.  Loaded via `fff-require' in init.el, so an
;; error in this file is reported but does not stop the rest of init.

;;; Code:

;;; Editing Defaults

(use-package delsel
  :ensure nil
  :hook (after-init . delete-selection-mode))

(use-package autorevert
  :ensure nil
  :init
  (setq auto-revert-verbose nil)
  :hook (after-init . global-auto-revert-mode))

(use-package goto-addr
  :ensure nil
  :hook (after-init . global-goto-address-mode))

(use-package elec-pair
  :ensure nil
  :hook (after-init . electric-pair-mode)
  :init
  (setq electric-pair-delete-adjacent-pairs nil))

(use-package paren
  :ensure nil
  :init
  (show-paren-mode -1)
  :hook (prog-mode . show-paren-local-mode))

(use-package so-long :ensure nil
  :config
  (global-so-long-mode +1))

;;; Session Persistence

(use-package savehist :ensure nil
  :init
  (setq history-length 100)
  (setq history-delete-duplicates t)
  ;; The kill ring is not saved: copied passwords and keys would sit
  ;; in plain text in the history file.
  :config
  (savehist-mode))

(use-package saveplace :ensure nil :init (save-place-mode))

(use-package recentf
  :ensure nil
  :init
  (setq recentf-max-menu-items 25)
  (setq recentf-max-saved-items 25)
  :hook (after-init . recentf-mode))

(provide 'fff-emacs-essentials)
