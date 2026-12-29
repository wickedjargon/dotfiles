;;; fff-emacs-apps.el --- web, media, chat and reading -*- lexical-binding: t; -*-

;;; Commentary:

;; Extracted from init.el.  Loaded via `fff-require' in init.el, so an
;; error in this file is reported but does not stop the rest of init.

;;; Code:

;;; Web Browser

;; Loaded by the first `browse-url' call.
(use-package browse-url
  :ensure nil
  :defer t
  :init
  (cond
   ;; --- Windows ---
   ((eq system-type 'windows-nt)
    ;; Adjust this path if Edge is installed elsewhere
    (setq browse-url-program
          "C:\\Program Files (x86)\\Microsoft\\Edge\\Application\\msedge.exe"))

   ;; --- Linux ---
   ((eq system-type 'gnu/linux)
    (setq browse-url-program "firefox")))

  (defun browse-url-new-window (url &optional _new-window)
    "Open URL in a new Edge or Chrome window depending on OS."
    (interactive (progn (require 'browse-url)
                        (browse-url-interactive-arg "URL: ")))
    (start-process
     "browser" nil
     browse-url-program "--new-window" url))

  (setq browse-url-browser-function 'browse-url-new-window))

(use-package eww :ensure nil :defer t
  :init
  (setq eww-search-prefix "https://wiby.me/?q="))

;; Loaded by M-x webjump (it pulls in browse-url).
(use-package webjump
  :ensure nil
  :defer t
  :custom
  (webjump-use-internal-browser t))

;;; Media

;; audio / music payer
(use-package emms :straight t :defer t
  :commands (emms)
  :init
  (defun emms-volume-set (level)
    "Set absolute volume directly using pactl (bypasses emms-volume-get)."
    (interactive "nSet volume to (0-100): ")
    (when (and (>= level 0) (<= level 100))
      ;; 'call-process' runs the command synchronously
      (call-process "pactl" nil nil nil "set-sink-volume" "@DEFAULT_SINK@" (format "%s%%" level))
      (message "Volume set to %d%%" level)))
  (setq emms-volume-change-amount 5) ;; lower / raise volume in increments of 5 instead of 2.
  ;; because it takes too long to lower / raise volume with 2
  (setq emms-mode-line-format "")
  (setq emms-mode-line-icon-enabled-p nil)
  (setq emms-playing-time-display-format "")
  :config
  (emms-all)
  (emms-default-players))

;;; Chat

;; irc client
(use-package erc :ensure nil :defer t
  :custom
  ;; Join channels in the background.  Use this name, not the old alias
  ;; `erc-join-buffer': a value set through that before ERC loads is lost.
  (erc-buffer-display 'bury)
  (erc-hide-list '("JOIN" "PART" "QUIT" "MODE" "NICK" "TOPIC" "AWAY" "INVITE" "KICK" "324" "329"))
  (erc-nick "wickedjargon")
  (erc-autojoin-channels-alist
   '((".*\\.libera\\.chat"
      "#programming"
      "#emacs"
      "#archlinux"
      "#devuan"
      "#python"
      "#javascript"
      "#rust"
      "##rust-offtopic"
      "#zig"
      "#c"
      "#haskell"
      "#linux"
      "#debian"
      "#weather"
      "#latex")))
  (erc-hide-timestamps t)
  (erc-server-auto-reconnect t)
  (erc-server-reconnect-attempts 5)
  (erc-server-reconnect-timeout 3)
  (erc-log-channels-directory (locate-user-emacs-file "erc-logs/"))
  (erc-save-buffer-on-part t)
  (erc-save-queries-on-quit t)
  (erc-log-write-after-send t)
  (erc-log-write-after-insert t)
  (erc-log-file-coding-system 'utf-8)
  :config
  (require 'erc-log)
  (add-to-list 'erc-modules 'log)
  (erc-update-modules)
  (make-directory erc-log-channels-directory t)
  (fff-leader-set-key-for-mode 'erc-mode "x B" #'consult-erc))

(use-package consult-erc
  ;; Our fork of mekeor/consult-erc (archived on Codeberg); working copy in
  ;; ~/d/projects.
  :straight (consult-erc :type git :host github :repo "wickedjargon/consult-erc")
  :commands (consult-erc))

(declare-function erc-buffer-list "erc")
(declare-function erc-open-server-buffer-p "erc")

(defun fff-erc ()
  "Pick an ERC buffer, or connect if ERC is not connected.
Connecting asks for the server, port, nick and password, as
\\[erc-tls] does; `consult-erc-dwim' would connect without asking."
  (interactive)
  (if (and (featurep 'erc) (erc-buffer-list #'erc-open-server-buffer-p))
      (consult-erc)
    (call-interactively #'erc-tls)))

;;; Reading

;; A PDF opens at the page I closed it on: this makes `save-place-mode'
;; (fff-emacs-essentials.el) keep a PDF's page, not a cursor position.
(use-package saveplace-pdf-view :straight t
  :after saveplace)

(use-package pdf-tools :straight t :defer t
  :mode ("\\.pdf\\'" . pdf-view-mode)
  :init
  (add-hook 'pdf-view-mode-hook (lambda ()
                                  (define-key pdf-view-mode-map (kbd "<tab>") 'pdf-outline)
                                  (pdf-view-themed-minor-mode)))
  :config
  (pdf-tools-install :no-query)

  ;; Super+s speaks what is selected in a PDF, as in other programs.
  (dolist (command '(pdf-view-mouse-set-region pdf-view-mark-whole-page))
    (advice-add command :after #'fff-pdf-set-primary))

  (defun fff-pdf-refresh-theme (&rest _)
    "Re-apply theme colors in open PDF buffers that have theming on.
Errors become messages, so a broken PDF cannot interrupt a theme switch."
    (dolist (buf (buffer-list))
      (with-current-buffer buf
        (when (and (derived-mode-p 'pdf-view-mode)
                   (bound-and-true-p pdf-view-themed-minor-mode))
          (with-demoted-errors "PDF theme refresh: %S"
            (pdf-view-themed-minor-mode 1))))))

  ;; Runs for every way of loading a theme, plain `load-theme' included.
  (add-hook 'enable-theme-functions #'fff-pdf-refresh-theme))

(use-package nov :straight t :defer t
  :init
  (add-to-list 'auto-mode-alist '("\\.epub\\'" . nov-mode)))

(provide 'fff-emacs-apps)
