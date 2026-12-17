;;; fff-emacs-apps.el --- web, media, chat, reading, utilities and entertainment -*- lexical-binding: t; -*-

;;; Commentary:

;; Extracted from init.el.  Loaded via `fff-require' in init.el, so an
;; error in this file is reported but does not stop the rest of init.

;;; Code:

;;; Web Browser

(use-package browse-url
  :ensure nil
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
    (interactive (browse-url-interactive-arg "URL: "))
    (start-process
     "browser" nil
     browse-url-program "--new-window" url))

  (setq browse-url-browser-function 'browse-url-new-window))

(use-package eww :ensure nil :defer t
  :init
  (setq eww-search-prefix "https://wiby.me/?q="))

(use-package webjump
  :ensure nil
  :custom
  (webjump-use-internal-browser t))

;;; Media

;; audio / music payer
(use-package emms :straight t :defer t
  :commands (emms)
  :diminish emms-mode-line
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

(use-package yeetube
  :defer t
  :straight t
  :config
  (setf yeetube-mpv-disable-video t)
  ;; Set RET in normal state when in yeetube-mode
  (evil-define-key 'normal yeetube-mode-map (kbd "RET") #'yeetube-play))

;; rss feed reader
(use-package newsticker
  :ensure nil
  :after evil-collection
  :init
  (setq newsticker-url-list-defaults nil)
  (let ((rss-secret-file (expand-file-name ".secrets/rss-feeds.el" user-emacs-directory)))
    (when (file-exists-p rss-secret-file)
      (load-file rss-secret-file)))
  :config
  (evil-collection-define-key
    'normal
    'newsticker-treeview-mode-map
    "q" #'fff-newsticker-treeview-quit))

;;; Chat

;; irc client
(use-package erc :ensure nil :defer t
  :custom
  (erc-join-buffer 'window)
  (erc-hide-list '("JOIN" "PART" "QUIT" "MODE" "NICK" "TOPIC" "AWAY" "INVITE" "KICK" "324" "329"))
  (doom-modeline-irc nil)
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
  (evil-leader/set-key-for-mode 'erc-mode "x B" 'consult-erc))

(use-package consult-erc
  :ensure nil
  :load-path "local-packages/consult-erc"
  :after (consult marginalia))

;;; Reading

(use-package pdf-tools :straight t :defer t
  :mode ("\\.pdf\\'" . pdf-view-mode)
  :init
  (add-hook 'pdf-view-mode-hook (lambda ()
                                  (define-key pdf-view-mode-map (kbd "<tab>") 'pdf-outline)
                                  (pdf-view-themed-minor-mode)))
  :config
  (pdf-tools-install :no-query)

  (defun fff-pdf-refresh-theme ()
    "Re-apply theme colors in all open PDF buffers."
    (dolist (buf (buffer-list))
      (with-current-buffer buf
        (when (derived-mode-p 'pdf-view-mode)
          (pdf-view-themed-minor-mode 1)))))

  (add-hook 'modus-themes-after-load-theme-hook #'fff-pdf-refresh-theme))

(use-package nov :straight t :defer t
  :init
  (add-to-list 'auto-mode-alist '("\\.epub\\'" . nov-mode)))

;;; Utilities

(use-package tmr :straight t :defer t)

(use-package read-aloud :defer t :straight t)

(use-package gif-screencast
  :defer t
  :init
  (setq gif-screencast-output-directory (expand-file-name "gif-screencast/" user-emacs-directory))
  :straight (gif-screencast
             :type git
             :host gitlab
             :repo "ambrevar/emacs-gif-screencast"))

(use-package fff-stt
  :ensure nil
  :commands (fff-stt-toggle fff-stt-cancel))

;;; Entertainment

(use-package hacker-typer :straight t :defer t)

;; cozy ascii fireplace
(use-package fireplace
  :straight t
  :defer t
  :commands (fireplace)
  :custom
  (fireplace-smoke-on t)
  (fireplace-sound-on nil)
  :config
  (with-eval-after-load 'evil
    (evil-define-key 'normal fireplace-mode-map
      (kbd "q") #'fireplace-off
      (kbd "s") #'fireplace-toggle-smoke
      (kbd "+") #'fireplace-up
      (kbd "=") #'fireplace-up
      (kbd "-") #'fireplace-down)))

(use-package card-games
  :straight (card-games :type git :host nil :repo "https://code.bru.st/corwin/card-game.el.git")
  :defer t
  :commands (card-games))

(provide 'fff-emacs-apps)
