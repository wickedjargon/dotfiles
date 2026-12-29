;;; fff-emacs-shell.el --- terminals and shells -*- lexical-binding: t; -*-

;;; Commentary:

;; Extracted from init.el.  Loaded via `fff-require' in init.el, so an
;; error in this file is reported but does not stop the rest of init.

;;; Code:

;;; Terminal / Shell

(use-package terminal-here
  :straight t
  :defer t
  :init
  (setq terminal-here-linux-terminal-command 'alacritty)
  (setq terminal-here-windows-terminal-command 'powershell)
  :config
  (with-eval-after-load 'terminal-here
    (add-to-list 'terminal-here-terminal-command-table
                 (cons 'powershell
                       '("cmd.exe" "/C" "start" "powershell.exe" "-NoExit" "-Command" "cd $PWD")))))

;; No exec-path-from-shell: Emacs inherits the full PATH from the X
;; session, which startx launches from a login shell that has read
;; .bashrc.  A daemon started outside that session (emacs.service)
;; would need its PATH set some other way.

;; allow copy/paste when in terminal
(use-package xclip :straight t :defer t
  :hook
  (fff-first-input . xclip-mode))

;; The GUI's keys in a terminal: with the Kitty keyboard protocol a
;; terminal sends C-;, C-<return>, C-<backspace> and the like as
;; themselves.  The terminal must speak the protocol (Alacritty does);
;; elsewhere, such as the Linux console, this does nothing and the tty
;; alternatives in `fff-tty-keys' are what works.
;; Drop in Emacs 32, which has this built in.
(use-package kkp :straight t :defer t
  :hook (tty-setup . global-kkp-mode))

(use-package eshell
  :ensure nil
  :hook ((eshell-mode . fff-eshell-clear-1-binding)
         (eshell-mode . fff-eshell-osc-setup)
         ;; file:line in command output is a link: a click or M-RET
         ;; opens the file at that line.
         (eshell-mode . compilation-shell-minor-mode))
  :init
  ;; C-c c and SPC c c clear here; elsewhere they run `compile'.
  (fff-leader-set-key-for-mode 'eshell-mode "c c" #'fff-eshell-clear-1)
  :config
  (defun fff-eshell-clear-1-binding ()
    "Bind C-c c to fff-eshell-clear-1 in eshell."
    (local-set-key (kbd "C-c c") #'fff-eshell-clear-1))

  ;; Programs like rustlings print OSC 8 hyperlinks for real terminals;
  ;; eshell shows them as raw ^[]8;;... text.
  (defun fff-eshell-osc-setup ()
    "Turn OSC 8 links in command output into clickable text."
    (require 'ansi-osc)
    ;; Only links: OSC 7 would change the directory behind eshell's back.
    (setq-local ansi-osc-handlers '(("8" . ansi-osc-hyperlink-handler)))
    (add-hook 'eshell-output-filter-functions #'fff-eshell-apply-osc nil t))
  (defun fff-eshell-apply-osc ()
    "Interpret OSC escape sequences in the latest eshell output."
    (ansi-osc-apply-on-region eshell-last-output-start eshell-last-output-end)))

(use-package vterm :straight t :defer t
  :hook (vterm-mode . fff-vterm-clear-binding)
  :init
  (fff-leader-set-key-for-mode 'vterm-mode "c c" #'fff-vterm-clear)
  :config
  (defun fff-vterm-clear ()
    "Clear vterm buffer and scrollback."
    (interactive)
    (vterm-clear-scrollback)
    (vterm-clear))
  (defun fff-vterm-clear-binding ()
    "Bind C-c c to fff-vterm-clear in vterm."
    (local-set-key (kbd "C-c c") #'fff-vterm-clear))
  ;; vterm has no binding for Shift+Return, so Emacs falls back to the
  ;; one for Return and the program never sees the Shift.  Send what
  ;; Alt+Return sends instead: Claude Code reads it as a line break in
  ;; the prompt, and bash treats it as Return.
  (defun fff-vterm-send-meta-return ()
    "Send Escape then Return to the program in vterm, as Alt+Return does."
    (interactive)
    (deactivate-mark)
    (when vterm--term
      (process-send-string vterm--process "\e\C-m")))
  (define-key vterm-mode-map (kbd "<S-return>") #'fff-vterm-send-meta-return))

(provide 'fff-emacs-shell)
