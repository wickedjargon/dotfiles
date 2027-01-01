;;; fff-emacs-ai.el --- AI assistants -*- lexical-binding: t; -*-

;;; Commentary:

;; Loaded via `fff-require' in init.el, so an error in this file is
;; reported but does not stop the rest of init.

;;; Code:

;; agent-shell deps. Install the ACP bridge:
;;   distrobox enter archbox -- npm install -g @agentclientprotocol/claude-agent-acp
(use-package shell-maker
  :straight (shell-maker :type git :host github :repo "xenodium/shell-maker")
  :defer t)

(use-package acp
  :straight (acp :type git :host github :repo "xenodium/acp.el")
  :defer t)

;; Start with M-x agent-shell-anthropic-start-claude-code (or `SPC g G');
;; `SPC g g' reuses the most recent Claude buffer, starting one if none.
(defun fff-switch-or-create-claude ()
  "Switch to the most recent Claude (agent-shell) buffer, or start one."
  (interactive)
  (if-let* (((fboundp 'agent-shell-buffers))
            (buffers (agent-shell-buffers)))
      (switch-to-buffer (car buffers))
    (agent-shell-anthropic-start-claude-code)))

(defun fff-claude-note ()
  "Return how many agent-shell sessions are open, for the home page."
  (format "%d open" (if (featurep 'agent-shell)
                        (length (agent-shell-buffers))
                      0)))

(with-eval-after-load 'fff-home
  (add-to-list 'fff-home-command-notes
               '("fff-switch-or-create-claude" . fff-claude-note)))

(use-package agent-shell
  :straight (agent-shell :type git :host github :repo "xenodium/agent-shell")
  :defer t
  :commands (agent-shell-anthropic-start-claude-code)
  ;; A stray quote in the conversation makes electric-pair miscount.
  :hook (agent-shell-mode . (lambda () (electric-pair-local-mode -1)))
  :config
  ;; Run the bridge inside archbox (node lives there, not on the host).
  ;; The bridge ships its own copy of Claude Code, as old as the bridge,
  ;; and offers that copy's models.  CLAUDE_CODE_EXECUTABLE makes it run
  ;; the claude of the terminal instead, so both offer the same models.
  (setq agent-shell-anthropic-claude-acp-command
        (list "distrobox" "enter" "archbox" "--"
              "env" (concat "CLAUDE_CODE_EXECUTABLE="
                            (expand-file-name "~/.local/bin/claude"))
              "claude-agent-acp"))
  ;; Opening a shell from another buffer puts nothing in the prompt: no
  ;; file, region, error or line of the buffer the cursor was in.
  (setq agent-shell-context-sources nil)
  (setq agent-shell-anthropic-default-session-mode-id "bypassPermissions")
  (setq agent-shell-anthropic-authentication
        (agent-shell-anthropic-make-authentication :login t))
  ;; Restarting the only shell closes it, and agent-shell then offers to
  ;; restore the session just closed, as it does after Emacs restarts.
  ;; A restart is for an empty session, so skip that offer.
  (defun fff-agent-shell-restart-without-offer (restart &rest args)
    "Call RESTART with ARGS without the offer to restore saved sessions."
    (let ((agent-shell--restoring-sessions t))
      (apply restart args)))
  (advice-add 'agent-shell-restart :around
              #'fff-agent-shell-restart-without-offer))

;; Every other row of a table has a background of its own.  agent-shell
;; takes it from `lazy-highlight', the face of search matches: a strong
;; color (cyan in the ef themes) that coloured text, red most of all, is
;; hard to read on.  Use the theme's own background instead, moved a
;; little towards its foreground: a quiet band in a dark theme and in a
;; light one.  A frame with no background color of its own, such as a
;; terminal's, gets no band.
(defvar fff-agent-shell-table-stripe-strength 0.1
  "How far the striped rows of a table go from the background color.
From 0, the background itself, to 1, the foreground color.")

(defun fff-agent-shell-table-stripe (&rest _)
  "Give the striped rows of agent-shell's tables a quiet background.
On `enable-theme-functions', so the color follows the theme."
  (when (facep 'agent-shell-markdown-table-zebra)
    (require 'color)
    (let* ((background (color-name-to-rgb (face-background 'default nil t)))
           (foreground (color-name-to-rgb (face-foreground 'default nil t)))
           (strength fff-agent-shell-table-stripe-strength)
           (stripe (and background foreground
                        (apply #'color-rgb-to-hex
                               (append
                                (cl-mapcar (lambda (b f)
                                             (+ b (* strength (- f b))))
                                           background foreground)
                                '(2))))))
      (set-face-attribute 'agent-shell-markdown-table-zebra nil
                          :inherit 'agent-shell-markdown-table
                          :background (or stripe 'unspecified)))))

(add-hook 'enable-theme-functions #'fff-agent-shell-table-stripe)
(with-eval-after-load 'agent-shell-markdown
  (fff-agent-shell-table-stripe))

(provide 'fff-emacs-ai)
