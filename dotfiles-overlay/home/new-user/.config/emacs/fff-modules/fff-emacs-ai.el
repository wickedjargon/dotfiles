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

(provide 'fff-emacs-ai)
