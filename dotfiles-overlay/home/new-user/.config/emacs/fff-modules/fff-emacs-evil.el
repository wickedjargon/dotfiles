;;; fff-emacs-evil.el --- evil and friends, key bindings -*- lexical-binding: t; -*-

;;; Commentary:

;; Extracted from init.el.  Loaded via `fff-require' in init.el, so an
;; error in this file is reported but does not stop the rest of init.

;;; Code:

;;; Evil Packages

(use-package evil-collection
  :straight t
  :after evil
  :config
  (evil-collection-init)

  ;; Workaround for eshell RET in insert/normal state
  (with-eval-after-load 'eshell
    (add-hook 'eshell-first-time-mode-hook
              (lambda ()
                (evil-define-key '(normal insert) eshell-mode-map
                  (kbd "RET") #'eshell-send-input
                  (kbd "<return>") #'eshell-send-input))
              t))

  ;; Cover Sly REPL (*sly-mrepl for sbcl*, etc.)
  (with-eval-after-load 'sly-mrepl
    (evil-define-key '(normal insert) sly-mrepl-mode-map
      (kbd "RET") #'sly-mrepl-return
      (kbd "<return>") #'sly-mrepl-return))

  ;; Override PDF keybindings
  (with-eval-after-load 'pdf-view
    (evil-define-key 'normal pdf-view-mode-map
      "d" 'pdf-view-scroll-up-or-next-page
      "u" 'pdf-view-scroll-down-or-previous-page))

  ;; Override Dired Shift-Enter
  (with-eval-after-load 'dired
    (evil-define-key 'normal dired-mode-map
      (kbd "S-<return>") 'fff-dired-open-other-window-no-focus)))

(use-package evil :defer nil :straight t
  :init
  ;; evil-want-* options are set in fff-emacs-settings.el, which loads
  ;; before this module.
  (setq evil-regexp-search nil)
  ;; Evil does not add its state tag to the mode line: ours shows the
  ;; state itself (`fff-mode-line--evil').
  (setq evil-mode-line-format nil)
  ;; No "-- INSERT --", "-- VISUAL --"... in the echo area: the mode line
  ;; shows the state.
  (setq evil-insert-state-message nil)
  (setq evil-visual-state-message nil)
  (setq evil-replace-state-message nil)
  (setq evil-emacs-state-message nil)
  (setq evil-search-wrap nil)
  (setq evil-kill-on-visual-paste nil)
  ;; h or l at the edge of a line does not stop a keyboard macro, while
  ;; it is recorded or run.  j and k at the edge of the buffer still do.
  (setq evil-kbd-macro-suppress-motion-error t)

  :config
  (progn
    (evil-mode +1)

    ;; Evil state tags for the modeline, named like Vim statusline
    ;; plugins (airline, lightline) name them.
    (setq evil-normal-state-tag   " NORMAL ")
    (setq evil-insert-state-tag   " INSERT ")
    (setq evil-motion-state-tag   " MOTION ")
    (setq evil-emacs-state-tag    " EMACS ")
    (setq evil-operator-state-tag " OPERATOR ")
    (setq evil-replace-state-tag  " REPLACE ")
    ;; Visual state's tag is a function that picks one of these by the
    ;; kind of selection.
    (setq evil-visual-state-tag #'evil-visual-tag)
    (setq evil-visual-char-tag        " VISUAL ")
    (setq evil-visual-line-tag        " V-LINE ")
    (setq evil-visual-screen-line-tag " V-LINE ")
    (setq evil-visual-block-tag       " V-BLOCK ")

    ;; Use block cursor in all states (consistent with TTY)
    (setq evil-normal-state-cursor 'box)
    (setq evil-insert-state-cursor 'box)
    (setq evil-visual-state-cursor 'box)
    (setq evil-motion-state-cursor 'box)
    (setq evil-replace-state-cursor 'box)
    (setq evil-operator-state-cursor 'box)
    (setq evil-emacs-state-cursor 'box)
    ;; Force Evil mode in Eglot event buffers
    (add-hook 'eglot-managed-mode-hook
              (lambda ()
                (dolist (buf (buffer-list))
                  (when (string-match-p "^\\*EGLOT" (buffer-name buf))
                    (with-current-buffer buf
                      (evil-normalize-keymaps)
                      (evil-local-mode 1))))))

    ;; Optional: enable Evil in all *-buffers
    (setq evil-buffer-regexps
          (append evil-buffer-regexps '(("^\\*EGLOT" . normal))))

    (define-key evil-visual-state-map (kbd "C-a") #'beginning-of-line)
    (define-key evil-visual-state-map (kbd "C-e") #'move-end-of-line)
    (define-key evil-visual-state-map (kbd "<backspace>") #'delete-char)
    (define-key evil-visual-state-map (kbd "C-/") #'fff-comment)

    (define-key evil-insert-state-map (kbd "C-<backspace>") #'fff-delete-till-beginning-of-line)
    (define-key evil-insert-state-map (kbd "C-a") #'beginning-of-line)
    (define-key evil-insert-state-map (kbd "C-e") #'move-end-of-line)
    (define-key evil-insert-state-map (kbd "C-w") #'kill-region)
    (define-key evil-insert-state-map (kbd "M-w") #'kill-ring-save)
    (define-key evil-insert-state-map (kbd "C-y") #'yank)
    (define-key evil-insert-state-map (kbd "M-y") #'yank-pop)
    (define-key evil-insert-state-map (kbd "C-'") #'hippie-expand)
    (define-key evil-insert-state-map (kbd "M-'") #'hippie-expand)
    (define-key evil-insert-state-map (kbd "C-d") #'delete-char)
    (define-key evil-insert-state-map (kbd "C-/") #'fff-comment)
    (define-key evil-insert-state-map (kbd "C-k") #'kill-line)

    ;; C-j and C-k go to the next and the previous section in every
    ;; mode (fff-lisp/fff-evil.el).  A mode's own pair, such as
    ;; evil-collection's for Info and Magit, comes before these.  They
    ;; are motions: d C-j deletes up to the next section, and C-o goes
    ;; back.  The insert state keeps C-j (newline) and C-k (kill-line).
    (evil-declare-motion #'fff-next-section)
    (evil-declare-motion #'fff-previous-section)
    (evil-add-command-properties #'fff-next-section :jump t)
    (evil-add-command-properties #'fff-previous-section :jump t)
    (define-key evil-motion-state-map (kbd "C-j") #'fff-next-section)
    (define-key evil-motion-state-map (kbd "C-k") #'fff-previous-section)

    (define-key evil-normal-state-map (kbd "C-<backspace>") #'fff-delete-till-beginning-of-line)
    (define-key evil-normal-state-map (kbd "C-a") #'beginning-of-line)
    (define-key evil-normal-state-map (kbd "C-e") #'move-end-of-line)
    (define-key evil-normal-state-map (kbd "C-u") #'evil-scroll-up)
    (define-key evil-normal-state-map (kbd "C-S-o") #'evil-jump-backward)
    (define-key evil-normal-state-map (kbd "C-o") #'pop-to-mark-command)
    (define-key evil-normal-state-map (kbd "M-o") #'evil-jump-forward)
    (define-key evil-normal-state-map (kbd "gp") #'fff-evil-paste-and-indent-after)
    (define-key evil-normal-state-map (kbd "gP") #'fff-evil-paste-and-indent-before)
    (define-key evil-normal-state-map (kbd "C-/") #'fff-comment)
    (define-key evil-normal-state-map (kbd "C-c g a") #'evil-numbers/inc-at-pt-incremental)
    (define-key evil-normal-state-map (kbd "C-c g x") #'evil-numbers/dec-at-pt-incremental)
    (define-key evil-normal-state-map (kbd "q") #'quit-window)
    (define-key evil-normal-state-map (kbd "Q") #'evil-record-macro)
    (define-key evil-normal-state-map (kbd "ZZ") #'fff-save-and-bury-buffer)
    (define-key evil-normal-state-map (kbd "ZQ") #'fff-revert-and-bury-buffer)
    ;; (evil-global-set-key 'normal (kbd "SPC e e") 'eval-last-sexp)

    ;; a new definition for Y that is consistent with K
    (evil-define-operator fff-evil-yank-to-eol (beg end type register)
      "Yank from point to the end of the line into the kill-ring."
      :move-point nil
      :type inclusive
      (interactive "<x><y>")
      (evil-yank (point) (line-end-position) type register))
    (define-key evil-normal-state-map (kbd "Y") #'fff-evil-yank-to-eol)

    ;; move by visual line
    (define-key evil-normal-state-map (kbd "j") #'evil-next-visual-line)
    (define-key evil-normal-state-map (kbd "k") #'evil-previous-visual-line)
    (define-key evil-visual-state-map (kbd "j") #'evil-next-visual-line)
    (define-key evil-visual-state-map (kbd "k") #'evil-previous-visual-line)
    (define-key evil-normal-state-map (kbd "0") #'evil-beginning-of-visual-line)
    (define-key evil-normal-state-map (kbd "$") #'evil-end-of-visual-line)
    (define-key evil-visual-state-map (kbd "0") #'evil-beginning-of-visual-line)
    (define-key evil-visual-state-map (kbd "$") #'evil-end-of-visual-line)))

;;; C-c and SPC c

;; One keymap of single keys, reachable both as C-c KEY and as SPC c
;; KEY, so the two prefixes cannot drift apart.  In eshell and vterm,
;; c clears the screen instead of running `compile' (fff-emacs-shell.el).
;; Two-key C-c C-... bindings stay with their modes.
(defvar-keymap fff-c-map
  :doc "Single keys under both C-c and SPC c."
  "a" #'evil-numbers/inc-at-pt
  "b" #'tab-switch
  "c" #'compile
  "e" #'embark-act
  "n" #'fff-tab-bar-new-tab
  "p" #'fff-project-find-file
  "w" #'tab-bar-close-tab
  "x" #'evil-numbers/dec-at-pt)

(map-keymap (lambda (key command)
              (define-key global-map (vector ?\C-c key) command))
            fff-c-map)

;;; Leader Key

;; SPC opens `fff-leader-map' in normal, visual and motion states, and
;; C-SPC does in insert and emacs states.  Built on evil alone (no
;; evil-leader).  The binding lives in an intercept map, so it wins over
;; mode keymaps such as dired's, magit's and pdf-view's.

(defvar-keymap fff-leader-map
  :doc "Commands under the leader key."
  "<escape> <escape> <escape>" #'keyboard-escape-quit

  ;; single key
  "SPC" #'execute-extended-command
  "d" #'delete-blank-lines
  "k" #'er/expand-region
  "o" #'other-window
  "q" #'fff-delete-window-and-bury-buffer
  "w" #'save-buffer

  ;; C-c keys: see `fff-c-map'
  "c" fff-c-map

  ;; project
  "p p" #'project-find-file

  ;; eval
  "e e" #'eval-last-sexp

  ;; text scaling: this buffer only
  "0" #'fff-set-scale-to-zero
  "=" #'text-scale-increase
  "-" #'text-scale-decrease
  ;; font size: everywhere, modeline and minibuffer too (shifted keys)
  ")" #'fff-reset-font-size
  "+" #'fff-increase-font-size
  "_" #'fff-decrease-font-size

  ;; embark
  "RET" #'embark-dwim

  ;; shell, compile, eval
  "x x" #'shell-command
  "x X" #'async-shell-command
  "v v" #'eval-expression

  ;; m: move or maximize the current window
  "m h" #'fff-move-window-left
  "m j" #'fff-move-window-down
  "m k" #'fff-move-window-up
  "m l" #'fff-move-window-right
  "m 1" #'delete-other-windows

  ;; paragraph navigation
  "[" #'evil-backward-paragraph
  "]" #'evil-forward-paragraph

  ;; window size adjustment
  "H" #'windsize-left
  "L" #'windsize-right
  "J" #'windsize-down
  "K" #'windsize-up

  ;; search and replace
  "r r" #'fff-evil-regex-search

  ;; speak the selection or the paragraph aloud; again to stop
  "s s" #'fff-speak

  ;; narrow
  "n n" #'narrow-to-region
  "n N" #'widen

  ;; magit
  "m m" #'magit

  ;; f: shortcut to file or dired buffer
  "f b" #'fff-access-bookmarks
  "f B" #'fff-access-books

  ;; home page: switch to it, or make it again if it was killed
  "h h" #'fff-home

  ;; switch to scratch
  "i i" #'fff-switch-to-scratch-buffer
  "i I" #'fff-switch-to-new-scratch-buffer

  ;; imenu
  "i m" #'consult-imenu

  ;; terminal / shell
  "t t" #'fff-switch-or-create-terminal
  "t T" #'fff-open-new-terminal
  "t p" #'terminal-here
  "t P" #'fff-terminal-here-project-root

  ;; claude code
  "g g" #'fff-switch-or-create-claude
  "g G" #'agent-shell-anthropic-start-claude-code

  ;; x: C-x prefixes
  "x b" #'switch-to-buffer
  "x B" #'fff-project-switch-to-buffer
  "x 0" #'delete-window
  "x 1" #'delete-other-windows
  "x 2" #'split-window-below
  "x 3" #'split-window-right
  "x 4 4" #'other-window-prefix
  "x 4 1" #'same-window-prefix
  "x o" #'other-window
  "x k" #'bury-buffer
  "x K" #'kill-buffer
  "x D" #'make-directory
  "x f" #'find-file
  "x r" #'recentf
  "x w" #'write-file
  "x SPC b" #'ibuffer
  "x SPC B" #'fff-project-ibuffer
  "X C" #'save-buffers-kill-terminal

  ;; window placement prefix
  "4 4" #'other-window-prefix
  "4 1" #'same-window-prefix

  ;; access dirs
  "x m" #'fff-access-home-dir
  "x n" #'fff-open-file-in-notes
  "x p" #'fff-open-file-in-projects
  "x t" #'fff-open-file-in-tmp
  "x /" #'fff-open-file-in-root-dir
  "x F" #'fff-find-file-in-project-root

  ;; back to the window's previous buffer; from a new window, to the
  ;; next buffer of the buffer list
  "j j" #'fff-switch-to-last-buffer

  ;; back to previous tab
  "l l" #'tab-bar-switch-to-recent-tab)

(defvar fff-leader-mode-alist nil
  "Alist of (MODE . KEYMAP): extra leader keys for one major or minor mode.
Set entries with `fff-leader-set-key-for-mode'.")

(defun fff-leader-set-key-for-mode (mode key command)
  "Bind KEY to COMMAND under the leader key, in MODE buffers only."
  (let ((map (or (alist-get mode fff-leader-mode-alist)
                 (setf (alist-get mode fff-leader-mode-alist)
                       (make-sparse-keymap)))))
    (keymap-set map key command)))

(defun fff-set-run-key (mode keymap command)
  "Make C-c c and SPC c c call COMMAND where MODE is on, not `compile'.
MODE is a major or minor mode and KEYMAP its keymap.  For the modes
whose buffers hold code that can be run as it is."
  (fff-leader-set-key-for-mode mode "c c" command)
  (keymap-set keymap "C-c c" command))

(defun fff-leader--current-map (_)
  "Return the leader keymap for the current buffer.
The keys of an enabled minor mode come before those of the major mode,
and both before the general ones."
  (let (minor major)
    (pcase-dolist (`(,mode . ,map) fff-leader-mode-alist)
      (cond ((eq mode major-mode) (setq major map))
            ;; Only real minor modes: a major mode's name can be bound
            ;; as a variable too.
            ((and (memq mode minor-mode-list)
                  (boundp mode) (symbol-value mode))
             (push map minor))))
    (if (or minor major)
        (make-composed-keymap (append minor (and major (list major)))
                              fff-leader-map)
      fff-leader-map)))

(defvar fff-leader-mode-map (make-sparse-keymap)
  "Keymap of `fff-leader-mode': only the leader key itself.")

(define-minor-mode fff-leader-mode
  "Make the leader key open `fff-leader-map' in every buffer."
  :global t
  :keymap fff-leader-mode-map)

(defvar fff-leader-key-binding
  `(menu-item "" ,fff-leader-map :filter fff-leader--current-map)
  "What the leader key is bound to.
C-@ opens it too, for terminals: see `fff-tty-keys'.")

(with-eval-after-load 'evil
  (dolist (state '(normal visual motion))
    (evil-define-key state fff-leader-mode-map (kbd "SPC") fff-leader-key-binding)
    (evil-make-intercept-map fff-leader-mode-map state t))
  (dolist (state '(insert emacs))
    (evil-define-key state fff-leader-mode-map (kbd "C-SPC") fff-leader-key-binding)
    (evil-make-intercept-map fff-leader-mode-map state t))
  (fff-leader-mode +1))

(use-package evil-surround :straight t
  :defer t
  :init
  (fff-load-on-first-input 'evil-surround)
  :config
  (global-evil-surround-mode +1))

;; this gets me inc / dec number at point
;; for example, try C-c a, C-c x, or
;; or C-c g a and C-c g x
(use-package evil-numbers :straight t :defer t)

;; use * / # to go to the next word under cursor
(use-package evil-visualstar :straight t :defer t
  :init
  (fff-load-on-first-input 'evil-visualstar)
  :config
  (global-evil-visualstar-mode))

;; jump between html / xml tags like <div> and its match </div> using % key
(use-package evil-matchit :straight t :defer t
  :init
  (fff-load-on-first-input 'evil-matchit)
  :config
  (global-evil-matchit-mode +1))

;; edit all matches for region in document
(use-package iedit :straight t :defer t
  :init
  (global-set-key (kbd "C-;") #'iedit-mode))

;; search incremental count in minibuffer
;; The mode line shows the count itself (`fff-mode-line--matches'), so anzu
;; must not add its own to `mode-line-format'.
(use-package evil-anzu :straight t
  :defer t
  :init
  (setq anzu-cons-mode-line-p nil)
  (fff-load-on-first-input 'evil-anzu)
  :config (global-anzu-mode))

;;; Other Key Binding Packages

;; Repeat maps replace the old hydras: the leader key runs the command
;; once, then the single keys below repeat it while the repeat map is
;; active.  Any other key (or ESC) exits the repeat state.
(use-package repeat
  :ensure nil
  :defer t
  :init
  (setq repeat-exit-key "<escape>")
  (fff-load-on-first-input 'repeat)
  :config
  (defvar-keymap fff-windsize-repeat-map
    :repeat t
    "H" #'windsize-left
    "L" #'windsize-right
    "J" #'windsize-down
    "K" #'windsize-up)

  (defvar-keymap fff-text-scale-repeat-map
    :repeat t
    "=" #'text-scale-increase
    "-" #'text-scale-decrease
    "0" #'fff-set-scale-to-zero
    "+" #'fff-increase-font-size
    "_" #'fff-decrease-font-size
    ")" #'fff-reset-font-size)

  (defvar-keymap fff-expand-region-repeat-map
    :repeat t
    "k" #'er/expand-region
    "j" #'er/contract-region)

  (defvar-keymap fff-paragraph-repeat-map
    :repeat t
    "[" #'evil-backward-paragraph
    "]" #'evil-forward-paragraph)

  ;; No repeat after SPC o: Emacs's own `other-window-repeat-map' would
  ;; make a following o (or O) switch windows again.
  (put 'other-window 'repeat-map nil)

  (repeat-mode +1))

(provide 'fff-emacs-evil)
