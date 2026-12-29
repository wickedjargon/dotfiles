;;; fff-emacs-settings.el --- core settings, hooks and global keybindings -*- lexical-binding: t; -*-

;;; Commentary:

;; This file replaces the old monolithic `use-package emacs' block from
;; init.el.  Each `fff-configure' block is error-isolated: if one block
;; fails, the failure is reported and the remaining blocks still run.
;;
;; This module must load before any module that loads evil (the first
;; block sets the evil-want-* options).

;;; Code:

(fff-configure
  ;; Must be set before evil loads.  Other packages may pull evil in
  ;; before `use-package evil' runs, so its :init would be too late:
  ;; these would silently have no effect.
  (setq evil-want-integration t)
  (setq evil-want-keybinding nil)
  (setq evil-undo-system 'undo-redo)
  (setq evil-want-C-u-scroll t)
  (setq evil-want-C-d-scroll t)
  (setq evil-want-fine-undo t))

;; for youtube change it to 150
;; Not `defvar', which keeps the old value on `fff-reload-config'.
(defconst fff-default-font-height 173
  "Height of the `default' face at startup, in 1/10 pt.
`fff-reset-font-size' (SPC )) goes back to it.")

(fff-configure
  (set-face-attribute 'default nil :height fff-default-font-height))

(fff-configure
  ;; hooks
  (add-hook 'prog-mode-hook #'display-line-numbers-mode)
  (add-hook 'prog-mode-hook (lambda () (setq show-trailing-whitespace t)))
  ;; (add-hook 'dired-mode-hook #'auto-revert-mode)          ;; revert dired buffers, but not buffer list buffers
  (add-hook 'prog-mode-hook #'hs-minor-mode)              ;; let me toggle shrink and expansion of code blocks
  (add-hook 'minibuffer-setup-hook #'cursor-intangible-mode)
  (add-hook 'before-save-hook #'fff-make-parent-directory) ;; save into a new directory without being asked to make it
  (add-hook 'after-save-hook #'fff-set-script-mode-after-save) ;; a new script gets its mode when saved with its #! line

  ;; Code and prose wrap long lines at word boundaries, and the wrapped
  ;; part keeps the line's indentation, as in VS Code (`fff-wrap-lines', in
  ;; fff-ui.el).  `text-mode' covers Markdown and writing email.
  ;; Everything else truncates (see `truncate-lines' below), except modes
  ;; that wrap by themselves, such as notmuch-show, and Devdocs
  ;; (fff-emacs-docs.el).
  (dolist (hook '(prog-mode-hook text-mode-hook conf-mode-hook help-mode-hook))
    (add-hook hook #'fff-wrap-lines))
  ;; These wrap too, with no indentation: ERC indents its own messages.
  (dolist (hook '(messages-buffer-mode-hook erc-mode-hook))
    (add-hook hook #'visual-line-mode))
  ;; *Messages* exists before its hook is set.
  (with-current-buffer (messages-buffer)
    (visual-line-mode 1))
  ;; So does *scratch*, which is in `fundamental-mode': that has no hook, and
  ;; Emacs sets it again after loading the config.  The commands that make
  ;; scratch buffers (fff-buffers.el) wrap theirs.
  (add-hook 'emacs-startup-hook
            (lambda ()
              (when-let* ((buffer (get-buffer "*scratch*")))
                (with-current-buffer buffer
                  (fff-wrap-lines)))))

  ;; make elpa and straight files read-only
  (add-hook 'find-file-hook
            (lambda ()
              (when (and buffer-file-name
                         (or (string-prefix-p (expand-file-name "elpa" user-emacs-directory) buffer-file-name)
                             (string-prefix-p (expand-file-name "straight" straight-base-dir) buffer-file-name)
                             (string-prefix-p (expand-file-name "~/.cargo") buffer-file-name)
                             (string-prefix-p (expand-file-name "~/.rustup") buffer-file-name)))
                (read-only-mode 1))))

  ;; confirm exit
  (add-hook 'kill-emacs-query-functions
            (lambda ()
              (yes-or-no-p "Are you sure you want to exit Emacs? "))))

(fff-configure
  ;; I don't use most emacs keybindings. unsetting many bindings here:
  ;; key bindings

  (global-unset-key (kbd "C-h ?")) ;; this allows me to use embark for entering prefix + ? to find possible completions
  (global-unset-key (kbd "C-h C-h")) ;; so C-h ? (translated to C-h C-h, see below) gets prefix help too
  (global-unset-key (kbd "M-ESC ESC"))

  ;; My Help page, instead of the HELLO file (`view-hello-file').
  (global-set-key (kbd "C-h h") #'fff-access-help)

  ;; adding a few back that I actually might use:
  (global-set-key (kbd "C-x o") #'other-window)
  (global-set-key (kbd "C-x u") #'undo)
  (global-set-key (kbd "C-y") #'yank)

  (global-set-key (kbd "M-ESC M-ESC") #'keyboard-escape-quit)           ;; I have to remap to this instead
  (global-set-key (kbd "M-u") #'universal-argument)                     ;; C-u is bound to evil-scroll-up
  (global-set-key (kbd "C-x k") #'bury-buffer)                          ;; kill buffers doesn't save memory
  (global-set-key (kbd "C-c C-p") #'consult-yank-from-kill-ring)
  (global-set-key (kbd "C-g")  #'fff-keyboard-quit-dwim)
  (global-set-key [remap list-buffers] #'ibuffer)                       ;; ibuffer is superior
  (global-set-key [remap beginning-of-line] #'beginning-of-visual-line) ;; use visual line for beginning and end of line
  (global-set-key [remap end-of-line] #'end-of-visual-line))             ;; same here.

;; Make PREFIX ? list the prefix's bindings, like PREFIX C-h.
(fff-configure
  (defun fff-question-as-help (_prompt)
    "Treat ? as C-h when it follows a prefix key and is otherwise unbound."
    (let* ((keys (this-single-command-keys))
           (prefix (and (> (length keys) 1) (seq-subseq keys 0 -1))))
      (if (and prefix
               (keymapp (key-binding prefix))
               (not (key-binding keys)))
          (vector help-char)
        [??])))
  (define-key key-translation-map [??] #'fff-question-as-help))

(fff-configure
  ;; backup and auto save
  (setq version-control t)
  (setq vc-make-backup-files t)
  (setq delete-old-versions t)
  (setq kept-new-versions 10)
  (setq kept-old-versions 10)
  (setq auto-save-no-message nil)
  (setq auto-save-file-name-transforms
        `((".*" ,(expand-file-name "auto-save-list/" user-emacs-directory) t)))
  (setq backup-directory-alist
        `(("." . ,(expand-file-name "backups/" user-emacs-directory))))
  (setq create-lockfiles nil))                            ;; no .#file lockfile litter

(fff-configure
  ;; kill ring and clipboard
  ;; Text copied in another program goes into the kill ring before an
  ;; Emacs kill or yank replaces the clipboard, so it is not lost.
  (setq save-interprogram-paste-before-kill t)
  ;; Killing the same text twice in a row adds one entry, not two.
  (setq kill-do-not-save-duplicates t))

(fff-configure
  (setq custom-safe-themes t)                             ;; make all themes safe
  (setq inhibit-startup-message t)                        ;; no splash screen
  (setq use-short-answers t)                              ;; just type `y`, not `yes`
  ;; In a y/n prompt SPC also means yes, and SPC is the leader key: a
  ;; stray press would confirm.  Now it gets "Please answer y or n", as
  ;; any other key does.
  (define-key y-or-n-p-map (kbd "SPC") #'ignore)
  (setq compilation-always-kill t)                        ;; a new build stops the one still running, without asking
  (blink-cursor-mode -1)                                  ;; don't blink my cursor
  (set-default 'truncate-lines t)                         ;; long lines run off the edge (Dired, lists, logs...); code and prose wrap instead
  (setq custom-file (locate-user-emacs-file "custom.el")) ;; separate custom.el file
  (when (file-exists-p custom-file) (load custom-file))   ;; when it exists, load it
  (setq initial-scratch-message "")                       ;; no message on scratch buffer
  (setq auth-source-save-behavior nil)                    ;; don't prompt to save auth info in home dir
  (setq-default tab-width 4)                              ;; I prefer a tab length of 4, not 8
  (setq-default indent-tabs-mode nil)                     ;; Use spaces instead of tabs

  (setq disabled-command-function nil)                    ;; enable all disabled commands
  (setq ring-bell-function 'ignore)                       ;; don't ring my bell
  (setq sentence-end-double-space nil)                    ;; sentence ends with one space, not two
  (setq yank-excluded-properties t)                       ;; don't copy text with syntax highlighting
  (setq server-client-instructions "")

  (setq frame-resize-pixelwise t)                         ;; cover the whole screen when maximized
  (setq use-dialog-box nil)
  (setq-default fill-column 100)
  (setq suggest-key-bindings nil)                         ;; don't display key bindings suggestions when I run M-x commands
  (setq safe-local-variable-values
        '((checkdoc-package-keywords-flag)
          (checkdoc-minor-mode . t)))                      ;; don't prompt me about unsafe local variables
  (setq vc-follow-symlinks t)                              ;; stop prompting me about whether I want to follow symlinks


  ;; (setq warning-minimum-level :emergency)                  ;; Set the minimum level of warnings to display.
  (setq initial-major-mode 'fundamental-mode)              ;; I prefer this as the mode for scratch buffers
  (setq require-final-newline nil)                         ;; don't add a new line to the bottom of the file

  ;; prevent active process when closing a shell like eshell:
  (setq kill-buffer-query-functions (delq 'process-kill-buffer-query-function kill-buffer-query-functions))

  ;; Nothing in the echo area at startup.  The startup time is in the
  ;; home page (fff-lisp/fff-home.el).
  (defun display-startup-echo-area-message ()
    nil)

  ;; Do not allow the cursor in the minibuffer prompt
  (setq minibuffer-prompt-properties
        '(read-only t cursor-intangible t face minibuffer-prompt))

  ;; all the builtin themes suck except for modus themes. remove all of them except modus themes.
  (advice-add 'custom-available-themes :filter-return
              (lambda (themes)
                (seq-remove (lambda (theme)
                              (member theme '(adwaita deeper-blue dichromacy leuven-dark
                                                      leuven light-blue manoj-dark misterioso
                                                      tango-dark tango tsdh-dark tsdh-light
                                                      wheatgrass whiteboard wombat)))
                            themes))))

(fff-configure
  ;; Disable package.el commands — this config uses straight.el.
  ;; Advice (unlike redefining the functions) survives package.el loading.
  (defun fff-package-el-disabled (&rest _)
    "Refuse to run package.el commands; this config uses straight.el."
    (interactive)
    (user-error "package.el is disabled — use straight.el (see fff-open-straight-repo, emsync)"))

  (dolist (cmd '(package-install package-list-packages list-packages package-refresh-contents))
    (advice-add cmd :override #'fff-package-el-disabled)))

(fff-configure
  ;; Focus new windows: when one of these buffers is displayed, move the
  ;; cursor to its window.  The rule keys on which buffer appears, not
  ;; on which command ran.
  (add-to-list 'display-buffer-alist
               '((or (derived-mode . occur-mode)
                     (derived-mode . grep-mode)
                     (derived-mode . compilation-mode)
                     (derived-mode . diff-mode)
                     (derived-mode . devdocs-mode)
                     (derived-mode . Buffer-menu-mode)
                     "\\`\\*VC-history\\*\\'"
                     "\\`\\*Flymake diagnostics")
                 nil
                 (body-function . select-window)))

  ;; Full screen: a buffer whose command does not choose its own placement
  ;; (help, grep, compilation, occur...) is shown in the current window
  ;; instead of a split, which is too cramped at a large font.  From the
  ;; minibuffer it still splits, since the minibuffer cannot show it.
  (setq display-buffer-base-action
        '((display-buffer-reuse-window display-buffer-same-window)))

  ;; Prefer splitting on the right (e.g. `find-file-other-window').  For
  ;; the time being I need a large font size to see, which leaves the
  ;; frame only ~118 columns wide.  That is under the default threshold
  ;; of 160, so Emacs would split below instead.
  (setq split-width-threshold 100)

  ;; `split-window-below'/`split-window-right' never go through
  ;; `display-buffer', so remap their keys to focusing wrappers
  ;; (fff-buffers.el) instead.  Programmatic callers still get the
  ;; stock non-focusing commands.
  (global-set-key [remap split-window-below] #'fff-split-window-below-and-focus)
  (global-set-key [remap split-window-right] #'fff-split-window-right-and-focus))

;;; TTY Key Alternatives

;; Terminals cannot send keys like C-; or C-<return>.  Each entry below
;; gives such a GUI key a terminal alternative.  The alternatives are
;; bound in GUI frames too, beside the GUI keys, so the same keys work
;; everywhere.  The same table sets the bindings and is shown by
;; `fff-tty-keys-show', so the cheat sheet cannot drift from what is
;; bound.
;;
;; Entry keys:
;;   :gui      GUI key, or nil when the binding exists only in a tty
;;   :tty      terminal alternative, bound in every frame
;;   :command  command bound to :tty
;;   :map      keymap symbol (default `global-map')
;;   :state    evil state or list of states: bind with `evil-define-key'
;;   :after    feature that defines :map
;;   :set      variable set to the list of :gui and :tty, instead of
;;             binding a key
;;   :value    non-nil: bind to the value of :command, not the symbol
;;   :desc     text shown instead of :command

;; A constant, so that `fff-reload-config' takes the table as it now is:
;; `defvar' keeps the value a variable already has.
(defconst fff-tty-keys
  '((:gui "C-;" :tty "M-;" :command iedit-mode)
    (:gui "C-'" :tty "M-'" :command hippie-expand
     :map evil-insert-state-map :after evil)
    (:gui "C-/" :tty "M-/" :command fff-comment
     :map evil-normal-state-map :after evil)
    (:gui "C-/" :tty "M-/" :command fff-comment
     :map evil-insert-state-map :after evil)
    (:gui "C-/" :tty "M-/" :command fff-comment
     :map evil-visual-state-map :after evil)
    ;; Most terminals (kmscon, Alacritty without the Kitty protocol) send
    ;; C-/ as C-_, which is `undo' globally.  Evil undoes with u.
    (:gui "C-/" :tty "C-_" :command fff-comment
     :map evil-normal-state-map :after evil)
    (:gui "C-/" :tty "C-_" :command fff-comment
     :map evil-insert-state-map :after evil)
    (:gui "C-/" :tty "C-_" :command fff-comment
     :map evil-visual-state-map :after evil)
    (:gui "C-<backspace>" :tty "M-DEL" :command fff-delete-till-beginning-of-line
     :map evil-normal-state-map :after evil)
    (:gui "C-<backspace>" :tty "M-DEL" :command fff-delete-till-beginning-of-line
     :map evil-insert-state-map :after evil)
    (:gui "<backspace>" :tty "DEL" :command delete-char
     :map evil-visual-state-map :after evil)
    (:gui "C-S-o" :tty "C-M-o" :command evil-jump-backward
     :map evil-normal-state-map :after evil)
    (:gui "C-SPC" :tty "C-@" :command fff-leader-key-binding :value t
     :map fff-leader-mode-map :state (insert emacs) :after fff-emacs-evil
     :desc "leader key (fff-leader-map)")
    (:gui nil :tty "ESC ESC <escape>" :command evil-normal-state
     :map evil-insert-state-map :after evil)
    (:gui "C-<backspace>" :tty "M-DEL" :command vertico-directory-up
     :map vertico-map :after vertico)
    (:gui "C-<return>" :tty "M-\\" :set consult-preview-key :after consult
     :desc "consult: preview candidate")
    (:gui "S-<return>" :tty "M-RET" :command fff-dired-open-other-window-no-focus
     :map dired-mode-map :state normal :after dired)
    (:gui "S-<return>" :tty "M-\\" :command fff-dired-open-other-window-no-focus
     :map dired-mode-map :after dired)
    (:gui "C-<return>" :tty "M-\\" :command sly-eval-print-last-expression
     :map lisp-mode-map :after lisp-mode))
  "GUI keys that terminals cannot send, and their tty alternatives.
See the comment above this variable for the entry format.")

(defun fff-tty-keys--apply (entry)
  "Bind or set the tty alternative described by ENTRY."
  (let ((tty (plist-get entry :tty))
        (var (plist-get entry :set)))
    (if var
        (set var (delq nil (list (plist-get entry :gui) tty)))
      (let ((map (symbol-value (or (plist-get entry :map) 'global-map)))
            (state (plist-get entry :state))
            (def (if (plist-get entry :value)
                     (symbol-value (plist-get entry :command))
                   (plist-get entry :command))))
        (if state
            (evil-define-key* state map (kbd tty) def)
          (define-key map (kbd tty) def))))))

;; Applied after init, so that entries for a mode run after the
;; bindings evil-collection makes when that mode loads.  That hook does
;; not run again on a reload: `fff-reload-config' calls this itself,
;; after every file is loaded.
(defun fff-tty-keys--apply-all ()
  "Bind or set every tty alternative in `fff-tty-keys'."
  (dolist (entry fff-tty-keys)
    (if-let* ((feature (plist-get entry :after)))
        (with-eval-after-load feature (fff-tty-keys--apply entry))
      (fff-tty-keys--apply entry))))

(add-hook 'after-init-hook #'fff-tty-keys--apply-all)

(defun fff-tty-keys--where (entry)
  "Describe where ENTRY is bound, for `fff-tty-keys-show'."
  (let ((state (plist-get entry :state))
        (map (plist-get entry :map)))
    (cond ((plist-get entry :set) (format "variable %s" (plist-get entry :set)))
          (t (string-join
              (delq nil (list (and map (symbol-name map))
                              (and state (format "%s state"
                                                 (mapconcat #'symbol-name
                                                            (ensure-list state)
                                                            "/")))))
              ", ")))))

(defun fff-tty-keys-show ()
  "Show the GUI keys and their tty alternatives in a table."
  (interactive)
  (with-current-buffer (get-buffer-create "*TTY keys*")
    (tabulated-list-mode)
    (setq tabulated-list-format [("GUI key" 16 t)
                                 ("TTY key" 18 t)
                                 ("Command" 38 t)
                                 ("Where" 0 t)])
    (setq tabulated-list-entries
          (seq-map-indexed
           (lambda (entry i)
             (list i (vector (or (plist-get entry :gui) "—")
                             (plist-get entry :tty)
                             (or (plist-get entry :desc)
                                 (symbol-name (plist-get entry :command)))
                             (or (fff-tty-keys--where entry) ""))))
           fff-tty-keys))
    (tabulated-list-init-header)
    (tabulated-list-print)
    (pop-to-buffer (current-buffer))))

(provide 'fff-emacs-settings)
