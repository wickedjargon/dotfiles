;;; fff-emacs-completion.el --- minibuffer/in-buffer completion, snippets -*- lexical-binding: t; -*-

;;; Commentary:

;; Extracted from init.el.  Loaded via `fff-require' in init.el, so an
;; error in this file is reported but does not stop the rest of init.

;;; Code:

;;; Incremental Completion

(defvar fff-completion-source-properties nil
  "Completion properties saved by `corfu-move-to-minibuffer'.")

;; A minibuffer opened from inside another shows its depth before the
;; prompt, as stock Emacs does: "[2] Find file: ".
(add-hook 'fff-first-input-hook #'minibuffer-depth-indicate-mode)

(use-package vertico :straight t :defer t
  :init
  (setq enable-recursive-minibuffers t)
  (fff-load-on-first-input 'vertico)
  :config
  (vertico-mode +1)
  (defun fff-vertico-describe-candidate ()
    "Show docs for the current candidate, keeping the minibuffer open."
    (interactive)
    (let* ((cand (vertico--candidate))
           ;; Set by `corfu-move-to-minibuffer' (e.g. for Eglot completions).
           (doc-fn (plist-get fff-completion-source-properties :company-doc-buffer)))
      (if doc-fn
          ;; The backend may need the original string with its text properties.
          (let* ((all (all-completions "" minibuffer-completion-table
                                       minibuffer-completion-predicate))
                 (buf (with-current-buffer
                          (window-buffer (minibuffer-selected-window))
                        (funcall doc-fn (or (car (member cand all)) cand)))))
            (if buf
                (display-buffer buf)
              (message "No documentation for %s" cand)))
        (let ((category (completion-metadata-get
                         (completion-metadata
                          (buffer-substring (minibuffer-prompt-end) (point))
                          minibuffer-completion-table
                          minibuffer-completion-predicate)
                         'category))
              (sym (intern-soft cand)))
          (unless sym
            (user-error "No documentation for %s" cand))
          ;; Keep focus in the minibuffer despite `help-window-select'.
          (let ((help-window-select nil))
            (pcase category
              ('command (describe-command sym))
              ('function (describe-function sym))
              ('variable (describe-variable sym))
              ('face (describe-face sym))
              (_ (describe-symbol sym))))))))

  (define-key vertico-map (kbd "C-h") #'fff-vertico-describe-candidate)
  (define-key vertico-map (kbd "C-c d") 'vertico-exit-input)
  (define-key vertico-map (kbd "C-<backspace>") 'vertico-directory-up)
  (define-key minibuffer-local-map (kbd "C-c C-o") 'embark-collect))

(use-package vertico-prescient :straight t
  :after vertico
  :config
  (setq prescient-filter-method  '(literal regexp initialism))
  (vertico-prescient-mode +1)
  ;; List buffers in Emacs's own buffer-list order instead of prescient's,
  ;; so `bury-buffer' moves a buffer to the bottom of `switch-to-buffer'.
  ;; After the mode is enabled, since enabling it rewrites this variable.
  (add-to-list 'completion-category-overrides
               '(buffer (display-sort-function . identity))))

(use-package marginalia
  :straight t
  :defer t
  :init
  (defun fff-marginalia-annotate-command-keybinding (cand)
    "Return only the keybinding for command CAND, styled with a custom face."
    (when-let* ((cmd (intern-soft cand)))
      (when (commandp cmd)
        (let ((keys (where-is-internal cmd nil t)))
          (when keys
            (propertize
             (format " (%s)" (key-description keys))
             'face 'font-lock-comment-face))))))

  ;; M-x shows only a command's key binding, no documentation.
  ;; Variables (C-h v) keep Marginalia's value and documentation.
  ;; Nothing else (files, buffers, bookmarks...) is annotated.
  (setq marginalia-annotators
        '((command fff-marginalia-annotate-command-keybinding)
          (variable marginalia-annotate-variable)
          (t nil)))
  (fff-load-on-first-input 'marginalia)
  :config
  (marginalia-mode +1))

;; Loaded by the first consult command.
(use-package consult :straight t :defer t
  :init
  (setq consult-preview-key "C-<return>"))

(use-package corfu
  :straight t
  :hook (corfu-mode . corfu-popupinfo-mode)
  :init
  (fff-load-on-first-input 'corfu)
  ;; Code, prose, and plain buffers such as *scratch*.
  (setq global-corfu-modes '(prog-mode text-mode fundamental-mode))
  (setq corfu-auto t
        corfu-auto-prefix 3
        corfu-quit-no-match t
        corfu-preview-current nil
        corfu-count 5
        corfu-popupinfo-delay nil)
  :config
  (require 'corfu-popupinfo)
  (global-corfu-mode +1)

  (defun corfu-move-to-minibuffer ()
    (interactive)
    (pcase completion-in-region--data
      (`(,beg ,end ,table ,pred ,extras)
       (let ((completion-extra-properties extras)
             (fff-completion-source-properties extras)
             completion-cycle-threshold completion-cycling)
         (consult-completion-in-region beg end table pred)))))

  (keymap-set corfu-map "C-c C-o" #'corfu-move-to-minibuffer)
  (add-to-list 'corfu-continue-commands #'corfu-move-to-minibuffer)

  (defun fff-corfu-documentation ()
    "Show the selected candidate's documentation.
In a GUI frame, toggle the popup.  A tty frame cannot show the popup
(Emacs 30 has no tty child frames), so show the documentation in a
buffer in a window below the code; C-M-v scrolls it.  (A side window
on the right squeezed the corfu popup.)  The placement applies to
whatever buffer the completion source returns (\" *corfu-info*\" for
Emacs Lisp, \" *eglot doc*\" for eglot, ...), not to one buffer name.  Not
`corfu--popup-support-p': corfu-terminal makes that true in a tty."
    (interactive)
    (if (or (display-graphic-p) (featurep 'tty-child-frames))
        (corfu-popupinfo-toggle)
      (let ((display-buffer-overriding-action
             '((display-buffer-below-selected) (window-height . 0.4))))
        (call-interactively #'corfu-info-documentation))))
  (add-to-list 'corfu-continue-commands #'fff-corfu-documentation)

  ;; Bind C-h in Corfu's maps
  (keymap-set corfu-map "C-h" #'fff-corfu-documentation)
  (keymap-set corfu-popupinfo-map "C-h" #'fff-corfu-documentation)

  ;; Ensure C-h is not intercepted by Evil insert state while the popup is active.
  (with-eval-after-load 'evil
    (evil-make-intercept-map corfu-map 'insert)))

;; Drop in Emacs 31: terminal frames get child frames there, and Corfu uses
;; them, so its popup works in a terminal without this.
(use-package corfu-terminal
  :straight t
  :after corfu
  :config
  (unless (display-graphic-p)
    (corfu-terminal-mode +1)))

(use-package corfu-prescient
  :straight t
  :after corfu
  :config
  (corfu-prescient-mode +1)
  (prescient-persist-mode +1))

;; File paths complete everywhere: start typing /home/ff/...  Words from
;; open buffers complete only in code, or they would pop up in prose.
(use-package cape
  :straight t
  :defer t                              ; its capfs are autoloaded
  :init
  (defun fff-complete-file ()
    "Complete a file path with `cape-file', but not after a double slash.
Cape reads the // of https:// or of a code comment as the root
directory.  file:// links still complete."
    (unless (save-excursion
              (let ((end (point)))
                (skip-chars-backward "^ \t\n\"'`()<>[]{}")
                (and (not (looking-at-p "file:"))
                     (search-forward "//" end t))))
      (cape-file)))
  (add-hook 'completion-at-point-functions #'fff-complete-file)
  (defun fff-complete-words ()
    "Complete words from open buffers here, after everything else."
    (add-hook 'completion-at-point-functions #'cape-dabbrev 90 t))
  (add-hook 'prog-mode-hook #'fff-complete-words)
  ;; Emacs 30 puts dictionary words first in Text mode, ahead of paths.
  (setq text-mode-ispell-word-completion nil))

;; TODO: use embark-target-finders to add a new type for youtube urls.
(use-package embark
  :straight t
  :defer t
  :bind*
  (("C-c e" . embark-act))
  :init
  ;; Not `bind*': a C-h prefix there would shadow C-h in the minibuffer.
  (global-set-key [remap describe-bindings] #'embark-bindings)
  (setq prefix-help-command #'embark-prefix-help-command)
  (setq embark-prompter #'embark-completing-read-prompter)
  (setq embark-indicators '(embark--vertico-indicator))
  :config
  (add-to-list 'display-buffer-alist
               '("\\`\\*Embark Collect \\(Live\\|Completions\\)\\*"
                 nil
                 (window-parameters (mode-line-format . none))))

  ;; Existing actions
  (define-key embark-file-map (kbd "o") #'fff-open-with)

  ;; Open in Firefox (URL or file)
  (defun fff-open-in-firefox (target)
    (interactive "sOpen in Firefox: ")
    (start-process "firefox" nil "firefox" "--new-window" target))

  (define-key embark-url-map (kbd "b") #'fff-open-in-firefox)
  (define-key embark-file-map (kbd "b") #'fff-open-in-firefox)

  ;; NEW: manual open-with program (final, fixed version)
  (defun fff-open-with-program (file)
    "Prompt for any program and open FILE with it.
Supports arguments and GUI programs. Expands path to avoid doubling."
    (interactive "fFile: ")
    (let* ((file (expand-file-name file)) ;; <-- fix path here
           (input (read-shell-command "Open with program: "))
           (parts (split-string-and-unquote input))
           (prog  (car parts))
           (args  (cdr parts))
           (exe   (executable-find prog)))
      (unless exe
        (user-error "Program not found: %s" prog))
      ;; Add file at the end
      (apply #'start-process prog nil exe (append args (list file)))))


  ;; Add it under "p" in Embark file actions
  (define-key embark-file-map (kbd "p") #'fff-open-with-program)

  ;; DEFAULT DWIM ACTIONS
  (setf (alist-get 'file embark-default-action-overrides)
        #'fff-open-with)

  (setf (alist-get 'url embark-default-action-overrides)
        #'fff-open-in-firefox))

(use-package embark-consult :straight t :defer t)

;;; Snippets

(use-package hippie-exp :ensure nil :defer t
  :init
  (setq hippie-expand-try-functions-list
        '(try-expand-dabbrev
          try-complete-file-name-partially
          try-complete-file-name try-expand-all-abbrevs try-expand-list
          try-expand-line try-expand-dabbrev-all-buffers
          try-expand-dabbrev-from-kill
          try-complete-lisp-symbol-partially try-complete-lisp-symbol)))

;; For Eglot only: a language server sends completions such as `for',
;; `match' and `println!' as snippets with blanks to fill in, and Eglot
;; asks for them, and expands them, only when yasnippet is installed.
;; It turns `yas-minor-mode' on by itself in the buffers it manages, so
;; there is no hook here, and there are no snippets of our own.
(use-package yasnippet :straight t :defer t)

(provide 'fff-emacs-completion)
