;;; fff-emacs-ide.el --- diagnostics, LSP, code navigation, editing aids -*- lexical-binding: t; -*-

;;; Commentary:

;; Extracted from init.el.  Loaded via `fff-require' in init.el, so an
;; error in this file is reported but does not stop the rest of init.

;;; Code:

;;; Diagnostics / LSP

(use-package flymake
  :ensure nil
  :defer t
  ;; run this in all programming modes except emacs lisp mode
  :hook (prog-mode . (lambda ()
                       (unless (derived-mode-p 'emacs-lisp-mode)
                         (flymake-mode +1)))))

;; Flymake runs its checkers, Eglot's among them, only in files Emacs
;; trusts (Debian's Emacs 30.1 since 1:30.1+1-6+deb13u3): elsewhere the
;; server connects but no error is shown, and *Messages* says "Disabling
;; eglot-flymake-backend in FILE (untrusted content)".  Every file is
;; trusted here, so that no list of directories has to be kept.  The
;; price: Emacs may run code found in any file it opens (expanding the
;; macros of an Emacs Lisp file from someone else, for one).
(setq trusted-content :all)

;; rust-ts-mode adds its own Flymake backend (clippy-driver).  Eglot
;; replaces it with rust-analyzer's diagnostics as soon as it connects;
;; a clippy run still in flight then reports to a Flymake that has
;; forgotten it: "Can't find state for rust-ts-flymake".  So it never
;; starts here.
(add-hook 'rust-ts-mode-hook
          (lambda ()
            (remove-hook 'flymake-diagnostic-functions #'rust-ts-flymake t)))

;; rustc and cargo errors in a compilation buffer link to the code.
;; They print "error[E0308]: ..." and the place on the next line, as
;; "  --> src/main.rs:11:34"; a panic prints "thread 'main' panicked at
;; src/main.rs:4:21:".  Emacs 30 has no pattern for either (rust-mode
;; adds its own, but this config uses the built-in rust-ts-mode).
;; These two are copied from Emacs's development version, and are not
;; added where Emacs has them already.
;;
;; The first matches two lines.  Emacs reads a build's output in pieces
;; and may look for errors between two of them: when a piece ends
;; between the two lines, that error gets no link.  The third pattern is
;; for those: the "-->" line alone, as an error, since its first line,
;; which says error, warning or note, was not seen with it.  A pattern
;; skips text an earlier one has matched, so it does nothing otherwise.
(with-eval-after-load 'compile
  (unless (assq 'rust compilation-error-regexp-alist-alist)
    (add-to-list
     'compilation-error-regexp-alist-alist
     `(rust
       ,(rx bol
            (* " ")
            (or (group-n 1 "error") (group-n 2 "warning") (group-n 3 "note"))
            (? "[" (+ (in "A-Z" "0-9")) "]") ":" (* nonl)
            "\n" (+ " ") "-->"
            " " (group-n 4 (+ nonl))        ; file
            ":" (group-n 5 (+ (in "0-9")))  ; line
            ":" (group-n 6 (+ (in "0-9")))) ; column
       4 5 6 (2 . 3)
       nil
       (1 compilation-error-face)
       (2 compilation-warning-face)
       (3 compilation-info-face)))
    ;; In front of the `gnu' pattern, which would match these lines first.
    (add-to-list 'compilation-error-regexp-alist 'rust))
  (unless (assq 'rust-panic compilation-error-regexp-alist-alist)
    (add-to-list
     'compilation-error-regexp-alist-alist
     `(rust-panic
       ,(rx bol
            (opt "    ")                ; cargo-nextest indents its output
            "thread '" (+ nonl) "' " (? "(" (+ digit) ") ")
            (group-n 1 "panicked" ) " at"
            " " (group-n 2 (+ nonl))  ; file
            ":" (group-n 3 (+ digit)) ; line
            ":" (group-n 4 (+ digit)) ; column
            ":" eol)
       2 3 4 nil
       nil
       (1 compilation-error-face)))
    (add-to-list 'compilation-error-regexp-alist 'rust-panic))
  ;; Three more, after rust-mode (rust-compile.el), all as notes: the
  ;; "::: file:line:col" line of an error that points into a second
  ;; file, the "at file:line:col" lines of a backtrace, and the
  ;; "[file:line:col]" that dbg! prints.  Two are narrower than
  ;; rust-mode's: no "(" in a backtrace's file, which a Node.js trace
  ;; has ("at f (file.js:1:2)"), and only .rs files for dbg!, so that a
  ;; time in a log, as "[12:30:05]", is not a link.
  (let ((place ":\\([0-9]+\\):\\([0-9]+\\)\\)"))
    (dolist (entry
             `((rustc-colon ,(concat "^ *::: \\(\\([^\n]+\\)" place) 2 3 4 0 1)
               (rustc-backtrace ,(concat "^ +at \\(\\([^\n(]+\\)" place) 2 3 4 0 1)
               (rust-dbg! ,(concat "\\[\\(\\([^]\n]+\\.rs\\)" place "\\]")
                          2 3 4 0 1)))
      (unless (assq (car entry) compilation-error-regexp-alist-alist)
        (add-to-list 'compilation-error-regexp-alist-alist entry)
        (add-to-list 'compilation-error-regexp-alist (car entry)))))
  (add-to-list
   'compilation-error-regexp-alist-alist
   `(fff-rust-arrow
     ,(rx bol (+ " ") "-->"
          " " (group-n 1 (+ nonl))        ; file
          ":" (group-n 2 (+ (in "0-9")))  ; line
          ":" (group-n 3 (+ (in "0-9")))  ; column
          eol)
     1 2 3))
  ;; After `rust', so in the list after it: at the end.
  (add-to-list 'compilation-error-regexp-alist 'fff-rust-arrow t))

;; cargo names files from the directory of Cargo.toml (of the
;; workspace's, in a workspace), wherever it is run.  A build started
;; from src/ would link to src/src/main.rs.  So a file not found from
;; the build's directory is also looked for from each directory above
;; that has a Cargo.toml, the nearest first.
(defun fff-compilation-search-cargo-roots ()
  "Add the Cargo.toml directories above to `compilation-search-path'."
  (unless (file-remote-p default-directory)
    (let ((dir default-directory) roots)
      (while (and dir (setq dir (locate-dominating-file dir "Cargo.toml")))
        (push (expand-file-name dir) roots)
        (let ((parent (file-name-directory (directory-file-name dir))))
          (setq dir (and (not (equal parent dir)) parent))))
      (when roots
        (setq-local compilation-search-path
                    (append compilation-search-path (nreverse roots)))))))
(add-hook 'compilation-mode-hook #'fff-compilation-search-cargo-roots)

(use-package eglot
  :ensure nil
  :hook ((rust-ts-mode
          c-ts-mode c++-ts-mode
          c-mode c++-mode
          csharp-mode
          typescript-ts-mode tsx-ts-mode
          js-ts-mode js-mode
          python-mode python-ts-mode
          d-mode
          go-ts-mode
          java-mode java-ts-mode) . eglot-ensure)
  :init
  (setq eglot-ignored-server-capabilities
        '(:inlayHintProvider
          :documentHighlightProvider))
  :config
  (add-to-list 'eglot-server-programs
               '(csharp-mode . ("csharp-ls"))))

(defvar fff-treesit-langs '(rust go gomod typescript tsx)
  "Languages whose files open in their built-in -ts-mode.
No classic major mode is installed for these, so they need their
tree-sitter grammar: `emsync install` reads this list
and installs the missing ones.")

(use-package treesit-auto :straight t
  :defer t
  :init
  (fff-load-on-first-file 'treesit-auto)
  :config
  (treesit-auto-add-to-auto-mode-alist fff-treesit-langs)
  (global-treesit-auto-mode t))

(add-hook 'emacs-startup-hook
          (lambda ()
            (when-let* ((missing (seq-remove #'treesit-language-available-p
                                             fff-treesit-langs)))
              (display-warning
               'fff
               (format "tree-sitter grammar(s) not installed: %s\nInstall them with:\n  emsync install"
                       (mapconcat #'symbol-name missing " "))))))

(use-package editorconfig
  :ensure nil
  :defer t
  :hook (fff-first-file . editorconfig-mode))

;;; Code Navigation

(use-package imenu
  :ensure nil
  :defer t
  :init
  (setq imenu-auto-rescan t))

;; jump to definition without ctags in many supported languages
;; Loaded by the first jump: `dumb-jump-xref-activate' is autoloaded.
(use-package dumb-jump :straight t
  :defer t
  :init
  (setq dumb-jump-force-searcher 'rg)
  (setq dumb-jump-prefer-searcher 'rg)
  (add-hook 'xref-backend-functions #'dumb-jump-xref-activate)
  ;; Disable aggressive mode to prevent overly broad searches
  (setq dumb-jump-aggressive nil)
  :config
  ;; Limit the search scope when not in a project.
  (defun fff-dumb-jump-get-project-root (&rest _)
    "Replacement for dumb-jump's project detection.
Return the root of the project.el project, or outside a project the
directory of the current file, so the search stays in that directory."
    (or (when-let* ((proj (project-current nil)))
          (project-root proj))
        (file-name-directory (or buffer-file-name default-directory))))

  ;; Replaces dumb-jump's own detection entirely.
  (advice-add 'dumb-jump-get-project-root :override #'fff-dumb-jump-get-project-root))

;;; Editing Aids

(use-package expand-region :straight t :defer t)

(use-package edit-indirect :straight t :defer t
  :config
  ;; In the buffer that holds one code block of a Markdown file, C-c c
  ;; and SPC c c run the code.  edit-indirect has no mode of its own:
  ;; `edit-indirect--overlay' is what it registers as its minor mode.
  (fff-set-run-key 'edit-indirect--overlay edit-indirect-mode-map
                   #'quickrun)
  ;; Its C-c ', C-c C-k and C-x C-s, under the leader: SPC c ', SPC c k
  ;; and SPC x s.
  (fff-leader-set-key-for-mode 'edit-indirect--overlay "c '"
                               #'edit-indirect-commit)
  ;; C-c k goes with SPC c k, as every C-c KEY does with its SPC c KEY.
  (keymap-set edit-indirect-mode-map "C-c k" #'edit-indirect-abort)
  (fff-leader-set-key-for-mode 'edit-indirect--overlay "c k"
                               #'edit-indirect-abort)
  (fff-leader-set-key-for-mode 'edit-indirect--overlay "x s"
                               #'edit-indirect-save))

;; just ry adding text to the immediate left of a
;; ( in a multi-line lisp expression and you'll see what it does
(use-package aggressive-indent
  :straight t
  :hook
  ((emacs-lisp-mode lisp-mode lisp-interaction-mode) . aggressive-indent-mode))

;; sets indentation variables
(use-package dtrt-indent :straight t :defer t
  :hook (prog-mode . dtrt-indent-mode)
  :config
  ;; run `dtrt-indent-try-set-offset` whenever running a function that changes the indentation
  (dolist (fn '(eglot-format-buffer
                eglot-format-region
                indent-region
                tabify
                untabify))
    (advice-add fn :after (lambda (&rest _args)
                            (when (called-interactively-p 'any)
                              (dtrt-indent-try-set-offset))))))

(provide 'fff-emacs-ide)
