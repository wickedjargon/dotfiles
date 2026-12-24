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

;; Embark is used for one job here: act on the file or URL at point (or
;; the minibuffer candidate) without copying it into a prompt.  Actions
;; are picked by name in the minibuffer, so they have no keys.  To add
;; one, put a command, or a function of one string, in the lists below.
(use-package embark
  :straight t
  :defer t
  :bind*
  (("C-c e" . embark-act))
  :init
  ;; Not `bind*': a C-h prefix there would shadow C-h in the minibuffer.
  (global-set-key [remap describe-bindings] #'embark-bindings)
  (setq prefix-help-command #'embark-prefix-help-command)
  (setq embark-prompter #'fff-embark-prompter)
  (setq embark-indicators '(embark--vertico-indicator))
  ;; Embark loads embark-org along with Org.  It adds menus for headings,
  ;; tables, source blocks and so on, and fails on the short
  ;; `embark-target-finders' below.  Claiming it is loaded keeps it out;
  ;; `fff-embark-target-org-link' covers links.
  (provide 'embark-org)
  :config
  (add-to-list 'display-buffer-alist
               '("\\`\\*Embark Collect \\(Live\\|Completions\\)\\*"
                 nil
                 (window-parameters (mode-line-format . none))))

  ;;;; Menu

  (defun fff-embark-menu (&rest actions)
    "Return a keymap listing ACTIONS in order, for `embark-keymap-alist'.
Embark wants keymaps, so each action is bound to a made-up event that
no key can send."
    (cons 'keymap (mapcar (lambda (action) (cons action action)) actions)))

  (defun fff-embark-prompter (keymap _update &optional _no-default)
    "Choose an action in KEYMAP by name, default action first, without keys."
    (let* ((actions (delete-dups
                     (mapcar (lambda (item) (nth 2 item))
                             (car (embark--formatted-bindings keymap)))))
           (default (lookup-key keymap "\r"))
           (actions (if (memq default actions)
                        (cons default (remq default actions))
                      actions))
           (names (mapcar #'embark--command-name actions))
           (choice (completing-read
                    "Action: "
                    (completion-table-with-metadata
                     names '((display-sort-function . identity)
                             (cycle-sort-function . identity)))
                    nil t nil 'embark--prompter-history (car names))))
      (nth (seq-position names choice) actions)))

  (defvar fff-embark-file-map
    (fff-embark-menu #'fff-embark-open
                     #'find-file-other-window
                     #'embark-dired-jump
                     #'fff-open-with-program
                     #'fff-embark-browse-file
                     #'fff-embark-sudo-edit
                     #'embark-copy-as-kill))

  (defvar fff-embark-url-map
    (fff-embark-menu #'browse-url
                     #'eww
                     #'fff-embark-play-url
                     #'fff-embark-clone
                     #'fff-embark-download-url
                     #'embark-copy-as-kill))

  ;; Every other minibuffer candidate: commands, buffers, symbols...
  (defvar fff-embark-other-map
    (fff-embark-menu #'embark-copy-as-kill #'embark-insert))

  (setq embark-keymap-alist
        '((file fff-embark-file-map)
          (url fff-embark-url-map)
          (t fff-embark-other-map)))

  (setf (alist-get 'file embark-default-action-overrides) #'fff-embark-open)
  (setf (alist-get 'url embark-default-action-overrides) #'browse-url)

  ;;;; Targets

  (defun fff-embark-target-org-link ()
    "Target the web or file link at point in Org, also on its description."
    (when (derived-mode-p 'org-mode)
      (when-let* ((link (org-element-lineage (org-element-context) '(link) t))
                  (type (org-element-property :type link))
                  (target (cond
                           ((member type '("http" "https"))
                            (cons 'url (org-element-property :raw-link link)))
                           ((equal type "file")
                            (cons 'file (expand-file-name
                                         (org-element-property :path link)))))))
        `(,(car target) ,(cdr target)
          ,(org-element-property :begin link)
          . ,(- (org-element-property :end link)
                (or (org-element-property :post-blank link) 0))))))

  (defun fff-embark-target-home-item ()
    "Target the file of the home page item at point.
The page shows labels such as ~ › d › books, not paths."
    (when (derived-mode-p 'fff-home-mode)
      (pcase (get-text-property (pos-bol) 'fff-home-item)
        (`(file ,name . ,_)
         `(file ,(expand-file-name name) ,(pos-bol) . ,(pos-eol))))))

  (defun fff-embark-target-file ()
    "Target the file at point, remembering a line number written after it.
Understands FILE:LINE, FILE:LINE:COLUMN and Python's File \"FILE\", line
LINE.  The numbers travel as text properties, so the target is still
the plain file name."
    (when-let* ((target (or (embark-target-file-at-point)
                            (embark-target-guess-file-at-point))))
      (pcase-let ((`(,type ,file ,beg . ,end) target))
        (save-excursion
          (goto-char beg)
          (when (and (not (derived-mode-p 'dired-mode))
                     (re-search-forward
                      (concat (regexp-quote (file-name-nondirectory file))
                              "\\(?::\\|\", line \\)\\([0-9]+\\)"
                              "\\(?::\\([0-9]+\\)\\)?")
                      (pos-eol) t)
                     (<= (match-beginning 0) end))
            (setq file (propertize
                        file
                        'fff-line (string-to-number (match-string 1))
                        'fff-column (and (match-string 2)
                                         (string-to-number
                                          (match-string 2)))))))
        `(,type ,file ,beg . ,end))))

  ;; Only files and URLs in buffers; the first two are for minibuffer
  ;; and *Completions* candidates.
  (setq embark-target-finders
        '(embark-target-top-minibuffer-candidate
          embark-target-completion-list-candidate
          fff-embark-target-home-item
          fff-embark-target-org-link
          embark-target-url-at-point
          fff-embark-target-file))
  ;; Goes first, as Embark itself does it; the `setq' above dropped it.
  (with-eval-after-load 'vertico
    (add-hook 'embark-target-finders #'embark--vertico-selected))

  ;;;; Actions

  (defvar fff-embark-external-regexp
    (concat "\\." (regexp-opt '("pdf" "epub" "docx" "xlsx" "pptx" "odt" "ods"
                                "png" "jpg" "jpeg" "gif" "webp"
                                "mp4" "mkv" "webm" "avi" "mov"
                                "mp3" "flac" "opus" "m4a" "ogg"))
            "\\'")
    "Files that `fff-embark-open' opens outside Emacs.")

  (defun fff-embark-elf-p (file)
    "Return non-nil if FILE is a compiled program or library."
    (and (not (file-remote-p file))
         (file-regular-p file)
         (file-readable-p file)
         (with-temp-buffer
           (set-buffer-multibyte nil)
           (insert-file-contents-literally file nil 0 4)
           (equal (buffer-string) "\177ELF"))))

  (defun fff-embark-open (file)
    "Open FILE the way its kind suggests.
Media and documents open in their desktop program, a compiled program
offers to run, and anything else, directories too, opens in Emacs, at
the line that `fff-embark-target-file' found, if any."
    (let ((target file)
          (file (expand-file-name file))
          (case-fold-search t))
      (cond
       ((file-directory-p file) (find-file file))
       ((string-match-p fff-embark-external-regexp file)
        (embark-open-externally file))
       ((fff-embark-elf-p file) (fff-embark-run file))
       (t (find-file file)
          (fff-embark-goto-line target)))))

  (defun fff-embark-goto-line (target)
    "Go to the line and column that TARGET carries, if any."
    (when-let* ((line (get-text-property 0 'fff-line target)))
      (push-mark nil t)
      (widen)
      (goto-char (point-min))
      (forward-line (1- line))
      (when-let* ((column (get-text-property 0 'fff-column target)))
        (goto-char (min (pos-eol) (+ (point) (max 0 (1- column))))))))

  ;; A plain function: Embark would run the command `fff-sudo-edit' as
  ;; if by M-x, on the current buffer's file rather than the target.
  (defun fff-embark-sudo-edit (file)
    "Edit FILE as root with `fff-sudo-edit', at the line it carries."
    (fff-sudo-edit file)
    (fff-embark-goto-line file))

  (defun fff-embark-run (file)
    "Run the program FILE, after a chance to add arguments."
    (async-shell-command
     (read-shell-command
      "Run: " (concat (shell-quote-argument (expand-file-name file)) " "))))

  (defun fff-embark-browse-file (file)
    "Open FILE in the web browser."
    (browse-url-of-file (expand-file-name file)))

  (defun fff-embark-start (command failure &optional success)
    "Run COMMAND, a list, in the background.
When it ends, show the message SUCCESS, if given, or FAILURE followed
by what COMMAND printed."
    (make-process
     :name (car command)
     :buffer (generate-new-buffer (format " *fff-embark-%s*" (car command)))
     :command command
     :connection-type 'pipe
     :sentinel
     (lambda (process _event)
       (unless (process-live-p process)
         (let ((buffer (process-buffer process)))
           (if (eq 0 (process-exit-status process))
               (when success (message "%s" success))
             (message "%s: %s" failure
                      (with-current-buffer buffer
                        (string-trim (buffer-string)))))
           (kill-buffer buffer))))))

  (defun fff-embark-play-url (url)
    "Play URL in mpv, and say so if mpv cannot."
    (message "Playing %s in mpv..." url)
    (fff-embark-start (list "mpv" "--msg-level=all=error" "--input-terminal=no"
                            "--force-window" "--" url)
                      (format "mpv could not play %s" url)))

  (defvar fff-embark-save-directory "/tmp/"
    "Where downloads and cloned repositories go.")

  (defun fff-embark-download-url (url)
    "Download URL to `fff-embark-save-directory' with curl.
Not `embark-download-url': it fails unless eww is loaded, and says
nothing when a download fails."
    (require 'eww)                      ; for the file name helpers
    (let* ((parsed (url-generic-parse-url url))
           (path (directory-file-name (car (url-path-and-query parsed))))
           (name (file-name-nondirectory path))
           (file (expand-file-name
                  (eww-make-unique-file-name
                   (if (string-empty-p name)
                       (concat (url-host parsed) ".html")
                     (eww-decode-url-file-name name))
                   fff-embark-save-directory))))
      (message "Downloading %s..." url)
      (fff-embark-start (list "curl" "--fail" "--location" "--silent"
                              "--show-error" "--globoff"
                              "--output" file "--" url)
                        (format "Could not download %s" url)
                        (format "Saved %s" (abbreviate-file-name file)))))

  (defun fff-embark-clone-source (url)
    "Return (REPO-URL . DIRECTORY-NAME) for the repository URL points into.
On GitHub and Codeberg, URL may be any page of the repository."
    (cond
     ((string-match (concat "\\`https?://\\(?:www\\.\\)?"
                            "\\(github\\.com\\|codeberg\\.org\\)"
                            "/\\([[:alnum:]_.-]+\\)/\\([[:alnum:]_.-]+\\)")
                    url)
      (let ((host (match-string 1 url))
            (owner (match-string 2 url))
            (repo (string-remove-suffix ".git" (match-string 3 url))))
        (cons (format "https://%s/%s/%s.git" host owner repo)
              (format "%s-%s" owner repo))))
     ((string-match "/\\([[:alnum:]_-][[:alnum:]_.-]*\\)\\.git/?\\'" url)
      (cons url (match-string 1 url)))
     (t (user-error "Not a repository URL: %s" url))))

  (defun fff-embark-clone (url)
    "Clone the repository at URL under /tmp/ and open it in Dired.
If it was cloned before, just open it."
    (pcase-let* ((`(,source . ,name) (fff-embark-clone-source url))
                 (dir (expand-file-name name fff-embark-save-directory)))
      (if (file-exists-p dir)
          (dired dir)
        (message "Cloning %s into %s..." source dir)
        (let ((default-directory fff-embark-save-directory)
              ;; Fail instead of waiting for a password no one can type.
              (process-environment
               (cons "GIT_TERMINAL_PROMPT=0" process-environment)))
          (make-process
           :name "fff-embark-clone"
           :buffer (generate-new-buffer " *fff-embark-clone*")
           :command (list "git" "clone" "--" source dir)
           :sentinel
           (lambda (process _event)
             (unless (process-live-p process)
               (let ((buffer (process-buffer process)))
                 (if (eq 0 (process-exit-status process))
                     (progn (kill-buffer buffer)
                            (dired dir))
                   (display-buffer buffer)
                   (message "Cloning %s failed" source))))))))))

  (defun fff-open-with-program (file)
    "Prompt for any program and open FILE with it.
Supports arguments and GUI programs. Expands path to avoid doubling."
    (interactive "fFile: ")
    (let* ((file (expand-file-name file))
           (input (read-shell-command "Open with program: "))
           (parts (split-string-and-unquote input))
           (prog  (car parts))
           (args  (cdr parts))
           (exe   (executable-find prog)))
      (unless exe
        (user-error "Program not found: %s" prog))
      ;; Add file at the end
      (apply #'start-process prog nil exe (append args (list file))))))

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
