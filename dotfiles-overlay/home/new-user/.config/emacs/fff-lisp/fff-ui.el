;;; fff-ui.el --- Theme, display, menu and audio commands -*- lexical-binding: t; -*-

;;; Commentary:

;; Personal commands, split out of the old fff-functions.el.

;;; Code:

;;;; Theme and Display

(defun fff-current-theme ()
  "Show the current theme in the echo area.
If more than one theme is enabled, the first one wins where they
overlap; the others are listed after it."
  (interactive)
  (message "%s"
           (pcase custom-enabled-themes
             ('() "No theme enabled (Emacs defaults)")
             (`(,theme) (format "Theme: %s" theme))
             (`(,theme . ,rest)
              (format "Theme: %s (also enabled: %s)" theme
                      (mapconcat #'symbol-name rest ", "))))))

(defun fff-set-scale-to-zero ()
  (interactive)
  (text-scale-set 0))

(defun fff-toggle-centered-window-mode ()
  (interactive)
  (if (not centered-window-mode)
      (progn
        (centered-window-mode +1)
        (global-display-line-numbers-mode -1)
        (message "centered window mode on"))
    (progn
      (centered-window-mode -1)
      (global-display-line-numbers-mode +1)
      (message "centered window mode off"))))

;; Global font size: unlike `text-scale-increase' (one buffer only), these
;; change the `default' face itself, so every buffer, the modeline and the
;; minibuffer all follow.  SPC + / SPC _ / SPC ), next to the per-buffer
;; SPC = / SPC - / SPC 0.

(defun fff-increase-font-size ()
  "Increase the font size everywhere, by 10 (1 pt)."
  (interactive)
  (let ((height (+ (face-attribute 'default :height) 10)))
    (set-face-attribute 'default nil :height height)
    ;; The bars' padding and height are in pixels, worked out from the
    ;; font size.
    (fff-header-line-style)
    (message "Font height %d" height)))

(defun fff-decrease-font-size ()
  "Decrease the font size everywhere, by 10 (1 pt)."
  (interactive)
  (let ((height (- (face-attribute 'default :height) 10)))
    (set-face-attribute 'default nil :height height)
    ;; The bars' padding and height are in pixels, worked out from the
    ;; font size.
    (fff-header-line-style)
    (message "Font height %d" height)))

(defun fff-reset-font-size ()
  "Set the font size everywhere back to `fff-default-font-height'."
  (interactive)
  (let ((height (if (boundp 'fff-default-font-height)
                    fff-default-font-height
                  195)))
    (set-face-attribute 'default nil :height height)
    ;; The bars' padding and height are in pixels, worked out from the
    ;; font size.
    (fff-header-line-style)
    (message "Font height %d" height)))

(defun fff-toggle-flymake-highlight ()
  "Toggle the highlighting of errors and warnings in Flymake."
  (interactive)
  (if (eq (face-attribute 'flymake-error :underline nil) nil)
      (progn
        (set-face-attribute 'flymake-error nil :underline t)
        (set-face-attribute 'flymake-note nil :underline t)
        (set-face-attribute 'flymake-warning nil :underline t))
    (progn
      (set-face-attribute 'flymake-error nil :underline nil)
      (set-face-attribute 'flymake-note nil :underline nil)
      (set-face-attribute 'flymake-warning nil :underline nil))))

(defun fff-show-current-line-number ()
  "Display the current line number in the echo area."
  (interactive)
  (message "Current line number: %d" (line-number-at-pos)))

(defun fff-display-tooltip-at-point ()
  "Display information about the symbol at point using posframe."
  (interactive)
  ;; Load help-mode now: the help-xref-following let must be dynamic.
  (require 'help-mode)
  (let ((help-xref-following t)
        (thing (thing-at-point 'symbol t)))
    (when thing
      (let ((tooltip-text (or (get-text-property (point) 'help-echo)
                              (help-at-pt-kbd-string)
                              (fff-help-sym-short-doc thing)
                              (fff-help-function-arglist thing))))
        (when tooltip-text
          (fff-display-centered-tooltip tooltip-text))))))

(defun fff-display-centered-tooltip (text)
  "Display TEXT horizontally centered in the window using posframe."
  (unless (facep 'fff-tooltip-face)
    (defface fff-tooltip-face
      '((t :inherit default :height 1.5))  ; Adjust the :height value to change the font size
      "Face for tooltip text in posframe."))
  (posframe-show
   "*fff-centered-tooltip*"
   :string (propertize text 'face 'fff-tooltip-face)
   :position (point)
   :poshandler (lambda (info)
                 (cons (/ (- (plist-get info :parent-frame-width)
                             (plist-get info :posframe-width))
                          2)
                       0))
   :timeout 10))

(defun fff-help-sym-short-doc (sym)
  "Return short documentation for symbol SYM."
  (when (and sym (symbolp sym))
    (or (and (boundp sym) (documentation-property sym 'variable-documentation))
        (and (fboundp sym) (documentation sym 'function-documentation)))))

(defun fff-help-function-arglist (sym)
  "Return function argument list for symbol SYM."
  (when (and (symbolp sym) (fboundp sym))
    (when-let ((args (help-function-arglist sym t)))
      (format "%s is a function: %s" sym (prin1-to-string args)))))

(defun fff-toggle-light-dark-theme ()
  "Toggle between light and dark themes.
   The themes should be named themename-light and themename-dark,
   or they should be named with specific patterns like modus-vivendi/modus-operandi."
  (interactive)
  (let ((current-theme (car custom-enabled-themes)))
    (if (and current-theme
             (or (string-match "\\(.*\\)-\\(light\\|dark\\)" (symbol-name current-theme))
                 (member current-theme '(modus-vivendi modus-operandi))))
        (let* ((theme-target
                (cond
                 ;; Handle vexed naming schemes
                 ((eq current-theme 'modus-vivendi) 'modus-operandi)
                 ((eq current-theme 'modus-operandi) 'modus-vivendi)
                 ;; Handle regular -light/-dark pattern
                 (t (let ((theme-base (match-string 1 (symbol-name current-theme))))
                      (intern (concat theme-base "-"
                                      (if (string= (match-string 2 (symbol-name current-theme)) "light")
                                          "dark"
                                        "light"))))))))
          (load-theme theme-target t)
          (disable-theme current-theme))
      (message "No active theme or theme name does not match the expected pattern."))))

(defun fff-load-theme (theme)
  "Disable active themes and load the specified THEME."
  (interactive
   (list (intern (completing-read "Load custom theme: "
                                  (mapcar #'symbol-name (custom-available-themes))))))
  (mapc #'disable-theme custom-enabled-themes)
  (load-theme theme t))

(defun fff-theme-dark ()
  "Switch to ef-tritanopia-dark, disabling ef-tritanopia-light."
  (interactive)
  (disable-theme 'ef-tritanopia-light)
  (load-theme 'ef-tritanopia-dark t)
  (message "Switched to dark theme: ef-tritanopia-dark"))

(defun fff-theme-light ()
  "Switch to ef-tritanopia-light, disabling ef-tritanopia-dark."
  (interactive)
  (disable-theme 'ef-tritanopia-dark)
  (load-theme 'ef-tritanopia-light t)
  (message "Switched to light theme: ef-tritanopia-light"))


;;;; Menus

(defun fff-menu-programming-functions ()
  "Select and run a programming-related function."
  (interactive)
  (let* ((functions-list '(lsp
                           lsp-rename
                           lsp-describe-thing-at-point
                           lsp-format-buffer
                           lsp-find-references
                           imenu
                           compile
                           flymake-show-diagnostics-buffer
                           ))
         (selected-function (completing-read "Select a function: " functions-list nil t)))
    (when selected-function
      (call-interactively (intern selected-function)))))

(defun fff-menu-entertainment ()
  "Select and run a programming-related function."
  (interactive)
  (let* ((functions-list '(emms
                           ytdl-download
                           elfeed
                           ))
         (selected-function (completing-read "Select a function: " functions-list nil t)))
    (when selected-function
      (call-interactively (intern selected-function)))))

(defun fff-menu-system-management-functions--improved ()
  "Select and run a system management-related function."
  (interactive)
  (let* ((functions-list '(("Lock screen" . (lambda () (shell-command "slock")))
                           ("Kill dwm" . (lambda () (shell-command "kill -TERM $(pidof dwm)")))
                           ("Reboot" . (lambda () (shell-command "kill -TERM $(pidof dwm) && systemctl reboot")))
                           ("Restart Emacs" . restart-emacs)
                           ("Shutdown" . (lambda () (shell-command "kill -TERM $(pidof dwm) && systemctl poweroff")))
                           ("Turn off screen" . (lambda () (shell-command "xset dpms force off")))))
         (selected-function (completing-read "Select a system management function: "
                                             (mapcar 'car functions-list)
                                             nil t)))
    (when selected-function
      (call-interactively (cdr (assoc selected-function functions-list))))))

(defun fff-menu-magit-functions ()
  "Select and run a Magit-related function."
  (interactive)
  (let* ((functions-list '(magit
                           magit-section-hide-children))
         (selected-function (completing-read "Select a Magit function: " functions-list nil t)))
    (when selected-function
      (call-interactively (intern selected-function)))))

(defun fff-menu-search-functions ()
  "Select and run a search-related function."
  (interactive)
  (let* ((functions-list '(isearch-forward
                           query-replace
                           isearch-forward-regexp
                           occur
                           iedit-mode
                           find-tag
                           rgrep
                           deadgrep
                           swiper
                           consult-line
                           consult-line-multi
                           consult-ripgrep
                           consult-grep
                           consult-find
                           consult-locate
                           consult-outline
                           consult-imenu
                           ))
         ;; Keep only commands that are actually defined
         (available-functions (seq-filter #'fboundp functions-list))
         (selected-function (completing-read "Select a search function: "
                                             available-functions nil t)))
    (when selected-function
      (call-interactively (intern selected-function)))))

(defun fff-menu-main ()
  "Select and run one of the fff-menu functions."
  (interactive)
  (let* ((menu-list '(("Programming" . fff-menu-programming-functions)
                      ("System Management" . fff-menu-system-management-functions)
                      ("Magit" . fff-menu-magit-functions)
                      ("Search" . fff-menu-search-functions)))
         (selected-menu (completing-read "Select a menu: " (mapcar 'car menu-list) nil t))
         (menu-function (cdr (assoc selected-menu menu-list))))
    (when menu-function
      (call-interactively menu-function))))

(defun fff-ibuffer-filter-menu-functions ()
  "Select and run an ibuffer filter-related function."
  (interactive)
  (let* ((functions-list '(ibuffer-filter-disable
                           ibuffer-exchange-filters
                           ibuffer-filter-by-mode
                           ibuffer-filter-chosen-by-completion
                           ibuffer-negate-filter
                           ibuffer-and-filter
                           ibuffer-filter-by-starred-name
                           ibuffer-filter-by-file-extension
                           ibuffer-filter-by-size-lt
                           ibuffer-filter-by-size-gt
                           ibuffer-decompose-filter-group
                           ibuffer-filter-by-process
                           ibuffer-filter-by-directory
                           ibuffer-filter-by-derived-mode
                           ibuffer-pop-filter-group
                           ibuffer-switch-to-saved-filter-groups
                           ibuffer-save-filter-groups
                           ibuffer-delete-saved-filter-groups
                           ibuffer-clear-filter-groups
                           ibuffer-add-saved-filters
                           ibuffer-filter-by-basename
                           ibuffer-filter-by-content
                           ibuffer-decompose-filter
                           ibuffer-filter-by-predicate
                           ibuffer-filter-by-filename
                           ibuffer-filters-to-filter-group
                           ibuffer-filter-by-modified
                           ibuffer-filter-by-used-mode
                           ibuffer-filter-by-name
                           ibuffer-or-filter
                           ibuffer-pop-filter
                           ibuffer-switch-to-saved-filters
                           ibuffer-save-filters
                           ibuffer-filter-by-visiting-file
                           ibuffer-delete-saved-filters
                           ibuffer-or-filter
                           ibuffer-pop-filter-group
                           ibuffer-pop-filter))
         (selected-function (completing-read "Select an ibuffer filter function: " functions-list nil t)))
    (when selected-function
      (call-interactively (intern selected-function)))))

(defun fff-easy-hugo-menu-functions ()
  "Select and run an Easy Hugo function."
  (interactive)
  (let* ((functions-list '(easy-hugo-newpost
                           easy-hugo-article
                           easy-hugo-preview
                           easy-hugo-publish
                           easy-hugo-open
                           easy-hugo-delete
                           easy-hugo-open-config
                           easy-hugo-no-help
                           easy-hugo-view
                           easy-hugo-refresh
                           easy-hugo-sort-time
                           easy-hugo-sort-char
                           easy-hugo-github-deploy
                           easy-hugo-amazon-s3-deploy
                           easy-hugo-google-cloud-storage-deploy))
         (selected-function (completing-read "Select an Easy Hugo function: " functions-list nil t)))
    (when selected-function
      (call-interactively (intern selected-function)))))

(defun fff-menu-functions ()
  "Select and run a function with a name starting with 'fff-'."
  (interactive)
  (let (fff-functions)
    (mapatoms (lambda (sym)
                (when (and (fboundp sym)
                           (string-prefix-p "fff-" (symbol-name sym)))
                  (push (symbol-name sym) fff-functions)))
              obarray)
    (let ((selected-function (completing-read "Select a function: " fff-functions nil t)))
      (when selected-function
        (call-interactively (intern selected-function))))))


(defun fff-vertico-display-candidates-in-buffer ()
  "Display the current Vertico candidates in a dedicated buffer and switch focus to it."
  (interactive)
  (when (and (bound-and-true-p vertico--candidates) (active-minibuffer-window))
    (let ((buffer (get-buffer-create "*Vertico Candidates*"))
          ;; Vertico sometimes keeps the candidates in a different structure;
          ;; hence we should ensure we're working with a list.
          (candidates (or vertico--candidates (completion-all-sorted-completions))))
      (with-current-buffer buffer
        (erase-buffer)
        (dolist (cand candidates)
          (insert (format "%s\n" cand))))
      ;; Display and switch to the buffer, then deactivate the minibuffer.
      (select-window (display-buffer buffer)))))

;;;; Audio

(defun fff-toggle-audio-mute ()
  "Toggle audio mute state using PulseAudio."
  (interactive)
  (shell-command "pactl set-sink-mute @DEFAULT_SINK@ toggle"))

(defun fff-lower-volume ()
  "Lower audio volume using PulseAudio."
  (interactive)
  (shell-command "pactl set-sink-volume @DEFAULT_SINK@ -5%"))

(defun fff-raise-volume ()
  "Raise audio volume using PulseAudio."
  (interactive)
  (shell-command "pactl set-sink-volume @DEFAULT_SINK@ +5%"))

;;;; Project-relative paths

(defun fff-project-root (dir)
  "Return the Git root for DIR if present, else its `project.el' root.
Nil when DIR is in no project."
  (let ((start (expand-file-name dir)))
    (or (when-let* ((git-dir (locate-dominating-file start ".git")))
          (expand-file-name git-dir))
        (when-let* ((proj (project-current nil start)))
          (expand-file-name (project-root proj))))))

(defun fff-project-short-path (path root)
  "Return PATH relative to ROOT, prefixed with ROOT's own name.
ROOT /x/notes and PATH /x/notes -> \"notes\"; PATH /x/notes/sub/a.el ->
\"notes/sub/a.el\".  Works for files and directories.  Nil if PATH is
not under ROOT."
  (let* ((p (directory-file-name (expand-file-name path)))
         (r (directory-file-name (expand-file-name root)))
         (base (file-name-nondirectory r)))
    (cond ((string= p r) base)
          ((string-prefix-p (file-name-as-directory r) p)
           (concat base "/" (substring p (1+ (length r)))))
          (t nil))))

;;;; Header line (project-relative file path)

(defvar-local fff-header-line--path nil
  "Cached project-relative path shown in the header line.
Computed by `fff-header-line-mode' when it is turned on, rather than
on every redisplay; Dired turns it on again after each read-in.")

(defface fff-header-line nil
  "Look of the header line in buffers that show the project path.
Applied through a buffer-local remap of `header-line' by
`fff-header-line-mode', on top of `header-line', so header lines
elsewhere (Ibuffer, Info, Magit...) keep the theme's own look.
Attributes are filled in by `fff-header-line-style' from
`fff-header-line-variant'.")

(defface fff-header-line-active nil
  "Face of the whole header line in the selected window.
Attributes are filled in by `fff-header-line-style'.")

(defface fff-header-line-inactive nil
  "Face of the whole header line in windows that are not selected.
Attributes are filled in by `fff-header-line-style'.")

(defface fff-header-line-file nil
  "Face of the file name, the last part of the header-line path.
Attributes are filled in by `fff-header-line-style'.")

(defface fff-header-line-file-inactive nil
  "Face of the file name in windows that are not selected.
Attributes are filled in by `fff-header-line-style'.")

(defvar fff-header-line-variants
  (let ((bar (lambda (height)
               ;; The mode line's colors, active and inactive.  The path
               ;; trunk (all but the last part) of the active bar is in the
               ;; inactive mode line's text color.
               `(:bg mode-line-active :file-fg mode-line-active :bold t
                 :fg mode-line-inactive :height ,height
                 :inactive (:bg mode-line-inactive :fg mode-line-inactive
                            :file-fg mode-line-inactive)))))
    `((ml-grey    ,@(funcall bar 1.0))
      (ml-grey-90 ,@(funcall bar 0.9))
      (ml-grey-85 ,@(funcall bar 0.85))
      (ml-grey-80 ,@(funcall bar 0.8))
      (ml-grey-75 ,@(funcall bar 0.75))))
  "Looks of the path header line, as (NAME . TRAITS).
`fff-header-line-select-variant' picks one, with a live preview.  All
show the path parts joined with \" › \", padded, starting where the
buffer text starts.  TRAITS is a plist; every color is the name of a
face to take it from, so the looks follow the theme:
  :bg FACE          background (default: `default')
  :fg FACE          text color of the directories (default: `shadow')
  :file-fg FACE     text color of the file name (default: `default')
  :bold BOOL        bold file name
  :rule BOOL        thin line under the bar
  :inactive PLIST   the five traits above again, for windows that are
                    not selected; what it leaves out stays the same
  :height NUMBER    text size as a share of the buffer's, e.g. 0.85
  :mono BOOL        the default (code) font, not `variable-pitch'
  :pad NUMBER       multiply the vertical padding
  :sep STRING       separator between path parts, instead of \" › \"")

(defvar fff-header-line-variant 'ml-grey-80
  "Current look of the path header line; see `fff-header-line-variants'.")

(defun fff-header-line--trait (trait)
  "Return TRAIT of the current `fff-header-line-variant'."
  (plist-get (alist-get fff-header-line-variant fff-header-line-variants)
             trait))

(defvar-local fff-header-line--remap nil
  "Cookie of this buffer's `header-line' -> `fff-header-line' remap.")

(defun fff-header-line--target ()
  "Return the path the header line is about, or nil if there is none.
The visited file, or in Dired the directory being listed."
  (cond (buffer-file-name)
        ((derived-mode-p 'dired-mode)
         (directory-file-name (expand-file-name default-directory)))))

(define-minor-mode fff-header-line-mode
  "Show the current file's project-relative path in the header line.
In Dired, the directory's.  Turned on in every file-visiting and Dired
buffer by `fff-global-header-line-mode'."
  :lighter nil
  (when fff-header-line--remap
    (face-remap-remove-relative fff-header-line--remap)
    (setq fff-header-line--remap nil))
  (if (not fff-header-line-mode)
      (progn (kill-local-variable 'header-line-format)
             (kill-local-variable 'fff-header-line--path)
             ;; Show Dired's own top header again (see
             ;; `fff-dired-header-line-refresh').
             (remove-from-invisibility-spec 'fff-dired-top-header))
    (setq-local fff-header-line--path
                (when-let* ((target (fff-header-line--target)))
                  (or (when-let* ((root (fff-project-root default-directory)))
                        (fff-project-short-path target root))
                      (abbreviate-file-name target))))
    (setq-local fff-header-line--remap
                (face-remap-add-relative 'header-line 'fff-header-line))
    ;; The header line names the buffer, so the modeline need not.
    (setq-local header-line-format '((:eval (fff-header-line--render))))))

(defun fff-header-line--turn-on ()
  "Enable `fff-header-line-mode' if the buffer visits a file or is Dired.
Also on `after-set-visited-file-name-hook', so a buffer that gains or
changes its file (\\[write-file], a rename) gets the right path."
  (when (fff-header-line--target)
    (fff-header-line-mode 1)))

;; A globalized minor mode is the stock way to say "in every buffer,
;; whatever its major mode": it runs the turn-on function after any major
;; mode is set up, including `fundamental-mode'.
(define-globalized-minor-mode fff-global-header-line-mode
  fff-header-line-mode fff-header-line--turn-on
  :group 'convenience
  (if fff-global-header-line-mode
      (add-hook 'after-set-visited-file-name-hook #'fff-header-line--turn-on)
    (remove-hook 'after-set-visited-file-name-hook #'fff-header-line--turn-on)))

(defun fff-header-line--render ()
  "Render `fff-header-line--path' for `fff-header-line-variant'.
The colors go on the text itself, which is stretched to the window's
right edge to fill the bar: Emacs 30 has no inactive `header-line' face,
and a face remap is per buffer, not per window, so this is how a window
that is not selected gets its own colors."
  (when fff-header-line--path
    (let* ((selected (mode-line-window-selected-p))
           (parts (split-string fff-header-line--path "/" t))
           ;; Keep the leading slash of an absolute path as its own part.
           (parts (if (string-prefix-p "/" fff-header-line--path)
                      (cons "/" parts)
                    parts))
           (file (propertize (car (last parts))
                             'face (if selected
                                       'fff-header-line-file
                                     'fff-header-line-file-inactive)))
           (line (concat
                  ;; The header line starts at the window edge; skip the
                  ;; fringe and margin so the path starts where the buffer
                  ;; text does.
                  (propertize " " 'display
                              '(space :width (+ left-fringe left-margin)))
                  (mapconcat #'identity
                             (append (butlast parts) (list file))
                             (or (fff-header-line--trait :sep) " › "))
                  (propertize " " 'display
                              '(space :align-to
                                      (+ right right-fringe right-margin))))))
      (add-face-text-property 0 (length line)
                              (if selected
                                  'fff-header-line-active
                                'fff-header-line-inactive)
                              t line)
      line)))

(defun fff-header-line--pad ()
  "Return the padding above and below the header-line text, in pixels."
  (round (* (or (fff-header-line--trait :pad) 1)
            (max 1 (/ (frame-char-height) 12)))))

(defun fff-header-line--style-bar (bar-face file-face traits)
  "Give BAR-FACE and FILE-FACE the colors that TRAITS ask for.
TRAITS is a plist of the color traits in `fff-header-line-variants'."
  (let* ((color-of
          (lambda (trait fallback attribute)
            (let ((face (or (plist-get traits trait) fallback)))
              ;; `hl-line' is not defined until its library is loaded.
              (when (eq face 'hl-line) (require 'hl-line))
              (face-attribute (if (facep face) face fallback)
                              attribute nil t))))
         ;; A terminal or batch frame may have no real color to give
         ;; (`unspecified-bg'); then leave out what needs one.
         (color-p (lambda (c) (and (stringp c)
                                   (not (string-prefix-p "unspecified" c)))))
         (bg (funcall color-of :bg 'default :background))
         (fg (funcall color-of :fg 'shadow :foreground)))
    (set-face-attribute
     bar-face nil
     :background bg
     :foreground fg
     :underline (and (plist-get traits :rule)
                     (if (funcall color-p fg)
                         (list :color fg :style 'line :position t)
                       t))
     ;; Vertical padding: a box in the bar's own color.
     :box (and (funcall color-p bg)
               (list :line-width (cons 1 (fff-header-line--pad))
                     :color bg)))
    (set-face-attribute
     file-face nil
     :weight (if (plist-get traits :bold) 'bold 'normal)
     :foreground (funcall color-of :file-fg 'default :foreground))))

(defun fff-header-line-style (&rest _)
  "Set up the header-line faces for `fff-header-line-variant'.
Colors are looked up in the current theme by face (`default', `shadow',
`hl-line'...), never hard-coded, so this is also added to
`enable-theme-functions' to re-apply after a theme change."
  (let* ((traits (alist-get fff-header-line-variant fff-header-line-variants))
         (inactive (copy-sequence traits))
         (reset '(:background unspecified :foreground unspecified
                  :family unspecified :height unspecified
                  :slant unspecified :weight unspecified
                  :box unspecified :underline unspecified
                  :overline unspecified)))
    ;; The inactive traits are the active ones with :inactive laid on top.
    (let ((overrides (plist-get traits :inactive)))
      (while overrides
        (setq inactive (plist-put inactive (pop overrides) (pop overrides)))))
    (dolist (face '(fff-header-line
                    fff-header-line-active fff-header-line-inactive
                    fff-header-line-file fff-header-line-file-inactive))
      (apply #'set-face-attribute face nil reset))
    (fff-header-line--style-bar 'fff-header-line-active
                                'fff-header-line-file traits)
    (fff-header-line--style-bar 'fff-header-line-inactive
                                'fff-header-line-file-inactive inactive)
    ;; The remapped `header-line' itself: the font, and the active colors
    ;; for anything the text does not cover.
    (set-face-attribute
     'fff-header-line nil
     :family (if (plist-get traits :mono)
                 (face-attribute 'default :family nil t)
               (face-attribute 'variable-pitch :family nil t))
     ;; A share of the buffer's text size, so it follows the font size
     ;; and `text-scale-mode' instead of being a fixed size.
     :height (or (plist-get traits :height) 1.0)
     :weight 'normal :slant 'normal :overline nil :underline nil
     :background (face-attribute 'fff-header-line-active :background)
     :foreground (face-attribute 'fff-header-line-active :foreground)
     :box (face-attribute 'fff-header-line-active :box)))
  (fff-mode-line-match-header))

;;; Mode line

;; A short mode line, as tall as the path header line and in its font:
;;
;;   ▌ NORMAL  RECORDING @q  3/12  MODIFIED NARROWED  *name*  @host  3 lines
;;                                         2 errors 1 warning  Page 3/9  ELisp
;;
;; The bar on the left shows where the window is in the buffer.  Everything
;; but the bar, the evil state and the major mode is left out when there is
;; nothing to say.  No minor modes, version control, language server,
;; battery or clock.

(defface fff-mode-line-normal '((t :inherit success))
  "Face of the NORMAL evil state in the mode line.")
(defface fff-mode-line-insert '((t :inherit font-lock-keyword-face))
  "Face of the INSERT evil state in the mode line.")
(defface fff-mode-line-visual '((t :inherit warning))
  "Face of the visual evil states in the mode line.")
(defface fff-mode-line-replace '((t :inherit error))
  "Face of the REPLACE evil state in the mode line.")
(defface fff-mode-line-motion '((t :inherit font-lock-doc-face :slant normal))
  "Face of the MOTION evil state in the mode line.")
(defface fff-mode-line-emacs '((t :inherit font-lock-builtin-face))
  "Face of the EMACS evil state in the mode line.")
(defface fff-mode-line-state '((t :inherit warning))
  "Face of MODIFIED, READ-ONLY, NARROWED and RECORDING in the mode line.")
(defface fff-mode-line-name '((t :inherit (mode-line-buffer-id bold)))
  "Face of the buffer name in the mode line.")
(defface fff-mode-line-mode nil
  "Face of the major mode in the mode line.")
(defface fff-mode-line-bar '((t :inherit mode-line-emphasis))
  "Face whose text color the position bar of the selected window takes.")

(defvar fff-mode-line--height nil
  "Pixel height of the mode line's position bar, or nil for no bar.
Set by `fff-mode-line-match-header'.  The bar is what makes the mode
line as tall as the header line.")

(defvar evil-state)
(defvar evil-this-macro)
(defvar evil-visual-beginning)
(defvar evil-visual-end)
(defvar anzu--state)
(defvar anzu--current-position)
(defvar anzu--total-matched)
(defvar flymake-mode)
(declare-function evil-state-property "evil-common")
(declare-function evil-visual-type "evil-states")
(declare-function flymake-diagnostics "flymake")
(declare-function flymake-diagnostic-type "flymake")
(declare-function flymake--lookup-type-property "flymake")
(declare-function pdf-view-current-page "pdf-view")
(declare-function pdf-cache-number-of-pages "pdf-cache")

(defun fff-mode-line--box-height ()
  "Return the pixels that the `mode-line-active' box adds to its height.
A box drawn outside the text makes the mode line taller by its width,
above and below; one with a negative width is drawn inside it."
  (let* ((box (face-attribute 'mode-line-active :box nil t))
         (width (cond ((memq box '(nil unspecified)) 0)
                      ((consp box) (or (plist-get box :line-width) 1))
                      (t 1)))
         (width (if (consp width) (cdr width) width)))
    (* 2 (max 0 width))))

(defun fff-mode-line-match-header ()
  "Make the mode line as tall as the path header line, in the same font.
The text gets the font and the size of `fff-header-line-variant', and
the position bar the header line's pixel height (text plus padding),
less the mode line's own box."
  (let* ((traits (alist-get fff-header-line-variant fff-header-line-variants))
         (font (list :family (face-attribute 'fff-header-line :family)
                     :height (or (plist-get traits :height) 1.0))))
    (apply #'set-face-attribute 'mode-line nil font)
    ;; These two normally inherit `mode-line'; a relative height set on
    ;; them as well would then count twice.  Set it only where a theme has
    ;; cut the inheritance.
    (dolist (face '(mode-line-active mode-line-inactive))
      (apply #'set-face-attribute face nil
             (if (memq 'mode-line (ensure-list (face-attribute face :inherit)))
                 '(:family unspecified :height unspecified)
               font)))
    ;; A theme may box only the active mode line, which makes it taller
    ;; than the inactive ones.  Give those a box as wide, in their own
    ;; background color.
    (let ((extra (fff-mode-line--box-height))
          (bg (face-attribute 'mode-line-inactive :background nil t)))
      (when (and (> extra 0) (stringp bg)
                 (not (string-prefix-p "unspecified" bg)))
        (set-face-attribute 'mode-line-inactive nil
                            :box (list :line-width (/ extra 2) :color bg))))
    (setq fff-mode-line--height
          (when (display-graphic-p)
            (max 1 (- (+ (window-font-height nil 'fff-header-line)
                         (* 2 (fff-header-line--pad)))
                      (fff-mode-line--box-height)))))))

(defun fff-mode-line--gap (&optional count)
  "Return a space COUNT (default 1) code-font characters wide.
A space of the mode line's own proportional font is too narrow to keep
the parts apart."
  (propertize " " 'display
              `(space :width (,(round (* (or count 1) (frame-char-width)
                                         (or (fff-header-line--trait :height)
                                             1.0)))))))

(defun fff-mode-line--text (string &optional face)
  "Return STRING for the mode line, in FACE if the window is selected.
Text in windows that are not selected keeps the colors of
`mode-line-inactive'.  A % in STRING is shown as it is."
  (let ((string (replace-regexp-in-string "%" "%%" string t t)))
    (if (and face (mode-line-window-selected-p))
        (propertize string 'face face)
      string)))

(defun fff-mode-line--color (face attribute)
  "Return the color of FACE's ATTRIBUTE, or nil if it has no real one."
  (let ((color (face-attribute face attribute nil t)))
    (and (stringp color) (not (string-prefix-p "unspecified" color)) color)))

(defun fff-mode-line--bar ()
  "Return the position bar: an image as tall as the mode line.
The colored part is where the window is in the buffer, like the thumb of
a scroll bar.  Nil where there are no images, as in a terminal."
  (when (and fff-mode-line--height (display-graphic-p)
             (image-type-available-p 'pbm))
    (let* ((height fff-mode-line--height)
           (width (max 2 (round (* 0.8 (frame-char-width)))))
           (size (max 1 (buffer-size)))
           (top (/ (* height (1- (window-start))) size))
           (bottom (max 0 (/ (* height (- size (window-end) 1)) size)))
           (min-thumb (min height 4))
           (fg (or (if (mode-line-window-selected-p)
                       (fff-mode-line--color 'fff-mode-line-bar :foreground)
                     (fff-mode-line--color 'mode-line-inactive :foreground))
                   (fff-mode-line--color 'mode-line :foreground)
                   "None"))
           (bg (or (fff-mode-line--color 'default :background) "None")))
      ;; Keep the thumb visible at both ends of a long buffer.
      (when (< (- height top bottom) min-thumb)
        (let ((margin (- height min-thumb)))
          (setq top (if (zerop (+ top bottom))
                        0
                      (/ (* margin top) (+ top bottom)))
                bottom (- margin top))))
      (let ((key (list height width top bottom fg bg))
            (cache (window-parameter nil 'fff-mode-line-bar)))
        (unless (equal (car cache) key)
          (setq cache
                (cons key
                      (propertize
                       " " 'display
                       (create-image
                        (concat (format "P1\n%d %d\n" width height)
                                (make-string (* top width) ?0)
                                (make-string (* (- height top bottom) width)
                                             ?1)
                                (make-string (* bottom width) ?0)
                                "\n")
                        ;; :scale 1, or Emacs scales it up with the font.
                        'pbm t :scale 1 :ascent 'center
                        :foreground fg :background bg))))
          (set-window-parameter nil 'fff-mode-line-bar cache))
        (cdr cache)))))

(defun fff-mode-line--evil ()
  "Return the evil state (NORMAL, INSERT, V-LINE...), or nil without evil."
  (when (and (bound-and-true-p evil-local-mode) (boundp 'evil-state))
    (let* ((tag (evil-state-property evil-state :tag t))
           (tag (if (functionp tag) (funcall tag) tag)))
      (when (stringp tag)
        (fff-mode-line--text
         (string-trim tag)
         (pcase evil-state
           ('normal 'fff-mode-line-normal)
           ('insert 'fff-mode-line-insert)
           ('visual 'fff-mode-line-visual)
           ('replace 'fff-mode-line-replace)
           ('motion 'fff-mode-line-motion)
           ('emacs 'fff-mode-line-emacs)))))))

(defun fff-mode-line--macro ()
  "Return RECORDING, with the evil register, while a macro is recorded."
  (when (and defining-kbd-macro (mode-line-window-selected-p))
    (fff-mode-line--text
     (if (and (bound-and-true-p evil-this-macro)
              (characterp evil-this-macro))
         (format "RECORDING @%c" evil-this-macro)
       "RECORDING")
     'fff-mode-line-state)))

(defun fff-mode-line--matches ()
  "Return anzu's search match count as \"3/12\", while it has one."
  (when (and (bound-and-true-p anzu--state) (mode-line-window-selected-p))
    (fff-mode-line--text
     (format "%s/%s" anzu--current-position anzu--total-matched)
     (if (eql anzu--total-matched 0) 'error 'fff-mode-line-name))))

(defun fff-mode-line--state ()
  "Return the buffer's state in words: MODIFIED, READ-ONLY, NARROWED.
The first two only in file buffers: elsewhere (Dired, Help, shells...)
they are the normal state.  Info buffers are always narrowed."
  (let ((words (delq nil
                     (list (and buffer-file-name
                                (cond (buffer-read-only "READ-ONLY")
                                      ((buffer-modified-p) "MODIFIED")))
                           (and (buffer-narrowed-p)
                                (not (derived-mode-p 'Info-mode))
                                "NARROWED")))))
    (when words
      (fff-mode-line--text (string-join words " ") 'fff-mode-line-state))))

(defun fff-mode-line--name ()
  "Return the buffer name, unless the header line shows the path."
  (unless fff-header-line--path
    (fff-mode-line--text (buffer-name) 'fff-mode-line-name)))

(defun fff-mode-line--host ()
  "Return \"@host\" in the buffers of a remote machine."
  (when-let* ((host (file-remote-p default-directory 'host)))
    (fff-mode-line--text (concat "@" host))))

(defun fff-mode-line--selection ()
  "Return the size of the selection: \"3 lines\", \"12 chars\", \"3x4\"."
  (when (and (mode-line-window-selected-p)
             (or mark-active (eq (bound-and-true-p evil-state) 'visual)))
    (let* ((visual (eq (bound-and-true-p evil-state) 'visual))
           (beg (if visual evil-visual-beginning (region-beginning)))
           (end (if visual evil-visual-end (region-end)))
           (lines (count-lines beg end))
           (plural (lambda (count word)
                     (format "%d %s%s" count word (if (= count 1) "" "s")))))
      (fff-mode-line--text
       (cond ((or (bound-and-true-p rectangle-mark-mode)
                  (and visual (eq (evil-visual-type) 'block)))
              (format "%dx%d" lines
                      (abs (- (save-excursion (goto-char end)
                                              (current-column))
                              (save-excursion (goto-char beg)
                                              (current-column))))))
             ((or (> lines 1) (and visual (eq (evil-visual-type) 'line)))
              (funcall plural lines "line"))
             (t (funcall plural (- end beg) "char")))
       'fff-mode-line-visual))))

(defun fff-mode-line--flymake ()
  "Return Flymake's counts in words: \"2 errors 1 warning 3 notes\".
A count of zero is left out; nil with nothing to report."
  (when (bound-and-true-p flymake-mode)
    (let ((errors 0) (warnings 0) (notes 0)
          (error-level (warning-numeric-level :error))
          (warning-level (warning-numeric-level :warning))
          (note-level (warning-numeric-level :debug)))
      (dolist (diagnostic (flymake-diagnostics))
        (let ((severity (flymake--lookup-type-property
                         (flymake-diagnostic-type diagnostic)
                         'severity error-level)))
          (cond ((> severity warning-level) (cl-incf errors))
                ((> severity note-level) (cl-incf warnings))
                (t (cl-incf notes)))))
      (let ((parts
             (delq nil
                   (mapcar
                    (pcase-lambda (`(,count ,word ,face))
                      (unless (zerop count)
                        (fff-mode-line--text
                         (format "%d %s%s" count word (if (= count 1) "" "s"))
                         face)))
                    `((,errors "error" error)
                      (,warnings "warning" warning)
                      (,notes "note" success))))))
        (when parts
          (mapconcat #'identity parts (fff-mode-line--gap)))))))

(defun fff-mode-line--page ()
  "Return \"Page 3/9\" in PDF buffers."
  (when (and (derived-mode-p 'pdf-view-mode)
             (fboundp 'pdf-view-current-page)
             (fboundp 'pdf-cache-number-of-pages))
    (ignore-errors
      (fff-mode-line--text (format "Page %d/%d" (pdf-view-current-page)
                                   (pdf-cache-number-of-pages))))))

(defun fff-mode-line--major-mode ()
  "Return the name of the major mode."
  (fff-mode-line--text (format-mode-line mode-name) 'fff-mode-line-mode))

(defun fff-mode-line--join (parts)
  "Join the non-nil PARTS of a mode line side, two spaces apart."
  (mapconcat #'identity (delq nil parts) (fff-mode-line--gap 2)))

(defun fff-mode-line-left ()
  "Return the left side of the mode line."
  (concat (fff-mode-line--bar)
          (fff-mode-line--gap)
          (fff-mode-line--join
           (list (fff-mode-line--evil)
                 (fff-mode-line--macro)
                 (fff-mode-line--matches)
                 (fff-mode-line--state)
                 (fff-mode-line--name)
                 (fff-mode-line--host)
                 (fff-mode-line--selection)))))

(defun fff-mode-line-right ()
  "Return the right side of the mode line."
  (concat (fff-mode-line--join
           (list (fff-mode-line--flymake)
                 (fff-mode-line--page)
                 (fff-mode-line--major-mode)))
          (fff-mode-line--gap)))

(defvar fff-mode-line-format
  '("%e"
    (:eval (fff-mode-line-left))
    mode-line-format-right-align
    (:eval (fff-mode-line-right)))
  "The mode line of every buffer; see the commentary above.")

(defun fff-header-line--set-variant (name)
  "Switch the path header line to the look NAME, a symbol, right away."
  (setq fff-header-line-variant name)
  (fff-header-line-style)
  (force-mode-line-update t))

(defun fff-header-line-select-variant ()
  "Pick a look for the path header line, previewing each candidate.
Moving through the candidates applies each one at once; RET keeps the
selected look and C-g goes back to the one before.  The choice lasts
for the session.  To keep one, set `fff-header-line-variant'."
  (interactive)
  (require 'consult)
  (let ((saved fff-header-line-variant))
    (consult--read
     (mapcar (lambda (variant) (symbol-name (car variant)))
             fff-header-line-variants)
     :prompt "Header line: "
     :require-match t
     :sort nil
     :default (symbol-name saved)
     ;; Preview on every move, whatever `consult-preview-key' says.
     :preview-key 'any
     :state (lambda (action cand)
              (when (memq action '(preview return))
                (fff-header-line--set-variant
                 (if cand (intern cand) saved)))))
    (message "Header line: %s" fff-header-line-variant)))

(provide 'fff-ui)
;;; fff-ui.el ends here
