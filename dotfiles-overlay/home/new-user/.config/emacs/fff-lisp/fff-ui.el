;;; fff-ui.el --- Theme, display, menu and audio commands -*- lexical-binding: t; -*-

;;; Commentary:

;; Personal commands, split out of the old fff-functions.el.

;;; Code:

;;;; Theme and Display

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

(defun fff-increase-font-size ()
  "Increase the font size."
  (interactive)
  (let ((current-height (face-attribute 'default :height)))
    (set-face-attribute 'default nil :height (+ current-height 10))
    (message "Font size increased")))

(defun fff-decrease-font-size ()
  "Decrease the font size."
  (interactive)
  (let ((current-height (face-attribute 'default :height)))
    (set-face-attribute 'default nil :height (- current-height 10))
    (message "Font size decreased")))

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

;;;; Sticky Header (topsy)

;; Header functions for `topsy-mode-functions' that behave like VS Code's
;; sticky scroll: show the scope the window's top line is inside, and
;; nothing when it is not inside one.  Stock topsy shows whatever
;; `beginning-of-defun' lands on, which is often the previous defun or the
;; top line itself.

(defvar-local fff-topsy--cache nil
  "(KEY . HEADER) from the last `fff-topsy-enclosing-defun' call.")

(defun fff-topsy-enclosing-defun ()
  "Return the first line of the defun enclosing the window's top line, or nil."
  (let ((key (list (window-start) (buffer-chars-modified-tick))))
    (if (equal key (car fff-topsy--cache))
        (cdr fff-topsy--cache)
      (cdr (setq fff-topsy--cache
                 (cons key (fff-topsy--enclosing-defun (window-start))))))))

(defun fff-topsy--enclosing-defun (top)
  "Return the first line of the innermost defun enclosing TOP, or nil.
A defun whose first line is TOP is visible, so it does not count."
  (when (> top (point-min))
    (save-excursion
      (goto-char top)
      (let (found)
        ;; Walk back through defun starts until one encloses TOP.  Stop at
        ;; the first one at column 0 that does not: top-level defuns do not
        ;; nest, so nothing further back can enclose TOP.
        (while (and (not found)
                    (let ((pos (point)))
                      (and (beginning-of-defun) (< (point) pos))))
          (let ((start (point))
                (end (save-excursion (end-of-defun) (point))))
            (cond ((and (< start top) (> end top)) (setq found start))
                  ((zerop (current-indentation)) (goto-char (point-min))))))
        (when found
          (goto-char found)
          (font-lock-ensure (point) (pos-eol))
          (buffer-substring (point) (pos-eol)))))))

(defun fff-topsy-outline-heading ()
  "Return the outline headings enclosing the window's top line, or nil.
For markdown and other `outline-regexp' modes; nested headings are
joined with \" › \"."
  (let ((top (window-start)))
    (save-excursion
      (goto-char top)
      (when (ignore-errors (outline-back-to-heading t) t)
        ;; A heading on the top line itself is already visible.
        (when (= (point) top)
          (ignore-errors (outline-up-heading 1 t)))
        (when (< (point) top)
          (font-lock-ensure (point) top)
          (let ((headings (list (buffer-substring (point) (pos-eol)))))
            (while (ignore-errors (outline-up-heading 1 t) t)
              (push (buffer-substring (point) (pos-eol)) headings))
            (string-join headings " › ")))))))

(defun fff-window-stool-outline-context (pos)
  "Return the outline headings enclosing POS, outermost first.
For `window-stool-major-mode-functions-alist' in markdown and other
`outline-regexp' modes; each heading line ends with a newline."
  (goto-char pos)
  (when (ignore-errors (outline-back-to-heading t) t)
    (font-lock-ensure (point) pos)
    (let ((headings (list (concat (buffer-substring (point) (pos-eol)) "\n"))))
      (while (ignore-errors (outline-up-heading 1 t) t)
        (push (concat (buffer-substring (point) (pos-eol)) "\n") headings))
      headings)))

;; window-stool draws its context as the `display' string of one overlay
;; that covers the window's top two lines.  The functions below rebuild
;; that string so that, like VS Code's sticky scroll:
;; - every row shows its own line number (the overlay counts as one buffer
;;   line, so native line numbers would label every context row with the
;;   top line's number, or leave them blank);
;; - the context rows are syntax highlighted, have their own background and
;;   a thin line under the last one, so they stand apart from the code.

(defface fff-window-stool-context
  '((((type tty)) :foreground "cyan")
    (t nil))
  "Face of window-stool context rows.
In graphical frames it is added under the syntax highlighting, and with
no background of its own the rows take the header line's, looked up each
time the overlay is built so that it follows theme changes.  On text
terminals it replaces the highlighting: the Linux console has no dim
background to spare, so the rows stand out by colour instead.")

(defface fff-window-stool-separator
  '((((type tty)) :foreground "cyan")
    (t :inherit shadow))
  "Face of the line under the window-stool context.
A thin underline in graphical frames, a row of box-drawing characters on
text terminals, which cannot draw thin lines.")

(defun fff-window-stool--line-numbered (fn pos)
  "Call window-stool context FN at POS and tag its strings with line numbers.
Each returned string gets an `fff-line' text property holding its line
number, and is re-read from the buffer so it is fontified.  The list
always ends with POS's own line, as `window-stool-get-indentation-context-from'
does; window-stool counts that line in `window-stool-n-from-bottom'."
  (let* ((ctx (save-excursion (funcall fn pos)))
         (top-line (line-number-at-pos pos))
         (lines '()))
    (save-excursion
      ;; Context strings are whole buffer lines, outermost first, so one
      ;; upward pass from POS finds them all in order.
      (goto-char pos)
      (let ((wanted (reverse (mapcar (lambda (s)
                                       (string-trim-right
                                        (substring-no-properties s) "\n"))
                                     ctx)))
            (line top-line))
        (while (and wanted (> line 0))
          (when (string= (buffer-substring-no-properties (pos-bol) (pos-eol))
                         (car wanted))
            (push line lines)
            (pop wanted))
          (setq line (1- line))
          (forward-line -1))))
    (when (eq fn #'window-stool-get-indentation-context-from)
      (setq lines (fff-window-stool--enclosing lines top-line)))
    (unless (eql (car (last lines)) top-line)
      (setq lines (append lines (list top-line))))
    (save-excursion
      (mapcar (lambda (line)
                (goto-char (point-min))
                (forward-line (1- line))
                (font-lock-ensure (pos-bol) (pos-eol))
                (propertize (concat (buffer-substring (pos-bol) (pos-eol)) "\n")
                            'fff-line line))
              lines))))

(defun fff-window-stool--enclosing (lines top-line)
  "Return the LINES that open a block still open at TOP-LINE.
LINES are line numbers, ascending.  A line opens such a block when every
non-blank line after it, up to the first non-blank line at or after
TOP-LINE, is indented more than it.

`window-stool-get-indentation-context-from' does not check this.  With a
blank top line it takes the nearest non-blank line above as context, and
it adds whatever `beginning-of-defun' finds, so at top level it shows
unrelated lines: a comment at the top of the file, `package', the end of
the previous function.  It also skips short lines like \"z = 3\", and then
shows a method the line is not in."
  (save-excursion
    (goto-char (point-min))
    (forward-line (1- top-line))
    ;; Start from the first non-blank line at or after TOP-LINE: a blank
    ;; top line is inside whatever block that line is in.
    (while (and (looking-at-p "[ \t]*$") (not (eobp)))
      (forward-line 1))
    (let ((min-indent (if (looking-at-p "[ \t]*$")
                          0
                        (current-indentation)))
          (line (line-number-at-pos))
          (wanted (reverse (seq-filter (lambda (l) (< l top-line)) lines)))
          (kept '()))
      (while (and wanted (> line 1))
        (forward-line -1)
        (setq line (1- line))
        (unless (looking-at-p "[ \t]*$")
          (let ((indent (current-indentation)))
            (when (eql line (car wanted))
              (pop wanted)
              (when (< indent min-indent)
                (push line kept)))
            (setq min-indent (min min-indent indent)))))
      (append kept (seq-filter (lambda (l) (>= l top-line)) lines)))))

(defun fff-window-stool--wrap-fn ()
  "Set up line numbers for window-stool in this buffer.
Wrap the context function to tag line numbers.  For `window-stool-mode-hook'."
  (when window-stool-mode
    ;; Size line numbers for the whole buffer, as VS Code does, so that the
    ;; overlay's gutters can match the native ones exactly.
    (setq-local display-line-numbers-width-start t)
    ;; The mode sets `window-stool-fn' afresh each time it is turned on,
    ;; before this hook runs, so it is never wrapped twice.
    (let ((fn window-stool-fn))
      (setq-local window-stool-fn
                  (lambda (pos) (fff-window-stool--line-numbered fn pos))))))

(defun fff-window-stool--gutter (line width)
  "Return the line-number gutter for LINE, WIDTH digits wide, or \"\".
Matches native `display-line-numbers': the number right-aligned in
WIDTH + 1 columns and a space, in the `line-number' face.  LINE nil gives
a blank gutter."
  (if (not (eq display-line-numbers t))
      ""
    (propertize (concat (string-pad (if line (number-to-string line) "")
                                    (1+ width) nil t)
                        " ")
                ;; Never `line-number-current-line': the overlay is only
                ;; rebuilt on scroll, so that would go stale as point
                ;; moves, and `scroll-margin' keeps point off these rows.
                'face 'line-number)))

(defun fff-window-stool--restyle (window _display-start)
  "Rebuild the window-stool overlay in WINDOW's buffer.
For `:after' advice on `window-stool-single-overlay', which has just set
the overlay's `display' from `window-stool--prev-ctx'."
  (with-current-buffer (window-buffer window)
    (let ((ov window-stool-overlay))
      (when (and (overlayp ov) (overlay-buffer ov) window-stool--prev-ctx)
        (let* ((top (overlay-start ov))
               (top-line (line-number-at-pos top))
               ;; Native width with `display-line-numbers-width-start' t:
               ;; digits of the buffer's last line number.
               (width (max (or display-line-numbers-width 1)
                           (length (number-to-string
                                    (line-number-at-pos (point-max))))))
               ;; Rows replace native line numbers with drawn gutters, so
               ;; the whole text area is theirs, less the gutter and the
               ;; last column, which would wrap.
               (gutter-px (string-pixel-width
                           (fff-window-stool--gutter nil width)))
               (body-px (window-body-width window t))
               (max-cols (max 10 (1- (/ (- body-px gutter-px)
                                        (frame-char-width
                                         (window-frame window))))))
               (gui (display-graphic-p (window-frame window)))
               (bg (or (face-background 'fff-window-stool-context)
                       (face-background 'header-line nil t)))
               (sep (face-foreground 'fff-window-stool-separator nil t))
               (rows
                (mapcar
                 (lambda (s)
                   (concat (fff-window-stool--gutter
                            (get-text-property 0 'fff-line s) width)
                           (truncate-string-to-width (string-trim-right s "\n")
                                                     max-cols)
                           "\n"))
                 (seq-filter (lambda (s)
                               (let ((l (get-text-property 0 'fff-line s)))
                                 (and l (< l top-line))))
                             window-stool--prev-ctx))))
          (if gui
              ;; Background on every context row, and a thin line under
              ;; the last one.  :extend carries both to the window edge.
              (progn
                (dolist (row rows)
                  (add-face-text-property 0 (length row)
                                          `(:background ,bg :extend t) t row)
                  (add-face-text-property 0 (length row)
                                          'fff-window-stool-context t row))
                (when rows
                  (let ((last-row (car (last rows))))
                    (add-face-text-property
                     0 (length last-row)
                     `(:underline (:color ,(or sep 'foreground-color)
                                   :position t)
                       :extend t)
                     nil last-row))))
            ;; Text terminal: recolour the context rows (the face goes
            ;; first so it wins over font-lock), then a separator row.
            (dolist (row rows)
              (add-face-text-property 0 (length row)
                                      'fff-window-stool-context nil row))
            (when rows
              (setq rows
                    (append rows
                            (list (concat
                                   (propertize
                                    (make-string
                                     (1- (window-body-width window))
                                     (if (char-displayable-p ?─) ?─ ?-))
                                    'face 'fff-window-stool-separator)
                                   "\n"))))))
          ;; The overlay covers the top line and the one after it: show
          ;; both from the buffer, numbered.
          (save-excursion
            (goto-char top)
            (let ((first (progn (font-lock-ensure (point) (pos-eol))
                                (buffer-substring (point) (pos-eol))))
                  (second (progn (forward-line 1)
                                 (font-lock-ensure (point) (pos-eol))
                                 (buffer-substring (point) (pos-eol)))))
              (overlay-put ov 'display-line-numbers-disable
                           (eq display-line-numbers t))
              (overlay-put ov 'display
                           (concat (apply #'concat rows)
                                   (fff-window-stool--gutter top-line width)
                                   first "\n"
                                   (fff-window-stool--gutter (1+ top-line) width)
                                   second)))))))))

(defvar-local fff-window-stool--wheel-pixels 0
  "Precise-scroll pixels not yet turned into whole lines.")

(defun fff-window-stool--pixel-scroll (orig event)
  "Scroll window-stool buffers by whole lines; call ORIG with EVENT otherwise.
Around advice for `pixel-scroll-precision'.  Pixel scrolling moves through
the overlay, which is one tall row, without changing the window start, so
window-stool never redraws it and it slides out of view.  Precise
(touchpad) deltas are summed and scrolled a line at a time instead."
  (let ((window (mwheel-event-window event)))
    (when (framep window)
      (setq window (frame-selected-window window)))
    (if (not (and (windowp window)
                  (nth 4 event)
                  (buffer-local-value 'window-stool-mode (window-buffer window))))
        (funcall orig event)
      (with-selected-window window
        (let* ((height (default-line-height))
               ;; Positive deltas scroll towards the start of the buffer.
               (pixels (+ fff-window-stool--wheel-pixels (cdr (nth 4 event))))
               (lines (truncate pixels height)))
          (setq fff-window-stool--wheel-pixels (- pixels (* lines height)))
          (unless (zerop lines)
            (when (overlayp window-stool-overlay)
              (delete-overlay window-stool-overlay))
            (set-window-vscroll nil 0 t)
            (condition-case nil
                (if (> lines 0) (scroll-down lines) (scroll-up (- lines)))
              ((beginning-of-buffer end-of-buffer) nil))
            ;; Scrolling towards the start leaves point near the bottom.
            ;; The overlay, rebuilt at redisplay, adds rows above it and
            ;; would push point out of view, making redisplay scroll back.
            ;; Keep point clear of the bottom by the overlay's extra rows.
            (when (> lines 0)
              (let* ((extra (let ((n (+ window-stool-n-from-top
                                        window-stool-n-from-bottom)))
                              (if (zerop n) 10 n)))
                     (last-row (- (window-body-height) 1 scroll-margin extra)))
                (when (and (> last-row 0)
                           (> (count-screen-lines (window-start) (point))
                              last-row))
                  (move-to-window-line last-row))))))))))

(provide 'fff-ui)
;;; fff-ui.el ends here
