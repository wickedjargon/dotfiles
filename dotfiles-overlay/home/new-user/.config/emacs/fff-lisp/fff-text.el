;;; fff-text.el --- Text editing, filtering and clipboard commands -*- lexical-binding: t; -*-

;;; Commentary:

;; Personal commands, split out of the old fff-functions.el.

;;; Code:

;;;; Text Editing

(defun fff-remove-blank-lines ()
  (interactive)
  (flush-lines "^\s*$" (point-min) (point-max)))

(defun fff-remove-extra-blank-lines ()
  "Remove extra blank lines, keeping a single blank line between blocks of code."
  (interactive)
  (save-excursion
    (goto-char (point-min))
    (while (re-search-forward "\n\\{3,\\}" nil t)
      (replace-match "\n\n"))

    ;; Remove any leading blank lines at the start of the buffer
    (goto-char (point-min))
    (when (looking-at-p "\n+")
      (replace-match ""))

    ;; Remove any trailing blank lines at the end of the buffer
    (goto-char (point-max))
    (skip-chars-backward "\n")
    (delete-region (point) (point-max))))

(defun fff-remove-newlines ()
  (interactive)
  (save-restriction
    (narrow-to-region (point) (mark))
    (goto-char (point-min))
    (while (search-forward "\n" nil t) (replace-match "" nil t))))

(defun fff-dos-to-unix ()
  "Translate contents of buffer from dos format to unix format Replace \r\n with \n."
  (interactive)
  (save-excursion
    (goto-char (point-min))
    (while
        (search-forward "\r\n" () t)
      (replace-match "\n"))
    ()))

(defun fff-insert-tab()
  (interactive)
  (insert "	"))

(defun fff-insert-4-spaces()
  (interactive)
  (insert "    "))

(defun fff-clear-line ()
  "Deletes the current line"
  (interactive)
  (progn
    (delete-region
     (line-beginning-position)
     (line-end-position))
    (evil-delete-backward-char-and-join)))

(defun fff-title-case-region-or-line (@begin @end)
  (interactive
   (if (use-region-p)
       (list (region-beginning) (region-end))
     (let (
           $p1
           $p2
           ($skipChars ""))
       (progn
         (skip-chars-backward $skipChars (line-beginning-position))
         (setq $p1 (point))
         (skip-chars-forward $skipChars (line-end-position))
         (setq $p2 (point)))
       (list $p1 $p2))))
  (let* (
         ($strPairs []))
    (save-excursion
      (save-restriction
        (narrow-to-region @begin @end)
        (upcase-initials-region (point-min) (point-max))
        (let ((case-fold-search nil))
          (mapc
           (lambda ($x)
             (goto-char (point-min))
             (while
                 (search-forward (aref $x 0) nil t)
               (replace-match (aref $x 1) "FIXEDCASE" "LITERAL")))
           $strPairs))))))

(defun fff-mark-gt-point-exchange ()
  (if (>  (mark) (point))
      (exchange-point-and-mark)))

(defun fff-wrap-with-function-call (function-name)
  (interactive "sFunction name:")
  (if (and transient-mark-mode mark-active)
      (progn
        (setq text-end ")")
        (setq function-name (concat function-name "("))
        (fff-mark-gt-point-exchange)
        (goto-char (region-end))
        (insert text-end)
        (goto-char (region-beginning))
        (insert function-name))
    (progn
      (setq text-end ")")
      (setq function-name (concat function-name "("))
      (setq bds (bounds-of-thing-at-point 'symbol))
      (goto-char (cdr bds))
      (insert text-end)
      (goto-char (car bds))
      (insert function-name))))

(defun fff-regions-content ()
  "Return the selected region as a string."
  (if (use-region-p)
      (buffer-substring (region-beginning) (region-end))))

(defun fff-replace-spaces-with-dashes (beg end)
  "Replace spaces with dashes in the region from BEG to END."
  (interactive "r")
  (save-excursion
    (save-restriction
      (narrow-to-region beg end)
      (goto-char beg)
      (while (search-forward " " nil t)
        (replace-match "-")))))

(defun fff-replace-spaces-with-underscores (beg end)
  "Replace spaces with dashes in the region from BEG to END."
  (interactive "r")
  (save-excursion
    (save-restriction
      (narrow-to-region beg end)
      (goto-char beg)
      (while (search-forward " " nil t)
        (replace-match "_")))))

(defun fff-upper-camel-case-region ()
  "Capitalize the first letter of each word in the region and remove the spaces between words."
  (interactive)
  (let ((start (region-beginning))
        (end (region-end)))
    (save-excursion
      (goto-char start)
      (while (re-search-forward "\\b\\w" end t)
        (replace-match (upcase (match-string 0)) t))
      (goto-char start)
      (while (re-search-forward " +" end t)
        (replace-match "")))))

(defun fff-insert-lambda-symbol ()
  "Insert λ."
  (interactive)
  (insert "λ"))

(defun fff-delete-to-beginning-of-line ()
  "Delete from point to the beginning of the line."
  (interactive)
  (delete-region (point-at-bol) (point)))

(defun fff-indent-buffer ()
  "Indent the entire buffer."
  (interactive)
  (save-excursion
    (indent-region (point-min) (point-max) nil)))

(defun fff-delete-trailing-whitespace-in-dir (dir)
  "Delete trailing whitespace in all files in the specified directory."
  (interactive "DDirectory: ")
  (let ((files (directory-files-recursively dir ".*\\.\\(el\\|c\\|h\\)$"))) ;; Adjusted to exclude .txt
    (dolist (file files)
      (with-temp-buffer
        (insert-file-contents file)
        (delete-trailing-whitespace)
        (write-region (point-min) (point-max) file)))))

(defun fff-indent-region ()
  "Call `indent-region` interactively."
  (interactive)
  (call-interactively 'indent-region))

(defun fff-insert-current-date ()
  "Insert the current date in the format YYYY-MM-DD."
  (interactive)
  (insert (format-time-string "%Y-%m-%d")))

(defun fff-insert-date ()
  "Insert the current date in YYYY-MM-DD format."
  (interactive)
  (insert (format-time-string "%Y-%m-%d")))

(defun fff-insert-time ()
  "Insert the current time in 12-hour format with AM/PM."
  (interactive)
  (insert (format-time-string "%I:%M:%S %p")))

(defun fff-insert-date-and-time ()
  "Insert the current date and time in 'YYYY-MM-DD (Day, Mon DD) HH:MM:SS AM/PM' format."
  (interactive)
  (insert (format-time-string "%Y-%m-%d (%a, %b %d) %I:%M:%S %p")))

(defun fff-remove-dos-eol ()
  "Do not show ^M in files containing mixed UNIX and DOS line endings."
  (interactive)
  (setq buffer-display-table (make-display-table))
  (aset buffer-display-table ?\^M []))

(defun fff-delete-till-beginning-of-line ()
  "Delete from the current point to the beginning of the line."
  (interactive)
  (let ((start (point)))
    (beginning-of-line)
    (delete-region (point) start)))

(defun fff-capitalize-sentences (beg end)
  "Capitalize the first letter of each sentence in the selected region.
   Works by moving sentence-by-sentence and upcasing the first word character found."
  (interactive "r")
  (save-excursion
    (save-restriction
      ;; Narrow to the region so we don't accidentally modify outside it
      (narrow-to-region beg end)
      (goto-char (point-min))
      (while (not (eobp))
        ;; Skip non-word chars (like spaces, tabs, quotes, parens)
        (skip-syntax-forward "^w")
        ;; If we aren't at the end of the buffer, upcase the character
        (unless (eobp)
          (upcase-region (point) (1+ (point))))
        ;; Jump to the end of the current sentence to prepare for the next loop
        (forward-sentence)))))


(defun fff-down-list-back ()
  (interactive)
  (down-list -1)
  )

;;;; Comments

(defun fff-comment-delete (arg)
  "Delete the first comment on this line, if any.  Don't touch
the kill ring.  With prefix ARG, delete comments on that many
lines starting with this one."
  (interactive "P")
  (comment-normalize-vars)
  (dotimes (_i (prefix-numeric-value arg))
    (save-excursion
      (beginning-of-line)
      (let ((cs (comment-search-forward (line-end-position) t)))
        (when cs
          (goto-char cs)
          (skip-syntax-backward " ")
          (setq cs (point))
          (comment-forward)
          (delete-region cs (if (bolp) (1- (point)) (point)))
          (indent-according-to-mode))))
    (if arg (forward-line 1))))

(defun fff-comment-delete-dwim (beg end arg)
  "Delete comments without touching the kill ring.  With active
region, delete comments in region.  With prefix, delete comments
in whole buffer.  With neither, delete comments on current line."
  (interactive "r\nP")
  (let ((lines (cond (arg
                      (count-lines (point-min) (point-max)))
                     ((region-active-p)
                      (count-lines beg end)))))
    (save-excursion
      (when lines
        (goto-char (if arg (point-min) beg)))
      (fff-comment-delete (or lines 1)))))

(defun fff-comment-delete-all ()
  (interactive)
  (fff-comment-delete-dwim (point-min) (point-max) +1))

(defun fff-comment ()
  "Comments or uncomments the region or the current line if there's no active region."
  (interactive)
  (let (beg end)
    (if (region-active-p)
        (setq beg (region-beginning)
              end (region-end))
      (setq beg (line-beginning-position)
            end (line-end-position)))
    (comment-or-uncomment-region beg end)
    (next-line)))


;;;; Search and Filter

(defun fff-filter-lines-with-regex (regex)
  "Filter lines in the current buffer to show only those matching REGEX,
but only if the buffer is read-only."
  (interactive "sEnter regex to filter lines: ")
  (if buffer-read-only
      (let ((inhibit-read-only t))
        (goto-char (point-min))
        (delete-non-matching-lines regex))
    (message "This command only works in read-only buffers.")))

(defun fff-filter-out-lines-with-regex-writable (regex)
  "Remove lines in the current buffer that match REGEX,
but only if the buffer is read-only."
  (interactive "sEnter regex to filter out lines: ")
  (let ((inhibit-read-only t))
    (goto-char (point-min))
    (while (re-search-forward regex nil t)
      (beginning-of-line)
      (let ((beg (point)))
        (forward-line 1)
        (delete-region beg (point))))))

(defun fff-filter-out-lines-with-regex (regex)
  "Remove lines in the current buffer that match REGEX,
but only if the buffer is read-only."
  (interactive "sEnter regex to filter out lines: ")
  (if buffer-read-only
      (let ((inhibit-read-only t))
        (goto-char (point-min))
        (while (re-search-forward regex nil t)
          (beginning-of-line)
          (let ((beg (point)))
            (forward-line 1)
            (delete-region beg (point)))))
    (message "This command only works in read-only buffers.")))

(defun fff-filter-lines-with-regex-writable (regex)
  "Filter lines in the current buffer to show only those matching REGEX,
but only if the buffer is read-only."
  (interactive "sEnter regex to filter lines: ")
  (let ((inhibit-read-only t))
    (goto-char (point-min))
    (delete-non-matching-lines regex))
  (message "This command only works in read-only buffers."))

(defun fff-filter-lines-with-regex-undo (regex)
  "just revert the buffer"
  (interactive)
  (revert-buffer))

(defun fff-hide-lines-in-region (start end)
  "Hide lines in the region from START to END."
  (interactive "r")
  (let ((overlay (make-overlay start end)))
    (overlay-put overlay 'invisible t)
    (overlay-put overlay 'intangible t)
    (overlay-put overlay 'isearch-open-invisible
                 'delete-overlay)))

(defun fff-filter-out-lines-without-keybinding ()
  "Remove lines in the current buffer that do not contain a keybinding in brackets."
  (interactive)
  (if buffer-read-only
      (let ((inhibit-read-only t))
        (goto-char (point-min))
        (while (not (eobp))
          (if (not (re-search-forward " \\([^(]*\\)([^)]+)" (line-end-position) t))
              (delete-region (line-beginning-position) (line-end-position)))
          (forward-line 1)))
    (message "This command only works in read-only buffers.")))


;;;; Clipboard

(defun fff-send-to-clipboard (x)
  (with-temp-buffer
    (insert x)
    (clipboard-kill-region (point-min) (point-max))))


;;;; Markdown

;; md-mode's two dwim commands (https://codeberg.org/rnkn/md-mode), on
;; top of markdown-mode's own list, checkbox and table commands.

(declare-function markdown-heading-at-point "markdown-mode")
(declare-function markdown-insert-list-item "markdown-mode")
(declare-function markdown-code-block-at-point-p "markdown-mode")
(declare-function markdown-edit-code-block "markdown-mode")
(declare-function markdown-do "markdown-mode")
(declare-function markdown-footnote-text-positions "markdown-mode")
(declare-function markdown-footnote-marker-positions "markdown-mode")
(declare-function markdown-link-p "markdown-mode")
(declare-function markdown-wiki-link-p "markdown-mode")
(declare-function markdown-gfm-task-list-item-at-point "markdown-mode")
(declare-function markdown-table-at-point-p "markdown-mode")
(defvar markdown-regex-link-reference)
(defvar markdown-regex-reference-definition)

(defun fff--markdown-atx-hashes (&optional pos)
  "The #s of the ATX heading on the line at POS, or nil.
Uses markdown-mode's parse, so a # line in a code block is no heading."
  (save-excursion
    (when pos (goto-char pos))
    (syntax-propertize (line-end-position))
    (beginning-of-line)
    (when (looking-at "\\(#+\\)[ \t]")
      (let ((hashes (match-string-no-properties 1)))
        ;; This check sets the match data, so read the #s first.
        (and (markdown-heading-at-point (point)) hashes)))))

(defun fff--markdown-previous-hashes ()
  "The #s of the closest ATX heading above point, or nil."
  (save-excursion
    (let (hashes)
      (while (and (not hashes) (zerop (forward-line -1)))
        (setq hashes (fff--markdown-atx-hashes)))
      hashes)))

(defun fff-markdown-insert-dwim ()
  "Insert the Markdown element the context calls for.
On an empty line, insert a heading at the level of the previous
one, or a top-level one.  On a heading, insert a new heading of the
same level.  Anywhere else, insert a list item as
`markdown-insert-list-item' does: a checklist item continues as an
unchecked one."
  (interactive)
  (let ((hashes (fff--markdown-atx-hashes)))
    (cond ((and (bolp) (eolp))
           (insert (or (fff--markdown-previous-hashes) "#") " "))
          (hashes
           ;; Mid-heading, the rest of it becomes the new heading's text.
           (delete-horizontal-space)
           (insert "\n" hashes " "))
          (t
           (call-interactively #'markdown-insert-list-item)))))

(defun fff--markdown-do-applies-p ()
  "Non-nil if `markdown-do' has something to do at point.
Its own tests, without its fallback of inserting a checkbox."
  (or (markdown-footnote-text-positions)
      (markdown-footnote-marker-positions)
      (thing-at-point-looking-at markdown-regex-link-reference)
      (thing-at-point-looking-at markdown-regex-reference-definition)
      (markdown-link-p)
      (markdown-wiki-link-p)
      (markdown-gfm-task-list-item-at-point)
      (markdown-table-at-point-p)))

(defvar fff-markdown-run-aliases
  '(("py" . "python") ("python3" . "python")
    ("sh" . "shellscript") ("bash" . "shellscript") ("shell" . "shellscript")
    ("zsh" . "shellscript")
    ("cpp" . "c++") ("cxx" . "c++") ("cs" . "c#") ("csharp" . "c#")
    ("rs" . "rust") ("golang" . "go")
    ("js" . "javascript") ("ts" . "typescript")
    ("rb" . "ruby") ("pl" . "perl") ("hs" . "haskell") ("kt" . "kotlin")
    ("ex" . "elixir") ("jl" . "julia")
    ("el" . "elisp") ("emacs-lisp" . "elisp")
    ("cl" . "lisp") ("common-lisp" . "lisp"))
  "Alist of (FENCE . LANGUAGE) for `fff-markdown-run-code-block'.
FENCE is a name written after a code block's opening fence, in lower
case, and LANGUAGE the name quickrun has for that language.  A fence
that already uses quickrun's name, like rust or python, needs no entry.")

;; From quickrun and sh-script.  Declared so that `let' binds them
;; dynamically here, before either is loaded.
(defvar quickrun-option-cmdkey)
(defvar quickrun--command-key-table)
(defvar quickrun--language-alist)
(defvar sh-shell)
(declare-function quickrun "quickrun")

(defun fff-markdown--quickrun-key (lang)
  "Return quickrun's command key for the fence language LANG.
Every language quickrun supports has an entry in its table of defaults;
for a language with several implementations the entry names the one
that is installed, like c/gcc for c.  Signal an error when quickrun
does not know the language, or none of its implementations is installed."
  (require 'quickrun)
  (let* ((name (downcase lang))
         (key (gethash (or (cdr (assoc name fff-markdown-run-aliases)) name)
                       quickrun--command-key-table)))
    (cond ((not key)
           (user-error "No way to run a %s block" lang))
          ;; With no implementation installed the entry is the bare
          ;; language name, which is not a command quickrun can run.
          ((not (assoc key quickrun--language-alist))
           (user-error "Nothing installed to run a %s block" lang))
          (t key))))

(defun fff-markdown-run-code-block ()
  "Run the fenced code block at point with quickrun, as Org runs one.
The block runs on its own, as a whole program: nothing is shared with
the other blocks of the file.  Its language must be one quickrun
supports, under quickrun's name or one in `fff-markdown-run-aliases'."
  (interactive)
  (let* ((bounds (or (markdown-get-enclosing-fenced-block-construct)
                     (user-error "Not inside a fenced code block")))
         (lang (save-excursion (markdown-code-block-lang)))
         (key (cond ((not lang)
                     (user-error "The code block names no language"))
                    (t (fff-markdown--quickrun-key lang))))
         (indentation 0)
         code)
    (save-excursion
      (goto-char (nth 0 bounds))
      (setq indentation (current-indentation))
      (let ((begin (line-beginning-position 2)))
        (goto-char (nth 1 bounds))
        (setq code (buffer-substring-no-properties
                    begin (max begin (line-beginning-position))))))
    (when (string-blank-p code)
      (user-error "The code block is empty"))
    ;; quickrun copies the code to a file before it returns, so the
    ;; buffer is only needed for that long.
    (with-temp-buffer
      (insert code)
      ;; A block inside a list item is indented with it.
      (when (> indentation 0)
        (indent-rigidly (point-min) (point-max) (- indentation)))
      (let ((quickrun-option-cmdkey key)
            ;; quickrun runs a shell block with the buffer's `sh-shell'.
            (sh-shell (if (member (downcase lang) '("sh" "zsh"))
                          (downcase lang)
                        "bash")))
        (quickrun)))))

(defun fff-markdown-run-or-compile ()
  "Run the fenced code block at point; outside one, call `compile'."
  (interactive)
  (if (markdown-code-block-at-point-p)
      (fff-markdown-run-code-block)
    (call-interactively #'compile)))

(declare-function org-babel-execute-maybe "ob-core")

(defun fff-org-run-or-compile ()
  "Run the Org source block at point; outside one, call `compile'.
The block is run by Org itself, as \\[org-ctrl-c-ctrl-c] runs it."
  (interactive)
  (or (org-babel-execute-maybe)
      (call-interactively #'compile)))

(defun fff-markdown-dwim ()
  "Do what the Markdown at point calls for.
In a fenced code block, run it, as \\[org-ctrl-c-ctrl-c] does in Org;
\\[markdown-edit-code-block] edits it.  On a checklist item, toggle it;
in a table, align it; on a link, follow it; on a footnote or reference,
jump to its other end, as `markdown-do' does."
  (interactive)
  (cond ((markdown-code-block-at-point-p)
         (fff-markdown-run-code-block))
        ((fff--markdown-do-applies-p)
         (markdown-do))
        (t
         (user-error "Nothing to do here"))))

(defvar evil-visual-beginning)
(defvar evil-visual-end)
(declare-function pulsar-highlight-pulse "pulsar")

(defun fff--comment-face-at-p (pos)
  "Return non-nil if the text at POS is shown in a comment face."
  (seq-some (lambda (prop)
              (let ((face (get-text-property pos prop)))
                (seq-intersection (if (listp face) face (list face))
                                  '(font-lock-comment-face
                                    font-lock-comment-delimiter-face
                                    font-lock-doc-face))))
            '(face font-lock-face)))

(defun fff--comment-line-p ()
  "Return non-nil if the current line holds a comment and no code.
In a programming buffer, go by the syntax.  Anywhere else, such as a
code block in rendered documentation, go by the faces: every
character of the line that is not blank is in a comment face."
  (save-excursion
    (back-to-indentation)
    (cond ((eolp) nil)
          ((derived-mode-p 'prog-mode)
           (and (require 'newcomment nil t)
                (or (nth 4 (syntax-ppss)) ; inside a block comment
                    (comment-only-p (point) (line-end-position)))))
          (t (let ((end (line-end-position)) (all t))
               (while (and all (< (point) end))
                 (setq all (fff--comment-face-at-p (point)))
                 (forward-char)
                 (skip-chars-forward " \t" end))
               all)))))

(defun fff--comment-lines-bounds ()
  "Return the bounds of the run of comment-only lines around point.
A cons (START . END), or nil when point is not on a comment-only
line.  A blank line ends the run."
  (when (fff--comment-line-p)
    (save-excursion
      (let (start end)
        (save-excursion
          (while (and (zerop (forward-line -1)) (fff--comment-line-p)))
          (unless (fff--comment-line-p) (forward-line 1))
          (back-to-indentation)
          (setq start (point)))
        (while (and (zerop (forward-line 1)) (not (eobp))
                    (fff--comment-line-p)))
        (unless (fff--comment-line-p) (forward-line -1))
        (setq end (line-end-position))
        (cons start end)))))

(defvar erc-insert-marker)

(defun fff--erc-message-text (start end)
  "Return the ERC message between START and END, as text to speak.
Without its timestamp, and with <nick> as nick: for a pause there."
  (let ((pos start) (text ""))
    (while (< pos end)
      (let ((next (next-single-property-change pos 'field nil end)))
        (unless (eq (get-text-property pos 'field) 'erc-timestamp)
          (setq text (concat text (buffer-substring-no-properties pos next))))
        (setq pos next)))
    (replace-regexp-in-string "\\`<[@+%&~]?\\([^>\n]+\\)>" "\\1:"
                              (string-trim text))))

(defun fff--erc-messages (count)
  "Return COUNT ERC messages, starting with the one at point.
The value is ((START . END) . TEXT), or nil when point is not on a
message.  ERC marks the first character of each message with the
property `erc--msg'.  Hidden messages and date lines do not count."
  (let ((limit (or (and (bound-and-true-p erc-insert-marker)
                        (marker-position erc-insert-marker))
                   (point-max)))
        (pos (point)) start end texts)
    (when (< pos limit)
      (while (and pos (not (get-text-property pos 'erc--msg)))
        (setq pos (and (> pos (point-min))
                       (previous-single-char-property-change pos 'erc--msg)))
        (when (and pos (> pos (point-min))
                   (not (get-text-property pos 'erc--msg)))
          (setq pos (1- pos))))
      (while (and pos (< pos limit) (> count 0))
        (let ((next (or (text-property-not-all (1+ pos) limit 'erc--msg nil)
                        limit)))
          (unless (or (invisible-p pos)
                      (eq (get-text-property pos 'erc--msg) 'datestamp))
            (push (fff--erc-message-text pos next) texts)
            (setq start (or start pos)
                  end next
                  count (1- count)))
          (setq pos next)))
      (when texts
        (cons (cons start (save-excursion
                            (goto-char end)
                            (skip-chars-backward " \t\n" start)
                            (point)))
              ;; A blank line, so that there is a pause between them.
              (string-join (nreverse texts) "\n\n"))))))

(defconst fff--list-item-regexp
  "[ \t]*\\(?:[-*+•◦▪‣·●○–]\\|[0-9]\\{1,3\\}[.)]\\)[ \t]+[^ \t\n]"
  "Matches the start of a list item, from the start of its line.")

(defun fff--paragraph-bounds (count)
  "Return the bounds of COUNT paragraphs, from the one at point.
A cons (START . END), without the blank lines around them.

In shells and agent-shell (Comint) a paragraph is all the text from one
prompt to the next.  Here blank lines end one there too, as elsewhere.

Each item of a list is a paragraph, except in code, where a line can
begin with a minus or a star."
  (let* ((comint (derived-mode-p 'comint-mode))
         (paragraph-start (if comint
                              (concat (default-value 'paragraph-start)
                                      "\\|" paragraph-start)
                            paragraph-start))
         (paragraph-separate (if comint
                                 (default-value 'paragraph-separate)
                               paragraph-separate))
         (paragraph-start (if (derived-mode-p 'prog-mode)
                              paragraph-start
                            (concat fff--list-item-regexp
                                    "\\|" paragraph-start))))
    (save-excursion
      (forward-paragraph)
      (backward-paragraph)
      (skip-chars-forward " \t\n")
      (let ((start (point)))
        (forward-paragraph count)
        (skip-chars-backward " \t\n")
        (cons start (max start (point)))))))

;; The text of a PDF buffer is the PDF file itself; pdf-tools gets the
;; words on a page from its server.
(defvar pdf-view-active-region)
(declare-function pdf-info-gettext "pdf-info")
(declare-function pdf-info-number-of-pages "pdf-info")
(declare-function pdf-view-active-region-text "pdf-view")
(declare-function pdf-view-current-page "pdf-view")

(defun fff--pdf-selection-text ()
  "Return the text selected in this PDF buffer, or nil without any."
  ;; A click without a drag leaves a region with a page and no edges.
  (when (cdr pdf-view-active-region)
    (let ((text (string-trim
                 (string-join (pdf-view-active-region-text) "\n"))))
      (unless (string-empty-p text) text))))

(defun fff--pdf-pages-text (count)
  "Return the text of COUNT PDF pages, from the current one."
  (let* ((page (pdf-view-current-page))
         (last (min (+ page count -1) (pdf-info-number-of-pages))))
    (string-trim
     (mapconcat (lambda (n) (pdf-info-gettext n '(0 0 1 1)))
                (number-sequence page last) "\n"))))

(defun fff-pdf-set-primary (&rest _)
  "Make the text selected in this PDF buffer the X PRIMARY selection.
Other programs do so for what is selected in them, but pdf-tools does
not.  Super+s speaks that selection, and a middle click pastes it."
  (when-let* ((text (fff--pdf-selection-text)))
    (gui-set-selection 'PRIMARY text)))

(defun fff-speak (&optional arg)
  "Speak the selection aloud, or the paragraph at point without one.
On a comment-only line, in a programming buffer or in a code block
of rendered documentation, speak the comment lines around point and
none of the code.  In an ERC buffer, speak the message at point,
with the name of its sender.  With a numeric prefix ARG, speak that
many whole paragraphs, or ERC messages, starting with the one at
point: the count is the total, as in Vim.  In a PDF, speak the
selection, or the current page without one; ARG counts pages.  While
something is being spoken, stop it instead.  Uses the `speak' script,
like Super+s outside Emacs.  The text that it
starts to speak is flashed, unless it is a selection, to show what
was picked."
  (interactive "P")
  (let* ((count (and arg (max 1 (prefix-numeric-value arg))))
         ;; In shells, output and input are different fields.  A line
         ;; would seem to end where one begins.
         (inhibit-field-text-motion t)
         (pdf (derived-mode-p 'pdf-view-mode))
         (visual (eq (bound-and-true-p evil-state) 'visual))
         (selection (or visual (use-region-p)))
         (messages (and (not selection)
                        (derived-mode-p 'erc-mode)
                        (fff--erc-messages (or count 1))))
         (bounds (cond (pdf nil)
                       (messages (car messages))
                       (visual (cons evil-visual-beginning evil-visual-end))
                       (selection (cons (region-beginning) (region-end)))
                       ;; The comment at point, without the code near it.
                       ((and (not count) (fff--comment-lines-bounds)))
                       ;; The paragraphs, without the blank lines around them.
                       (t (fff--paragraph-bounds (or count 1)))))
         (text (cond (pdf (or (and (not count) (fff--pdf-selection-text))
                              (fff--pdf-pages-text (or count 1))))
                     (messages (cdr messages))
                     (t (string-trim
                         (buffer-substring-no-properties
                          (car bounds) (cdr bounds)))))))
    (when (string-empty-p text)
      (user-error "Nothing to speak here"))
    (unless (executable-find "speak")
      (user-error "The speak script is not installed"))
    ;; Not a selection, which shows already, and not when this press
    ;; stops the playback: speak keeps a pidfile while it is speaking.
    (when (and bounds
               (not selection)
               (not (file-exists-p
                     (expand-file-name "speak.pid"
                                       (or (getenv "XDG_RUNTIME_DIR") "/tmp"))))
               (require 'pulsar nil t))
      (pulsar-highlight-pulse bounds))
    ;; 0: do not wait for it.  --toggle: stop if it is already speaking.
    (call-process-region text nil "speak" nil 0 nil "--toggle" "-")))

(provide 'fff-text)
;;; fff-text.el ends here
