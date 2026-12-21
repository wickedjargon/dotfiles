;;; fff-devdocs.el --- Full-text search in a devdocs book -*- lexical-binding: t; -*-

;;; Commentary:

;; devdocs.el searches entry names (`devdocs-lookup') but not the text
;; of the pages.  `fff-devdocs-grep' does: it lists every match in one
;; installed book in a grep-style buffer, and opens a match in devdocs,
;; rendered and scrolled to it, rather than in the page's raw HTML.
;;
;; The pages are matched on their visible text, with the tags taken out
;; and entities such as &lt; decoded, so a search for "Vec<T>" finds
;; "Vec&lt;T&gt;" and a phrase wrapped across two lines of HTML is found.

;;; Code:

(require 'grep)
(require 'seq)
(require 'subr-x)

(declare-function devdocs--read-document "devdocs")
(declare-function devdocs--index "devdocs")
(declare-function devdocs--doc-title "devdocs")
(declare-function devdocs-goto-page "devdocs")
(defvar devdocs-data-dir)

(defvar-local fff-devdocs-grep--search nil
  "The (DOC PATTERN) of the search shown in this buffer.")

(defun fff-devdocs-grep--regexp (pattern)
  "Regexp for PATTERN: literal words separated by any whitespace."
  (mapconcat #'regexp-quote (split-string pattern) "[[:space:]]+"))

(defun fff-devdocs-grep--fold (pattern)
  "Non-nil if PATTERN should match ignoring case: it has no capitals."
  (let ((case-fold-search nil))
    (not (string-match-p "[[:upper:]]" pattern))))

(defun fff-devdocs-grep--visible-text ()
  "Turn the HTML in this buffer into its visible text, in place.
Each line stays on the same line number as in the HTML file."
  (let ((case-fold-search t))
    (dolist (re '("<!--\\(?:.\\|\n\\)*?-->"
                  "<script\\b\\(?:.\\|\n\\)*?</script>"
                  "<style\\b\\(?:.\\|\n\\)*?</style>"
                  "<[^>]*>"))
      (goto-char (point-min))
      (while (re-search-forward re nil t)
        ;; Keep the newlines of what is removed, so line numbers hold.
        (replace-match (make-string (seq-count (lambda (c) (eq c ?\n))
                                               (match-string 0))
                                    ?\n)
                       t t)))
    (goto-char (point-min))
    (while (re-search-forward "&\\(#[xX]?[[:xdigit:]]+\\|[a-zA-Z]+\\);" nil t)
      (let* ((name (match-string 1))
             (char (cond ((string-prefix-p "#x" (downcase name))
                          (string-to-number (substring name 2) 16))
                         ((string-prefix-p "#" name)
                          (string-to-number (substring name 1)))
                         (t (alist-get name '(("lt" . ?<) ("gt" . ?>)
                                              ("amp" . ?&) ("quot" . ?\")
                                              ("apos" . ?') ("nbsp" . ?\s))
                                       nil nil #'string=)))))
        (when (characterp char)
          (replace-match (string char) t t))))))

(defun fff-devdocs-grep--files (doc pattern)
  "The HTML files of DOC that may match PATTERN, in reading order.
When ripgrep is installed, it skips the files without PATTERN's
longest word, which keeps a search of a large book quick."
  (let* ((dir (expand-file-name (alist-get 'slug doc) devdocs-data-dir))
         (word (car (sort (split-string pattern "[^[:alnum:]_]+" t)
                          (lambda (a b) (> (length a) (length b))))))
         (files
          (if (and word (executable-find "rg"))
              (let ((default-directory (file-name-as-directory dir)))
                (mapcar #'expand-file-name
                        (apply #'process-lines-ignore-status
                               "rg" "--files-with-matches" "--fixed-strings"
                               "--glob" "*.html"
                               (append (and (fff-devdocs-grep--fold pattern)
                                            '("--ignore-case"))
                                       (list "-e" word ".")))))
            (directory-files-recursively dir "\\.html\\'")))
         (order (make-hash-table :test #'equal)))
    (seq-do-indexed (lambda (page i) (puthash page i order))
                    (devdocs--index doc 'pages))
    (sort files (lambda (a b)
                  (< (gethash (fff-devdocs-grep--page dir a) order
                              most-positive-fixnum)
                     (gethash (fff-devdocs-grep--page dir b) order
                              most-positive-fixnum))))))

(defun fff-devdocs-grep--page (dir file)
  "The devdocs page path of FILE, a page of the book in DIR."
  (url-unhex-string (file-name-sans-extension (file-relative-name file dir))))

(defun fff-devdocs-grep--snippet (beg end)
  "One line of text around the match from BEG to END, the match highlighted.
A long line is cut to the words near the match."
  (let* ((squash (lambda (s) (replace-regexp-in-string "[[:space:]]+" " " s)))
         (bol (line-beginning-position))
         (eol (save-excursion (goto-char end) (line-end-position)))
         (from (max bol (- beg 80)))
         (to (min eol (+ end 120)))
         (before (buffer-substring-no-properties from beg))
         (after (buffer-substring-no-properties end to)))
    ;; Drop the word the cut went through.
    (when (> from bol)
      (setq before (replace-regexp-in-string "\\`[^[:space:]]*" "" before)))
    (when (< to eol)
      (setq after (replace-regexp-in-string "[^[:space:]]*\\'" "" after)))
    (concat
     (string-trim-left (funcall squash before))
     (propertize (funcall squash (buffer-substring-no-properties beg end))
                 'face 'match)
     (string-trim-right (funcall squash after)))))

(defun fff-devdocs-grep--insert-matches (doc pattern)
  "Insert a line for each match of PATTERN in DOC; return the count."
  (let ((dir (expand-file-name (alist-get 'slug doc) devdocs-data-dir))
        (re (fff-devdocs-grep--regexp pattern))
        (fold (fff-devdocs-grep--fold pattern))
        (results (current-buffer))
        (count 0))
    (dolist (file (fff-devdocs-grep--files doc pattern))
      (let ((page (fff-devdocs-grep--page dir file))
            (nth 0))
        (with-temp-buffer
          (insert-file-contents file)
          (fff-devdocs-grep--visible-text)
          (goto-char (point-min))
          (let ((case-fold-search fold))
            (while (re-search-forward re nil t)
              (let* ((beg (match-beginning 0))
                     (end (match-end 0))
                     (line (line-number-at-pos beg))
                     (text (save-excursion
                             (goto-char beg)
                             (fff-devdocs-grep--snippet beg end)))
                     (hit (list doc page nth re fold)))
                (with-current-buffer results
                  (insert (propertize
                           (concat (propertize page 'face 'compilation-info)
                                   ":"
                                   (propertize (number-to-string line)
                                               'face 'compilation-line-number)
                                   ": " text)
                           'fff-devdocs-hit hit)
                          "\n"))
                (setq nth (1+ nth) count (1+ count))))))))
    count))

(defun fff-devdocs-grep--run (doc pattern)
  "Fill the current buffer with the matches of PATTERN in DOC."
  (let ((inhibit-read-only t)
        (title (devdocs--doc-title doc)))
    (erase-buffer)
    (insert (format "Searching %s for \"%s\"...\n\n" title pattern))
    (redisplay)
    (let ((count (fff-devdocs-grep--insert-matches doc pattern)))
      (goto-char (point-min))
      (delete-region (point) (line-end-position))
      (insert (format "%d match%s for \"%s\" in %s"
                      count (if (= count 1) "" "es") pattern title)))
    (setq fff-devdocs-grep--search (list doc pattern))
    (goto-char (point-min))
    (forward-line 2)))

(defun fff-devdocs-grep--show (select)
  "Open the match on this line in devdocs; with SELECT, go to its window."
  (pcase-let ((`(,doc ,page ,nth ,re ,fold)
               (or (get-text-property (line-beginning-position)
                                      'fff-devdocs-hit)
                   (user-error "No match on this line"))))
    (let* ((buffer (devdocs-goto-page doc page))
           (window (display-buffer buffer)))
      (with-current-buffer buffer
        (goto-char (point-min))
        (let ((case-fold-search fold))
          ;; The NTH match of the page, or its first if rendering moved it.
          (unless (and (re-search-forward re nil t (1+ nth))
                       (goto-char (match-beginning 0)))
            (goto-char (point-min))
            (when (re-search-forward re nil t)
              (goto-char (match-beginning 0)))))
        (when window
          (set-window-point window (point))
          (with-selected-window window
            (recenter)
            (when (looking-at re)
              (pulse-momentary-highlight-region (match-beginning 0)
                                                (match-end 0))))))
      (when (and select window)
        (select-window window)))))

(defun fff-devdocs-grep-goto ()
  "Open the match on this line in devdocs and go there."
  (interactive)
  (fff-devdocs-grep--show t))

(defun fff-devdocs-grep-display ()
  "Show the match on this line in devdocs, staying in the results."
  (interactive)
  (fff-devdocs-grep--show nil))

(defun fff-devdocs-grep--move (n)
  "Move to the Nth next match line (back if N is negative)."
  (let ((pos (point)))
    (dotimes (_ (abs n))
      (forward-line (if (< n 0) -1 1))
      (while (and (not (get-text-property (point) 'fff-devdocs-hit))
                  (not (if (< n 0) (bobp) (eobp))))
        (forward-line (if (< n 0) -1 1))))
    (unless (get-text-property (point) 'fff-devdocs-hit)
      (goto-char pos)
      (user-error "No more matches"))))

(defun fff-devdocs-grep-next (n)
  "Move to the next match line, N times."
  (interactive "p")
  (fff-devdocs-grep--move n))

(defun fff-devdocs-grep-previous (n)
  "Move to the previous match line, N times."
  (interactive "p")
  (fff-devdocs-grep--move (- n)))

(defun fff-devdocs-grep--next-page (n)
  "Move to the first match of the Nth next page (back if N is negative)."
  (let ((page (lambda () (nth 1 (get-text-property (point) 'fff-devdocs-hit)))))
    (dotimes (_ (abs n))
      (let ((here (funcall page)))
        (fff-devdocs-grep--move (if (< n 0) -1 1))
        (while (equal (funcall page) here)
          (fff-devdocs-grep--move (if (< n 0) -1 1)))))
    (when (< n 0)
      ;; Land on the page's first match, not its last.
      (let ((here (funcall page)))
        (while (and (zerop (forward-line -1))
                    (equal (funcall page) here)))
        (unless (equal (funcall page) here)
          (forward-line 1))))))

(defun fff-devdocs-grep-next-page (n)
  "Move to the first match of the next page, N times."
  (interactive "p")
  (fff-devdocs-grep--next-page n))

(defun fff-devdocs-grep-previous-page (n)
  "Move to the first match of the previous page, N times."
  (interactive "p")
  (fff-devdocs-grep--next-page (- n)))

(defun fff-devdocs-grep--next-error (n &optional reset)
  "`next-error-function' of the results: show the Nth next match.
With RESET, count from the first match."
  (when reset
    (goto-char (point-min))
    (unless (get-text-property (point) 'fff-devdocs-hit)
      (fff-devdocs-grep--move 1)
      (setq n (1- n))))
  (unless (zerop n)
    (fff-devdocs-grep--move n))
  (fff-devdocs-grep--show nil))

(defun fff-devdocs-grep--revert (&rest _)
  "Run the search of this buffer again."
  (apply #'fff-devdocs-grep--run fff-devdocs-grep--search))

;; The keys of grep and compilation buffers, evil-collection's included,
;; reach these commands through the remaps.
(defvar-keymap fff-devdocs-grep-mode-map
  :parent grep-mode-map
  "<remap> <compile-goto-error>" #'fff-devdocs-grep-goto
  "<remap> <compile-mouse-goto-error>" #'fff-devdocs-grep-goto
  "<remap> <compilation-display-error>" #'fff-devdocs-grep-display
  "<remap> <compilation-next-error>" #'fff-devdocs-grep-next
  "<remap> <compilation-previous-error>" #'fff-devdocs-grep-previous
  "<remap> <compilation-next-file>" #'fff-devdocs-grep-next-page
  "<remap> <compilation-previous-file>" #'fff-devdocs-grep-previous-page
  "<remap> <recompile>" #'revert-buffer
  "<remap> <wgrep-change-to-wgrep-mode>" #'ignore
  "<remap> <grep-change-to-grep-edit-mode>" #'ignore)

(define-derived-mode fff-devdocs-grep-mode grep-mode "Devdocs-Grep"
  "Matches of `fff-devdocs-grep', one per line, as in a grep buffer.
RET opens a match in devdocs; n and p (C-j and C-k in evil) show
the next and previous match while staying here; g searches again."
  ;; The lines are not FILE:LINE locations: keep compilation from
  ;; parsing them, and handle `next-error' here.
  (setq-local compilation-error-regexp-alist nil
              next-error-function #'fff-devdocs-grep--next-error
              revert-buffer-function #'fff-devdocs-grep--revert))

;;;###autoload
(defun fff-devdocs-grep (doc pattern)
  "List every match of PATTERN in the text of the devdocs book DOC.
PATTERN is literal text; its words match across any whitespace,
and case is ignored unless it has capitals.  The matches go to a
grep-style buffer: RET opens one in devdocs, scrolled to it."
  (interactive
   (progn
     (require 'devdocs)
     (let ((doc (devdocs--read-document "Search in book: ")))
       (list doc (read-string (format "Search %s for: " (alist-get 'slug doc))
                              nil 'fff-devdocs-grep-history)))))
  (require 'devdocs)
  (when (string-blank-p pattern)
    (user-error "Nothing to search for"))
  (let ((buffer (get-buffer-create
                 (format "*devdocs-grep: %s*" (alist-get 'slug doc)))))
    (with-current-buffer buffer
      (fff-devdocs-grep-mode)
      (setq next-error-last-buffer buffer)
      (pop-to-buffer buffer)
      (fff-devdocs-grep--run doc pattern))))

(provide 'fff-devdocs)
;;; fff-devdocs.el ends here
