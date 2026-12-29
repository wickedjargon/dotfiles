;;; fff-emacs-docs.el --- help, info and documentation lookup -*- lexical-binding: t; -*-

;;; Commentary:

;; Extracted from init.el.  Loaded via `fff-require' in init.el, so an
;; error in this file is reported but does not stop the rest of init.

;;; Code:

;;; Docs / Lookup

(use-package help :ensure nil
  :custom
  (help-window-select t)   ; Focus the help window immediately
  :hook
  (help-fns-describe-function-functions . shortdoc-help-fns-examples-function))

(use-package apropos :ensure nil :defer t
  :custom
  ;; By default `apropos-documentation' (and `apropos-value') only search
  ;; what is preloaded in Emacs itself, never package code: C-u M-x
  ;; apropos-documentation RET epub finds nov-mode, plain M-x doesn't.
  ;; Always search everything; it costs a little speed.
  (apropos-do-all t))

(use-package info :ensure nil :defer t
  :init
  (add-hook 'Info-mode-hook (lambda ()
                              (define-key Info-mode-map  (kbd "M-n") #'Info-search-next)
                              (define-key Info-mode-map (kbd "M-p") #'fff-Info-search-previous))))

(use-package devdocs :straight t :defer t
  :init
  (add-hook 'devdocs-mode-hook (lambda () (visual-line-mode +1)))
  :config
  ;; evil-collection binds ]] / [[ to the next/previous page, but not the
  ;; C-j / C-k pair it gives Info for the same motion; add them.  With
  ;; `rustbooks' documents the pages are in reading order.
  ;;
  ;; gt goes to the book's first page, as evil-collection's gt goes to
  ;; an Info manual's Top node.  In devdocs buffers this replaces evil's
  ;; gt (next tab), as it does in Info.
  (with-eval-after-load 'evil
    (evil-define-key 'normal devdocs-mode-map
      (kbd "C-j") #'devdocs-next-page
      (kbd "C-k") #'devdocs-previous-page
      (kbd "gt") #'devdocs-first-page
      ;; evil-collection has devdocs's <tab> (next link) here too.
      (kbd "<tab>") #'fff-devdocs-contents))
  ;; <tab> lists the document's contents, as it shows the outline of a
  ;; PDF (here and in zathura).  It replaces devdocs's <tab>, which goes
  ;; to the next link.
  (define-key devdocs-mode-map (kbd "<tab>") #'fff-devdocs-contents)
  ;; The keys Org has for a source block: run it, and edit it in a
  ;; buffer of its own.  The commands are defined below.
  (define-key devdocs-mode-map (kbd "C-c C-c") #'fff-devdocs-run-block)
  (define-key devdocs-mode-map (kbd "C-c '") #'fff-devdocs-edit-block)
  ;; C-c c and SPC c c run it too, in place of `compile'.
  (fff-set-run-key 'devdocs-mode devdocs-mode-map #'fff-devdocs-run-block)
  ;; SPC c ' for C-c '.
  (fff-leader-set-key-for-mode 'devdocs-mode "c '" #'fff-devdocs-edit-block))

;; The contents of the document being read: its index entries, which for
;; a `rustbooks' book are its chapters and sections in reading order.
(defvar devdocs--stack)
(declare-function devdocs--index "devdocs")
(declare-function devdocs--render "devdocs")

;; Vertico's own state, used to start the list on the page being read.
(defvar vertico--input)
(declare-function vertico--update "vertico")
(declare-function vertico--goto "vertico")

(defun fff-devdocs-contents ()
  "Pick an entry from the contents of this devdocs document and go to it.
The entries are always listed in the document's own order, whatever was
picked before, and the list starts on the page being read."
  (interactive)
  (let* ((current (or (car devdocs--stack)
                      (user-error "Not reading a devdocs document")))
         (entries (append (devdocs--index (alist-get 'doc current) 'entries)
                          nil))
         (names (mapcar (lambda (entry) (alist-get 'name entry)) entries))
         (page (car (split-string (or (alist-get 'path current) "") "#")))
         (here (seq-position entries page
                             (lambda (entry page)
                               (equal (alist-get 'path entry) page))))
         (name (minibuffer-with-setup-hook
                   (lambda ()
                     ;; Start on the page being read.  It is not given as
                     ;; the default: Vertico moves a default to the top
                     ;; of the list, out of the document's order.
                     (when (and here (boundp 'vertico--input) vertico--input)
                       (vertico--update)
                       (vertico--goto here)))
                 (completing-read
                  "Contents: "
                  ;; Keep the document's order: no sorting by the
                  ;; completion UI.
                  (lambda (string predicate action)
                    (if (eq action 'metadata)
                        '(metadata (display-sort-function . identity)
                                   (cycle-sort-function . identity))
                      (complete-with-action action names string predicate)))
                  nil t))))
    (devdocs--render (seq-find (lambda (entry)
                                 (equal (alist-get 'name entry) name))
                               entries))))

;; A bookmark (C-x r m) in a devdocs buffer holds the page, but not the
;; place on it.  Save that too, and go there on a jump (C-x r b).
(declare-function bookmark-prop-get "bookmark" (bookmark-name-or-record prop))

(defun fff-devdocs-bookmark-add-place (record)
  "Return the bookmark RECORD of a devdocs page with the cursor's place.
That is the position, and the text there: lines break elsewhere when the
window has another width, and then the position is off."
  (append record
          `((position . ,(point))
            (fff-text . ,(buffer-substring-no-properties
                          (point) (min (point-max) (+ (point) 80)))))))

(defun fff-devdocs-go-to-place (position text)
  "Go to TEXT on this page, where it is nearest to POSITION.
To POSITION itself if TEXT is not on the page.  The home page uses this
too, to open a book where I stopped reading it (fff-lisp/fff-home.el)."
  (let* ((words (split-string (or text "")))
         (case-fold-search nil)
         (best nil))
    (when words
      (save-excursion
        (goto-char (point-min))
        (while (re-search-forward
                (mapconcat #'regexp-quote words "[ \t\n]+") nil t)
          (when (or (null best)
                    (< (abs (- (match-beginning 0) position))
                       (abs (- best position))))
            (setq best (match-beginning 0))))))
    (goto-char (or best (min position (point-max))))))

(defun fff-devdocs-bookmark-go-to-place (bookmark)
  "Go to the place on the page that BOOKMARK holds, if it has one.
It is the saved text, where it is nearest to the saved position."
  (when-let* ((position (bookmark-prop-get bookmark 'position)))
    (fff-devdocs-go-to-place position (bookmark-prop-get bookmark 'fff-text))))

(with-eval-after-load 'devdocs
  (advice-add 'devdocs--make-bookmark :filter-return
              #'fff-devdocs-bookmark-add-place)
  (advice-add 'devdocs--bookmark-handler :after
              #'fff-devdocs-bookmark-go-to-place))

;; Run the code examples of a Rust book from its devdocs page.  With
;; the cursor anywhere in an example, either
;;   C-c C-c  (fff-devdocs-run-block)   compile and run it as it is, or
;;   C-c '    (fff-devdocs-edit-block)  copy it to a Rust buffer; change
;;            it there, run the buffer with C-c C-c, leave with C-c '.
;;            The copy is a file in a scratch Cargo project, so Eglot
;;            and rust-analyzer work in it (see `fff-rust-examples-dir').
;; C-c c and SPC c c run the code as well, in both places.
;; For part of an example, or text that is not in a code block, select
;; it and use M-x quickrun-region.
;; Only whole programs (with a `fn main', no crates) compile.
;;
;; A book hides the lines of an example that are beside its point: the
;; `fn main' around it, imports, earlier definitions.  The page shows
;; the example as the book does, without them; running or copying it
;; uses the whole of it, which `rustbooks' keeps in the page's HTML.

;; quickrun picks the language from the file name or the major mode; a
;; devdocs buffer has neither, and it would ask.  Name the language
;; while the buffer shows a Rust document.  The one *devdocs* buffer is
;; reused for every document, so this is set at each page, not in
;; `devdocs-mode-hook'.
(defun fff-devdocs-rust-p (buffer)
  "Non-nil if BUFFER shows a page of a Rust devdocs document."
  (and (buffer-live-p buffer)
       (provided-mode-derived-p (buffer-local-value 'major-mode buffer)
                                'devdocs-mode)
       (string-prefix-p
        "rust" (or (car (buffer-local-value 'devdocs-current-docs buffer))
                   ""))))

(defun fff-devdocs-set-quickrun-language (buffer)
  "Tell quickrun that the code in the devdocs BUFFER is Rust, or forget it.
Return BUFFER: this is advice on the return value of `devdocs--render'."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (if (fff-devdocs-rust-p buffer)
          (setq-local quickrun-option-cmdkey "rust")
        (kill-local-variable 'quickrun-option-cmdkey))))
  buffer)

(with-eval-after-load 'devdocs
  (advice-add 'devdocs--render :filter-return
              #'fff-devdocs-set-quickrun-language))

(defun fff-devdocs-example-quit ()
  "Kill this copy of a code block and close its window.
As \\[org-edit-src-exit] leaves the buffer Org opens for a source block.
A copy in the scratch project is thrown away without a question, changed
or not."
  (interactive)
  (when (fff-rust-examples-file-p buffer-file-name)
    (set-buffer-modified-p nil))
  (quit-window t))

(defvar-keymap fff-devdocs-example-mode-map
  :doc "Keys for a buffer holding a copy of a devdocs code block."
  "C-c C-c" #'quickrun
  "C-c '" #'fff-devdocs-example-quit
  "C-c C-k" #'fff-devdocs-example-quit
  "C-c k" #'fff-devdocs-example-quit)

(define-minor-mode fff-devdocs-example-mode
  "Minor mode for a copy of a devdocs code block: \\[quickrun] runs it."
  :lighter " Example")

(fff-set-run-key 'fff-devdocs-example-mode fff-devdocs-example-mode-map
                 #'quickrun)
;; SPC c ', SPC c k and SPC x s, for the C-c ', C-c C-k and C-x C-s of
;; an edit buffer.
;; There is no block to save back to, so saving is plain `save-buffer'.
;; For a Rust example that saves the scratch copy, which does not last
;; (see `fff-rust-examples-dir'); to keep one, write it somewhere else
;; with C-x C-w.
(fff-leader-set-key-for-mode 'fff-devdocs-example-mode "c '"
                             #'fff-devdocs-example-quit)
(fff-leader-set-key-for-mode 'fff-devdocs-example-mode "c k"
                             #'fff-devdocs-example-quit)
(fff-leader-set-key-for-mode 'fff-devdocs-example-mode "x s" #'save-buffer)

;; devdocs leaves no mark on a code block once it is drawn, so mark each
;; one as it is inserted.  The value is a new list for every block:
;; text properties are compared with `eq', so two blocks with nothing
;; between them still count as two.
;; devdocs colors a code block with the major mode named after its
;; language: `rust-mode' for rust.  Only `rust-ts-mode' is installed, so
;; Rust code would stay plain.  Name the mode to use instead; it stands
;; in under the name devdocs looks for while the block is drawn.
(defvar fff-devdocs-block-modes '(("rust" . rust-ts-mode))
  "Major modes that color devdocs code blocks, as (LANGUAGE . MODE).
For a LANGUAGE with no LANGUAGE-mode of its own.")

(defun fff-devdocs-mark-block (fn dom)
  "Call FN, `devdocs--tag-pre', on DOM, and mark the text as one code block.
The `fff-devdocs-block' property holds a list (LANGUAGE FULL): the
block's language, and its code with the lines the book hides, as
`rustbooks' leaves it in a data-full attribute.  Each is a string, or
nil when the page does not say.

The block is colored by the mode `fff-devdocs-block-modes' gives its
language, when the language has no mode of its own.

The block starts on a line of its own.  devdocs draws it in a temporary
buffer, where it is at the start of a line already, and so would put it
right after a caption such as \"Filename: src/lib.rs\"."
  (unless (bolp)
    (insert "\n"))
  (let* ((start (point))
         (language (dom-attr dom 'data-language))
         (wanted (and language (intern (concat language "-mode"))))
         (mode (cdr (assoc language fff-devdocs-block-modes))))
    (if (and mode (fboundp mode) (not (fboundp wanted)))
        (cl-letf (((symbol-function wanted) mode))
          (funcall fn dom))
      (funcall fn dom))
    (put-text-property start (point) 'fff-devdocs-block
                       (list (dom-attr dom 'data-language)
                             (dom-attr dom 'data-full)))))

(with-eval-after-load 'devdocs
  (advice-add 'devdocs--tag-pre :around #'fff-devdocs-mark-block))

(defun fff-devdocs-block-bounds ()
  "The start and end, as a cons, of the code block the cursor is in.
Blank lines around the code are left out.  Signal an error when the
cursor is not in a code block."
  (let ((block (or (get-text-property (point) 'fff-devdocs-block)
                   ;; At the end of a block's last line the cursor is
                   ;; already past the block.
                   (and (> (point) (point-min))
                        (get-text-property (1- (point)) 'fff-devdocs-block)))))
    (unless block
      (user-error "The cursor is not in a code block"))
    (let* ((pos (if (eq block (get-text-property (point) 'fff-devdocs-block))
                    (point)
                  (1- (point))))
           (beg (or (previous-single-property-change
                     (1+ pos) 'fff-devdocs-block)
                    (point-min)))
           (end (or (next-single-property-change pos 'fff-devdocs-block)
                    (point-max))))
      (save-excursion
        (goto-char beg)
        (skip-chars-forward " \t\n" end)
        (setq beg (line-beginning-position))
        (goto-char end)
        (skip-chars-backward " \t\n" beg)
        (cons beg (point))))))

(defun fff-devdocs-block-code ()
  "The code of the block the cursor is in, with the lines the book hides.
Without hidden lines, this is the code as shown on the page."
  (let ((bounds (fff-devdocs-block-bounds)))
    (or (nth 1 (get-text-property (car bounds) 'fff-devdocs-block))
        (buffer-substring-no-properties (car bounds) (cdr bounds)))))

;; From quickrun.  Declared so that `let' binds it dynamically here,
;; before quickrun is loaded.
(defvar quickrun-option-cmdkey)

(defun fff-devdocs-run-block ()
  "Compile and run the code block the cursor is in, with quickrun.
The lines the book hides are part of what runs."
  (interactive)
  (let ((code (fff-devdocs-block-code))
        (language (bound-and-true-p quickrun-option-cmdkey)))
    ;; quickrun copies the code to a file before it returns, so the
    ;; buffer is only needed for that long.
    (with-temp-buffer
      (insert code)
      (let ((quickrun-option-cmdkey language))
        (quickrun)))))

;; A Rust example is copied to a file of a real Cargo project, not to a
;; buffer with no file: rust-analyzer needs a file in a crate, and then
;; Eglot starts in it as in any Rust file.  Each file in src/bin is a
;; program of its own, so every example keeps its own `fn main', and one
;; rust-analyzer serves them all.
(defvar fff-rust-examples-dir "~/.cache/rust-examples/"
  "Scratch Cargo project that holds the Rust examples being edited.
`fff-devdocs-edit-block' makes it when it is missing, and writes each
example to src/bin/DOCUMENT-PAGE-NUMBER.rs, over what was there.  The
files do not last: examples no buffer visits are deleted when the next
one is copied.  Cargo.toml is left alone once made, so crates the
examples need can be added to it.")

(defun fff-rust-examples-file-p (file)
  "Non-nil if FILE is an example in `fff-rust-examples-dir'."
  (and file
       (file-in-directory-p file (expand-file-name "src/bin/"
                                                   fff-rust-examples-dir))))

(defun fff-rust-examples--make-project ()
  "Make the scratch Cargo project if it, or a part of it, is missing."
  (let* ((root (file-name-as-directory
                (expand-file-name fff-rust-examples-dir)))
         (manifest (expand-file-name "Cargo.toml" root))
         ;; `project-vc-extra-root-markers' has this name: it makes the
         ;; directory a project, which Eglot starts the server in.
         (marker (expand-file-name ".project" root)))
    (make-directory (expand-file-name "src/bin/" root) t)
    (unless (file-exists-p manifest)
      (write-region "[package]\nname = \"rust-examples\"\nversion = \"0.0.0\"\n\
edition = \"2024\"\n\n[dependencies]\n" nil manifest nil 'silent))
    (unless (file-exists-p marker)
      (write-region "" nil marker nil 'silent))))

(defun fff-rust-examples--file (name code)
  "Write CODE to the example file NAME.rs and return the file's name.
Make the scratch project first if it is missing, and delete the
examples that no buffer visits."
  (let* ((root (file-name-as-directory
                (expand-file-name fff-rust-examples-dir)))
         (bin (expand-file-name "src/bin/" root))
         (file (expand-file-name (concat name ".rs") bin)))
    (fff-rust-examples--make-project)
    ;; The playground is not an example: it stays (see `fff-playground').
    (dolist (old (directory-files bin t "\\.rs\\'"))
      (unless (or (equal old file) (get-file-buffer old)
                  (equal (file-name-base old) "playground"))
        (delete-file old)))
    ;; Start from the book's version: drop a copy that is still open.
    (when-let* ((buffer (get-file-buffer file)))
      (with-current-buffer buffer (set-buffer-modified-p nil))
      (kill-buffer buffer))
    (write-region (concat code "\n") nil file nil 'silent)
    file))

(defun fff-devdocs--block-number ()
  "The number of the code block the cursor is in, counting from 1."
  (let ((end (car (fff-devdocs-block-bounds)))
        (pos (point-min))
        (count 0))
    (while (and pos (<= pos end))
      (when (get-text-property pos 'fff-devdocs-block)
        (setq count (1+ count)))
      (setq pos (next-single-property-change pos 'fff-devdocs-block)))
    count))

(defun fff-devdocs--example-name ()
  "A file name for the code block the cursor is in: DOCUMENT-PAGE-NUMBER.
Only letters, digits, `-' and `_', as Cargo wants for a program."
  (let-alist (car devdocs--stack)
    (let ((clean (lambda (string)
                   (replace-regexp-in-string
                    "[^a-z0-9]+" "_"
                    (downcase (car (split-string (or string "") "#")))))))
      (format "%s-%s-%d"
              (funcall clean (alist-get 'slug .doc))
              (funcall clean .path)
              (fff-devdocs--block-number)))))

(defun fff-devdocs-edit-block ()
  "Copy the code block the cursor is in to a new buffer, and go there.
The buffer is a scratch copy with no tie to the page: change it, run it
\\<fff-devdocs-example-mode-map>with \\[quickrun], and kill it when done.
The copy has the lines the book hides.

Code from a Rust document goes to a file in `fff-rust-examples-dir', a
scratch Cargo project, so that Eglot works in it.  The file is written
anew each time, from the book's version.  Other code goes to a buffer
with no file."
  (interactive)
  (let* ((code (fff-devdocs-block-code))
         (buffer
          (if (fff-devdocs-rust-p (current-buffer))
              (find-file-noselect
               (fff-rust-examples--file (fff-devdocs--example-name) code))
            (with-current-buffer (generate-new-buffer "*devdocs-example*")
              (insert code "\n")
              (goto-char (point-min))
              (set-buffer-modified-p nil)
              (current-buffer)))))
    (with-current-buffer buffer
      ;; A scratch copy: no backup files beside it.
      (setq-local make-backup-files nil)
      (fff-devdocs-example-mode 1))
    (pop-to-buffer buffer)))

;; A playground: a file to try code of my own in, as an example from a
;; book is tried in its copy.  M-x fff-playground goes to it;
;; C-c C-c, C-c c and SPC c c run it with quickrun.  It is one file for each
;; language, kept from one visit to the next, and saved like any file.
;; The Rust one is in the scratch Cargo project, for Eglot.
(defvar fff-playground-languages
  `(("rust"
     ,(expand-file-name "src/bin/playground.rs" fff-rust-examples-dir)
     "fn main() {\n    $0\n}\n"
     fff-rust-examples--make-project)
    ("python" "~/.cache/playground/playground.py" "$0\n")
    ("c" "~/.cache/playground/playground.c"
     "#include <stdio.h>\n\nint main(void)\n{\n    $0\n    return 0;\n}\n"))
  "The playground of each language, as (LANGUAGE FILE TEMPLATE [SETUP]).
`fff-playground' visits FILE.  A new or empty FILE starts as TEMPLATE,
with the cursor where it has $0.  SETUP, when given, is a function
called with no arguments before FILE is visited, to make what the file
needs around it.")

(defvar fff-playground-history nil
  "The languages given to `fff-playground', the latest first.")

(defun fff-playground-file-p (file)
  "Non-nil if FILE is a playground of `fff-playground-languages'."
  (and file
       ;; By name: the file may not exist yet, on the first visit.
       (seq-some (lambda (entry)
                   (equal (expand-file-name file)
                          (expand-file-name (nth 1 entry))))
                 fff-playground-languages)))

(defvar-keymap fff-playground-mode-map
  :doc "Keys for a playground file."
  "C-c C-c" #'quickrun)

(define-minor-mode fff-playground-mode
  "Minor mode for a playground file: \\[quickrun] runs it."
  :lighter " Playground")

(fff-set-run-key 'fff-playground-mode fff-playground-mode-map #'quickrun)

(defun fff-playground--turn-on ()
  "Turn on `fff-playground-mode' if this buffer visits a playground."
  (when (fff-playground-file-p buffer-file-name)
    ;; No backup files beside it.
    (setq-local make-backup-files nil)
    (fff-playground-mode 1)))

;; On every visit, not only through `fff-playground': the file is also
;; reached by name, and from the list of recent files.
(add-hook 'find-file-hook #'fff-playground--turn-on)

(defun fff-playground--language (ask)
  "The language for `fff-playground' to use.
That of the devdocs document being read, when it has a playground; else
the one used last.  Ask when there is neither, or when ASK is non-nil."
  (let ((names (mapcar #'car fff-playground-languages))
        (doc (and (derived-mode-p 'devdocs-mode)
                  (car (bound-and-true-p devdocs-current-docs)))))
    (or (and (not ask)
             ;; A document is named for its language, with more after
             ;; it or not: rust_book, python~3.13, c.  Not css for c.
             (or (and doc (seq-find (lambda (name)
                                      (string-match-p
                                       (concat "\\`" (regexp-quote name)
                                               "\\(?:[^a-z]\\|\\'\\)")
                                       doc))
                                    names))
                 (car (member (car fff-playground-history) names))))
        (completing-read "Playground language: " names nil t nil
                         'fff-playground-history
                         (car fff-playground-history)))))

(defun fff-playground (language)
  "Go to the playground of LANGUAGE: a file to write and run code in.
Run it \\<fff-playground-mode-map>with \\[quickrun].  The file is kept: it is
as it was left, and starts from a template only when new or empty.

LANGUAGE is one of `fff-playground-languages'.  It is that of the
devdocs document being read, when called from one; else the language
used last.  With a prefix argument, or with neither to go by, ask."
  (interactive (list (fff-playground--language current-prefix-arg)))
  (pcase-let ((`(,_ ,file ,template ,setup)
               (or (assoc language fff-playground-languages)
                   (user-error "No playground for %s" language))))
    (add-to-history 'fff-playground-history language)
    (setq file (expand-file-name file))
    (if setup
        (funcall setup)
      (make-directory (file-name-directory file) t))
    (pop-to-buffer (find-file-noselect file))
    (when (= (buffer-size) 0)
      (insert template)
      (goto-char (point-min))
      (when (search-forward "$0" nil t)
        (replace-match "" t t))
      ;; Saved at once: a language server reads the file, not the buffer,
      ;; when it first looks at the project.
      (save-buffer))))

(use-package quickrun :straight t :defer t
  :config
  ;; quickrun knows these languages by their older modes only.
  (dolist (mode '((rust-ts-mode . "rust")
                  (go-ts-mode . "go")
                  (typescript-ts-mode . "typescript")))
    (add-to-list 'quickrun--major-mode-alist mode))
  ;; quickrun calls `python', which this system does not have.
  (quickrun-add-command "python" '((:command . "python3")) :override t))

(provide 'fff-emacs-docs)
