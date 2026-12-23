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

(defun fff-devdocs-contents ()
  "Pick an entry from the contents of this devdocs document and go to it.
The entries are listed in the document's own order, with the page being
read as the default."
  (interactive)
  (let* ((current (or (car devdocs--stack)
                      (user-error "Not reading a devdocs document")))
         (entries (append (devdocs--index (alist-get 'doc current) 'entries)
                          nil))
         (names (mapcar (lambda (entry) (alist-get 'name entry)) entries))
         (page (car (split-string (or (alist-get 'path current) "") "#")))
         (default (alist-get 'name
                             (seq-find (lambda (entry)
                                         (equal (alist-get 'path entry) page))
                                       entries)))
         (name (completing-read
                (format-prompt "Contents" default)
                ;; Keep the document's order: no sorting by the
                ;; completion UI.
                (lambda (string predicate action)
                  (if (eq action 'metadata)
                      '(metadata (display-sort-function . identity)
                                 (cycle-sort-function . identity))
                    (complete-with-action action names string predicate)))
                nil t nil nil default)))
    (devdocs--render (seq-find (lambda (entry)
                                 (equal (alist-get 'name entry) name))
                               entries))))

;; Run the code examples of a Rust book from its devdocs page.  With
;; the cursor anywhere in an example, either
;;   C-c C-c  (fff-devdocs-run-block)   compile and run it as it is, or
;;   C-c '    (fff-devdocs-edit-block)  copy it to a Rust buffer; change
;;            it there, run the buffer with C-c C-c, leave with C-c '.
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
As \\[org-edit-src-exit] leaves the buffer Org opens for a source block."
  (interactive)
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
;; There is no block to save back to, so saving is plain `save-buffer',
;; which asks for a file to keep the example in.
(fff-leader-set-key-for-mode 'fff-devdocs-example-mode "c '"
                             #'fff-devdocs-example-quit)
(fff-leader-set-key-for-mode 'fff-devdocs-example-mode "c k"
                             #'fff-devdocs-example-quit)
(fff-leader-set-key-for-mode 'fff-devdocs-example-mode "x s" #'save-buffer)

;; devdocs leaves no mark on a code block once it is drawn, so mark each
;; one as it is inserted.  The value is a new list for every block:
;; text properties are compared with `eq', so two blocks with nothing
;; between them still count as two.
(defun fff-devdocs-mark-block (fn dom)
  "Call FN, `devdocs--tag-pre', on DOM, and mark the text as one code block.
The `fff-devdocs-block' property holds a list (LANGUAGE FULL): the
block's language, and its code with the lines the book hides, as
`rustbooks' leaves it in a data-full attribute.  Each is a string, or
nil when the page does not say.

The block is colored by the mode `fff-devdocs-block-modes' gives its
language, when the language has no mode of its own."
  (let* ((start (point))
         (language (dom-attr dom 'data-language))
         (wanted (and language (intern (concat language "-mode"))))
         (mode (cdr (assoc language fff-devdocs-block-modes))))
    (if (and mode (fboundp mode) (not (fboundp wanted)))
        (cl-letf (((symbol-function wanted) mode))
          (funcall fn dom))
      (funcall fn dom))
;; devdocs colors a code block with the major mode named after its
;; language: `rust-mode' for rust.  Only `rust-ts-mode' is installed, so
;; Rust code would stay plain.  Name the mode to use instead; it stands
;; in under the name devdocs looks for while the block is drawn.
(defvar fff-devdocs-block-modes '(("rust" . rust-ts-mode))
  "Major modes that color devdocs code blocks, as (LANGUAGE . MODE).
For a LANGUAGE with no LANGUAGE-mode of its own.")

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

(defun fff-devdocs-edit-block ()
  "Copy the code block the cursor is in to a new buffer, and go there.
The buffer is a scratch copy with no tie to the page: change it, run it
\\<fff-devdocs-example-mode-map>with \\[quickrun], and kill it when done.
The copy has the lines the book hides.  Code from a Rust document gets
Rust mode."
  (interactive)
  (let* ((code (fff-devdocs-block-code))
         (rust (fff-devdocs-rust-p (current-buffer)))
         (buffer (generate-new-buffer
                  (if rust "*rust-example*" "*devdocs-example*"))))
    (with-current-buffer buffer
      (insert code "\n")
      (goto-char (point-min))
      (when rust (rust-ts-mode))
      (set-buffer-modified-p nil)
      (fff-devdocs-example-mode 1))
    (pop-to-buffer buffer)))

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
