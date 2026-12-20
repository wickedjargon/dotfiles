;;; emsync.el --- straight.el side of the emsync tool -*- lexical-binding: t -*-

;;; Commentary:
;; Batch helper for ~/.local/bin/emsync, which does the git work itself
;; and runs this file for anything that needs straight.el:
;;
;;   emacs --batch --init-directory DIR -l emsync.el -f emsync-main CMD ARGS
;;
;; Commands:
;;   install        clone missing packages and tree-sitter grammars
;;   state          declared packages, built packages (repo, dependencies),
;;                  recipe repos and missing grammars; no cloning or building
;;   rebuild [PKG]  force a rebuild of the named packages, or of all
;;   test           load early-init.el and init.el like a real start
;;
;; Output protocol: stdout carries only lines for emsync, TAB-separated:
;;   new NAME / fail NAME ERROR / json OBJECT
;; Everything straight.el and Emacs say goes to stderr, which emsync
;; keeps in a log file.
;;
;; Declared packages are the use-package forms with :straight in init.el
;; and fff-modules/*.el.

;;; Code:

(require 'json)
(require 'subr-x)
(require 'seq)

(defvar emsync--failed '() "List of (NAME . ERROR) for failed steps.")

(defun emsync--out (kind &rest fields)
  "Print one protocol line: KIND and FIELDS, TAB-separated."
  (princ (concat (string-join
                  (cons kind (mapcar (lambda (f)
                                       (replace-regexp-in-string
                                        "[\t\n]+" " " (format "%s" f)))
                                     fields))
                  "\t")
                 "\n")))

(defun emsync--fail (name err)
  (push (cons name err) emsync--failed)
  (emsync--out "fail" name err))

;;;; Config parsing

(defun emsync--config-files ()
  "init.el plus every file in fff-modules/."
  (cons (expand-file-name "init.el" user-emacs-directory)
        (file-expand-wildcards
         (expand-file-name "fff-modules/*.el" user-emacs-directory))))

(defun emsync--keyword-value (form keyword)
  "Value after KEYWORD in the use-package body FORM."
  (let ((rest form) result)
    (while rest
      (cond ((eq (car rest) keyword) (setq result (cadr rest) rest nil))
            ((keywordp (car rest)) (setq rest (cddr rest)))
            (t (setq rest (cdr rest)))))
    result))

(defun emsync--extract-packages (file)
  "straight.el specs (symbol or recipe) of the use-package forms in FILE."
  (let (packages)
    (with-temp-buffer
      (insert-file-contents file)
      (goto-char (point-min))
      (while (re-search-forward "(use-package " nil t)
        (let ((start (match-beginning 0)))
          (goto-char start)
          (condition-case nil
              (let ((form (read (current-buffer))))
                (when (eq (car-safe form) 'use-package)
                  (let ((name (cadr form))
                        (val (emsync--keyword-value (cddr form) :straight)))
                    (cond ((eq val t) (push name packages))
                          ((and val (listp val))
                           (push (if (keywordp (car val)) (cons name val) val)
                                 packages))))))
            (error (goto-char (1+ start)))))))
    (nreverse packages)))

(defun emsync--declared ()
  "Every package spec declared in the config."
  (apply #'append (mapcar #'emsync--extract-packages (emsync--config-files))))

(defun emsync--spec-name (spec)
  (symbol-name (if (consp spec) (car spec) spec)))

(defun emsync--treesit-langs ()
  "The value of `fff-treesit-langs' as written in the config files."
  (catch 'found
    (dolist (file (emsync--config-files))
      (with-temp-buffer
        (insert-file-contents file)
        (goto-char (point-min))
        (condition-case nil
            (while t
              (let ((form (read (current-buffer))))
                (when (and (eq (car-safe form) 'defvar)
                           (eq (nth 1 form) 'fff-treesit-langs))
                  (throw 'found (eval (nth 2 form) t)))))
          (end-of-file nil))))
    nil))

(defun emsync--grammar-dir ()
  (expand-file-name "tree-sitter" (or (bound-and-true-p straight-base-dir)
                                      user-emacs-directory)))

(defun emsync--missing-grammars ()
  (let ((treesit-extra-load-path (list (emsync--grammar-dir))))
    (seq-remove #'treesit-language-available-p (emsync--treesit-langs))))

;;;; straight.el

(defvar bootstrap-version)

(defun emsync--bootstrap (allow-download)
  "Load straight.el; download it first if missing and ALLOW-DOWNLOAD."
  (let ((bootstrap-file (expand-file-name
                         "straight/repos/straight.el/bootstrap.el"
                         (or (bound-and-true-p straight-base-dir)
                             user-emacs-directory)))
        (bootstrap-version 7))
    (unless (file-exists-p bootstrap-file)
      (unless allow-download
        (emsync--fail "straight.el" "not installed: run emsync install")
        (kill-emacs 1))
      (with-current-buffer
          (url-retrieve-synchronously
           "https://raw.githubusercontent.com/radian-software/straight.el/develop/install.el"
           'silent 'inhibit-cookies)
        (goto-char (point-max))
        (eval-print-last-sexp)))
    (load bootstrap-file nil 'nomessage)))

(defun emsync--use (spec clone)
  "`straight-use-package' SPEC, collecting errors instead of stopping.
With CLONE, missing packages are cloned and reported as new; without,
they are skipped."
  (let ((name (emsync--spec-name spec)) was-missing)
    (condition-case err
        (progn
          (straight-use-package
           spec (lambda (_package available)
                  (setq was-missing (not available))
                  (and was-missing (not clone))))
          (when (and was-missing clone) (emsync--out "new" name)))
      (error (emsync--fail name (error-message-string err))))))

(defun emsync--use-all (clone)
  (dolist (spec (emsync--declared)) (emsync--use spec clone)))

(defun emsync--finish ()
  "Exit with status 1 if anything failed."
  (kill-emacs (if emsync--failed 1 0)))

;;;; Commands

(defun emsync--install-grammars ()
  (let ((langs (emsync--missing-grammars))
        (out-dir (emsync--grammar-dir)))
    (when langs
      (straight-use-package 'treesit-auto)
      (require 'treesit-auto)
      (add-to-list 'treesit-extra-load-path out-dir)
      (let ((treesit-language-source-alist
             (treesit-auto--build-treesit-source-alist)))
        (dolist (lang langs)
          (condition-case err
              (progn
                (treesit-install-language-grammar lang out-dir)
                (unless (treesit-language-available-p lang)
                  (error "Built, but Emacs cannot load it"))
                (emsync--out "new" (format "grammar %s" lang)))
            (error (emsync--fail (format "grammar %s" lang)
                                 (error-message-string err)))))))))

(defun emsync-cmd-install (_args)
  (emsync--bootstrap t)
  (emsync--use-all t)
  (emsync--install-grammars)
  (emsync--finish))

(defun emsync--dependency-names (package)
  "Names (strings) of PACKAGE's dependencies, from the build cache.
Older straight.el keeps them as a list of names, newer as an alist of
(NAME . MIN-VERSION): `straight--get-dependencies' reads either."
  (vconcat
   (delq nil (mapcar (lambda (dep)
                       (let ((name (if (consp dep) (car dep) dep)))
                         (cond ((stringp name) name)
                               ((and name (symbolp name)) (symbol-name name)))))
                     (straight--get-dependencies package)))))

(defun emsync-cmd-state (_args)
  (emsync--bootstrap nil)
  (straight--load-build-cache)
  (let ((builds (make-hash-table :test #'equal)))
    (maphash (lambda (package data)
               (puthash package
                        (list :repo (plist-get (nth 2 data) :local-repo)
                              :deps (emsync--dependency-names package))
                        builds))
             straight--build-cache)
    (emsync--out
     "json"
     (json-encode
      (list :declared (vconcat (mapcar #'emsync--spec-name (emsync--declared)))
            :recipe_repos (vconcat
                           (mapcar #'symbol-name
                                   (cons 'straight straight-recipe-repositories)))
            :builds builds
            :grammars_missing (vconcat (mapcar #'symbol-name
                                               (emsync--missing-grammars))))))))

(defun emsync-cmd-rebuild (args)
  (emsync--bootstrap nil)
  ;; Register everything first so straight knows each package's recipe.
  (emsync--use-all nil)
  (if (null args)
      (condition-case err (straight-rebuild-all)
        (error (emsync--fail "all" (error-message-string err))))
    (dolist (pkg args)
      (condition-case err (straight-rebuild-package pkg)
        (error (emsync--fail pkg (error-message-string err))))))
  (emsync--finish))

(defun emsync-cmd-test (_args)
  "Load the config like a real start and report what went wrong."
  (let ((early (expand-file-name "early-init.el" user-emacs-directory))
        (init (expand-file-name "init.el" user-emacs-directory)))
    (condition-case err
        (progn
          (when (file-exists-p early) (load early nil t))
          (load init nil t)
          (run-hooks 'after-init-hook 'emacs-startup-hook))
      (error (emsync--fail "init" (error-message-string err))))
    ;; A test must not save recentf, savehist and the like over the real
    ;; ones when this batch Emacs exits.
    (setq kill-emacs-hook nil)
    (when-let* ((buf (get-buffer "*Warnings*")))
      (with-current-buffer buf
        (dolist (line (split-string (buffer-string) "\n" t "[ \t]+"))
          (emsync--fail "warning" line))))
    (emsync--finish)))

(defun emsync-main ()
  "Entry point: run the command named by the first remaining argument."
  (let* ((cmd (pop command-line-args-left))
         (args (prog1 command-line-args-left (setq command-line-args-left nil)))
         (fn (intern-soft (format "emsync-cmd-%s" cmd))))
    (unless (fboundp fn)
      (emsync--fail "emsync.el" (format "unknown command %S" cmd))
      (kill-emacs 2))
    (funcall fn args)
    (kill-emacs 0)))

;;; emsync.el ends here
