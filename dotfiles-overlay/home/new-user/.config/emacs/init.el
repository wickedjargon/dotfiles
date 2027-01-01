;; works with emacs version 30.1

;;; Initialization

;; Load straight.el (installed by `emsync install`)
;;
;; Why straight.el and not the built-in package.el: straight.el clones
;; each package's whole git repository, README included, while
;; package.el usually installs only the built files.  Having the READMEs
;; means I can read a package's documentation offline, with
;; `fff-open-straight-package-readme', or search all of them with
;; `fff-search-straight-package-readmes'.
;;
;; No find(1) over every package repo at each start (the default, about
;; half of the startup time).  `emsync update' rebuilds what it pulls; a
;; package file saved from Emacs is rebuilt at the next start; after
;; editing a repo any other way, run M-x straight-check-all.
(setq straight-check-for-modifications '(check-on-save find-when-checking))
(let ((bootstrap-file
       (expand-file-name
        "straight/repos/straight.el/bootstrap.el"
        (or (bound-and-true-p straight-base-dir)
            user-emacs-directory))))
  (unless (file-exists-p bootstrap-file)
    (error "straight.el is not installed. Run the following command first:\n\n  emsync install"))
  (load bootstrap-file nil 'nomessage))

;; straight.el warns on every start when a dependency is older than a
;; package asks for.  A dependency with no Version: header at all (ox-gfm,
;; wanted at 1.0 by consult-gh) can't satisfy any minimum, and pulling
;; won't fix it, so skip that case; real version conflicts still warn.
(defun fff--straight-skip-unversioned (report msg)
  "Call REPORT with MSG unless the dependency has no version number."
  (unless (string-match-p "copy without version number" msg)
    (funcall report msg)))
(advice-add 'straight--report-dependency-version-issue
            :around #'fff--straight-skip-unversioned)

;; Don't auto-clone packages — use `emsync install` instead.
;; A missing package is skipped, and listed in a warning after startup.
(defvar fff-missing-packages '()
  "Names (strings) of packages that were not installed during init.")

(defun fff--straight-skip-missing (package available)
  "Tell straight.el not to clone PACKAGE when it is not AVAILABLE.
Used as the NO-CLONE argument of `straight-use-package': a non-nil
value stops straight.el before it clones, builds or activates."
  (unless available
    (push package fff-missing-packages)
    t))

(defun fff--straight-no-clone-args (args)
  "Make ARGS of `straight-use-package' skip missing packages."
  (if (cadr args)
      args
    (append (list (car args) #'fff--straight-skip-missing) (cddr args))))

;; Only during init: afterwards, M-x straight-use-package clones as usual.
(advice-add 'straight-use-package :filter-args #'fff--straight-no-clone-args)
(add-hook 'after-init-hook
  (lambda ()
    (advice-remove 'straight-use-package #'fff--straight-no-clone-args)))

(add-hook 'emacs-startup-hook
  (lambda ()
    (when fff-missing-packages
      (display-warning
       'fff
       (format "%d package(s) not installed: %s\nInstall them with:\n  emsync install"
               (length fff-missing-packages)
               (string-join (delete-dups (reverse fff-missing-packages)) " "))))))

;;; Error-Isolated Loading

;; Modelled on prot's `prot-emacs-configure': a failure inside one block
;; or module becomes a message instead of aborting the rest of init.
;; use-package blocks already get this per-block from use-package itself.
;;
;; Failures go to the *Warnings* buffer (type `fff'), like use-package's
;; own errors.  Under `emacs --debug-init' they are not caught, so the
;; debugger shows a backtrace.

(defmacro fff-configure (&rest body)
  "Evaluate BODY, demoting any error to a message so init continues."
  (declare (indent 0))
  `(condition-case-unless-debug err
       (progn ,@body)
     ((error user-error quit)
      (display-warning
       'fff (format "Config block starting with `%S' failed: %S"
                    (car ',body) (cdr err))
       :error))))

(defun fff-require (feature)
  "Load FEATURE, demoting any error to a message so init continues."
  (condition-case-unless-debug err
      (require feature)
    (error (display-warning 'fff (format "Failed to load %s: %S" feature err)
                            :error))))

;;; Deferred Setup

;; Startup loads only what the first frame needs.  The rest waits for
;; one of two moments:
;;
;; - `fff-first-input-hook': just before the first command, or after
;;   half a second idle, whichever comes first.  For what matters only
;;   once a key is pressed: the minibuffer UI, highlights, key helpers.
;; - `fff-first-file-hook': just before the first file is visited.  For
;;   modes that act on file buffers.  They must be on before the file's
;;   major mode is set up, which is too early for `find-file-hook'.

(defvar fff-first-input-hook nil
  "Run once, before the first command or when Emacs is first idle.")

(defvar fff-first-file-hook nil
  "Run once, before the first file is visited.")

(defun fff--run-once (hook)
  "Run the functions on HOOK and empty it; an error in one is a warning.
Their messages (\"Repeat mode is enabled...\", \"Loading recentf...\")
go to *Messages* only: during init nobody sees them, here they would
flash in the echo area."
  (let ((functions (symbol-value hook)))
    (set hook nil)
    (dolist (function functions)
      (condition-case-unless-debug err
          (let ((inhibit-message t))
            (funcall function))
        (error (display-warning
                'fff (format "%s: `%S' failed: %S" hook function err)
                :error))))))

(defvar fff--first-input-timer nil)

(defun fff--first-input (&rest _)
  "Run `fff-first-input-hook', once."
  (remove-hook 'pre-command-hook #'fff--first-input)
  (when (timerp fff--first-input-timer)
    (cancel-timer fff--first-input-timer))
  (fff--run-once 'fff-first-input-hook))

(defun fff--first-file (&rest _)
  "Run `fff-first-file-hook', once."
  (advice-remove 'find-file-noselect #'fff--first-file)
  (fff--run-once 'fff-first-file-hook))

(add-hook 'pre-command-hook #'fff--first-input)
(advice-add 'find-file-noselect :before #'fff--first-file)
(add-hook 'emacs-startup-hook
          (lambda ()
            (setq fff--first-input-timer
                  (run-with-idle-timer 0.5 nil #'fff--first-input))))

;; Backquoted lambdas: this file is not lexically bound.
(defun fff-load-on-first-input (feature)
  "Load FEATURE when `fff-first-input-hook' runs."
  (add-hook 'fff-first-input-hook `(lambda () (require ',feature)) t))

(defun fff-load-on-first-file (feature)
  "Load FEATURE when `fff-first-file-hook' runs."
  (add-hook 'fff-first-file-hook `(lambda () (require ',feature)) t))

;;; Load Path

(add-to-list 'load-path (expand-file-name "fff-lisp" user-emacs-directory))
(add-to-list 'load-path (expand-file-name "fff-modules" user-emacs-directory))

;;; Usage Log

;; Count the keys, functions and packages I use, to find the ones I
;; don't: M-x fff-usage-report.  Turned on before anything else is
;; loaded, so that what only runs during init is counted too.
;;
;; Not for an Emacs started by a script or a test, which is not me using
;; it: start that one with FFF_USAGE_OFF set (to anything).
(unless (or noninteractive (getenv "FFF_USAGE_OFF"))
  (fff-require 'fff-usage)
  (fff-configure (fff-usage-mode 1)))

;;; Core Settings

;; Must load before any module that pulls in evil: it sets the
;; evil-want-* options, which are read when evil loads.
(fff-require 'fff-emacs-settings)

;;; Personal Libraries (fff-lisp)

(dolist (feature '(fff-files
                   fff-buffers
                   fff-text
                   fff-evil
                   fff-shell
                   fff-ui
                   fff-misc
                   fff-home
                   hide-comnt
                   htop-style-monitor))
  (fff-require feature))

;; Loaded by its one command.
(autoload 'fff-devdocs-grep "fff-devdocs"
  "Search the text of an installed devdocs document." t)

;;; Package Modules (fff-modules)

(dolist (feature '(fff-emacs-essentials
                   fff-emacs-buffers
                   fff-emacs-themes
                   fff-emacs-evil
                   fff-emacs-langs
                   fff-emacs-lisp
                   fff-emacs-writing
                   fff-emacs-completion
                   fff-emacs-git
                   fff-emacs-apps
                   fff-emacs-email
                   fff-emacs-project
                   fff-emacs-docs
                   fff-emacs-shell
                   fff-emacs-ui
                   fff-emacs-ide
                   fff-emacs-ai))
  (fff-require feature))
