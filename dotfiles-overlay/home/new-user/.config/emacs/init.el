;; works with emacs version 30.1

;;; Initialization

;; Load straight.el (installed by scripts/emacs-sync-packages.sh)
(let ((bootstrap-file
       (expand-file-name
        "straight/repos/straight.el/bootstrap.el"
        (or (bound-and-true-p straight-base-dir)
            user-emacs-directory))))
  (unless (file-exists-p bootstrap-file)
    (error "straight.el is not installed. Run the following command first:\n\n  ~/d/projects/dotfiles/scripts/emacs-sync-packages.sh"))
  (load bootstrap-file nil 'nomessage))

;; Don't auto-clone packages — use scripts/emacs-sync-packages.sh instead.
;; Missing packages are skipped gracefully and reported after startup.
(defvar fff-missing-packages '()
  "List of packages that were not installed during init.")

(advice-add 'straight--clone-repository :override
  (lambda (recipe &optional _cause)
    (straight--with-plist recipe (package)
      (push package fff-missing-packages)
      (message "⚠ Skipping %s (not installed)" package))))

(add-hook 'emacs-startup-hook
  (lambda ()
    (when fff-missing-packages
      (message "")
      (message "⚠ %d package(s) not installed:" (length fff-missing-packages))
      (dolist (pkg (reverse fff-missing-packages))
        (message "  • %s" pkg))
      (message "")
      (message "Run the following command to install them:")
      (message "")
      (message "  ~/d/projects/dotfiles/scripts/emacs-sync-packages.sh")
      (message ""))))

;;; Error-Isolated Loading

;; Modelled on prot's `prot-emacs-configure': a failure inside one block
;; or module becomes a message instead of aborting the rest of init.
;; use-package blocks already get this per-block from use-package itself.

(defmacro fff-configure (&rest body)
  "Evaluate BODY, demoting any error to a message so init continues."
  (declare (indent 0))
  `(condition-case err
       (progn ,@body)
     ((error user-error quit)
      (message "⚠ Config block starting with `%S' failed: %S" (car ',body) (cdr err)))))

(defun fff-require (feature)
  "Load FEATURE, demoting any error to a message so init continues."
  (condition-case err
      (require feature)
    (error (message "⚠ Failed to load %s: %S" feature err))))

;;; Load Path

(add-to-list 'load-path (expand-file-name "fff-lisp" user-emacs-directory))
(add-to-list 'load-path (expand-file-name "fff-modules" user-emacs-directory))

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
                   fff-stt
                   fff-transient-find
                   hide-comnt
                   htop-style-monitor))
  (fff-require feature))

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
                   fff-emacs-project
                   fff-emacs-docs
                   fff-emacs-shell
                   fff-emacs-ui
                   fff-emacs-ide
                   fff-emacs-ai))
  (fff-require feature))
