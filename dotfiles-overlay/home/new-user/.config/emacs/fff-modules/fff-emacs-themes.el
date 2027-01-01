;;; fff-emacs-themes.el --- theme packages and system theme sync -*- lexical-binding: t; -*-

;;; Commentary:

;; Extracted from init.el.  Loaded via `fff-require' in init.el, so an
;; error in this file is reported but does not stop the rest of init.

;;; Code:

;;; Themes

(use-package modus-themes :straight t :defer t)

(use-package doom-themes :straight t :defer t)

(use-package ef-themes
  :defer nil
  :straight t
  :init
  ;; No border on the mode line.  The themes draw it as a box, and in a
  ;; terminal, which has no boxes, as an underline instead: a line under
  ;; the whole mode line, its blank parts too, in a terminal that can
  ;; draw one (kmscon, Alacritty).  The mode line's background sets it
  ;; apart without either.
  (setq modus-themes-common-palette-overrides
        '((border-mode-line-active unspecified)
          (border-mode-line-inactive unspecified)))
  (modus-themes-include-derivatives-mode 1)
  :config
  (add-to-list 'custom-theme-load-path (expand-file-name "fff-lisp/tty-dark-theme" user-emacs-directory))
  (cond
   ;; On Linux
   ((eq system-type 'gnu/linux)

    (defun fff--read-sys-theme ()
      "Return 'light or 'dark based on ~/.config/theme-mode."
      (if (string-match-p "light"
                          (or (ignore-errors
                                (with-temp-buffer
                                  (insert-file-contents "~/.config/theme-mode")
                                  (buffer-string)))
                              "dark"))
          'light 'dark))

    (defun fff--frame-shows-themes-p (frame)
      "Non-nil if FRAME can show the regular theme.
That is a graphical frame, or a terminal with at least 256 colors, such
as kmscon or Alacritty.  The Linux kernel console has 8, and gets
tty-dark.  This goes by what the terminal can do, not by which virtual
terminal it is on."
      (or (display-graphic-p frame)
          (>= (display-color-cells frame) 256)))

    (defun fff--apply-theme-to-frame (frame)
      "Load the correct theme for FRAME.
Frames that can show it (see `fff--frame-shows-themes-p') get the
ef-tritanopia variant that matches ~/.config/theme-mode.
Other terminal frames (standalone non-daemon only) get tty-dark."
      (with-selected-frame frame
        (if (fff--frame-shows-themes-p frame)
            (if (eq (fff--read-sys-theme) 'light)
                (modus-themes-load-theme 'ef-tritanopia-light)
              (modus-themes-load-theme 'ef-tritanopia-dark))
          (unless (daemonp)
            (load-theme 'tty-dark t)))))

    ;; Daemon: apply theme to new frames that can show it only.
    ;; Non-daemon: apply immediately to the starting frame.
    (if (daemonp)
        (add-hook 'after-make-frame-functions
                  (defun fff--daemon-apply-theme (frame)
                    (when (fff--frame-shows-themes-p frame)
                      (fff--apply-theme-to-frame frame))))
      (fff--apply-theme-to-frame (selected-frame)))

    ;; File watcher: react to `theme --toggle` writing ~/.config/theme-mode.
    ;; Switches between ef-tritanopia-dark and ef-tritanopia-light on frames
    ;; that can show them.  A standalone Emacs on the Linux console keeps
    ;; tty-dark: the watcher does nothing there.
    (require 'filenotify)
    (when (file-exists-p (expand-file-name "~/.config/theme-mode"))
      (file-notify-add-watch
       (expand-file-name "~/.config/theme-mode")
       '(change attribute-change)
       (lambda (_event)
         (let ((sys-theme (fff--read-sys-theme)))
           ;; Update default-frame-alist so new emacsclient frames
           ;; are born with the correct bg color (no flash)
           (fff-update-default-frame-colors)
           (when (or (daemonp) (fff--frame-shows-themes-p (selected-frame)))
             (if (eq sys-theme 'light)
                 (modus-themes-load-theme 'ef-tritanopia-light)
               (modus-themes-load-theme 'ef-tritanopia-dark))))))))

   ;; On Windows
   ((eq system-type 'windows-nt)
    ;; Delay theme loading until after frame is initialized
    (add-hook 'emacs-startup-hook
              (lambda ()
                (load-theme 'fogus t))))))

(defun fff-theme-show ()
  "Show the name of the current theme and put it in the kill ring.
With several themes enabled, they are listed with the one on top first.
The kill ring is also the clipboard on a graphical frame; in a terminal
the name can be yanked with \\[yank]."
  (interactive)
  (if (null custom-enabled-themes)
      (message "No theme is enabled")
    (let ((names (mapconcat #'symbol-name custom-enabled-themes " ")))
      (kill-new names)
      (message "Theme: %s (copied)" names))))

(provide 'fff-emacs-themes)
