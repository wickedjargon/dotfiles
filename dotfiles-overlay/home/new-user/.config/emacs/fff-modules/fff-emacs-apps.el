;;; fff-emacs-apps.el --- web, media, chat and reading -*- lexical-binding: t; -*-

;;; Commentary:

;; Extracted from init.el.  Loaded via `fff-require' in init.el, so an
;; error in this file is reported but does not stop the rest of init.

;;; Code:

;;; Web Browser

;; Loaded by the first `browse-url' call.
(use-package browse-url
  :ensure nil
  :defer t
  :init
  (cond
   ;; --- Windows ---
   ((eq system-type 'windows-nt)
    ;; Adjust this path if Edge is installed elsewhere
    (setq browse-url-program
          "C:\\Program Files (x86)\\Microsoft\\Edge\\Application\\msedge.exe"))

   ;; --- Linux ---
   ((eq system-type 'gnu/linux)
    (setq browse-url-program "firefox")))

  (defun browse-url-new-window (url &optional _new-window)
    "Open URL in a new Edge or Chrome window depending on OS."
    (interactive (progn (require 'browse-url)
                        (browse-url-interactive-arg "URL: ")))
    (start-process
     "browser" nil
     browse-url-program "--new-window" url))

  (setq browse-url-browser-function 'browse-url-new-window))

(use-package eww :ensure nil :defer t
  :init
  (setq eww-search-prefix "https://wiby.me/?q="))

;; Loaded by M-x webjump (it pulls in browse-url).
(use-package webjump
  :ensure nil
  :defer t
  :custom
  (webjump-use-internal-browser t))

;;; Media

;; audio / music payer
(use-package emms :straight t :defer t
  :commands (emms)
  :init
  (defun emms-volume-set (level)
    "Set absolute volume directly using pactl (bypasses emms-volume-get)."
    (interactive "nSet volume to (0-100): ")
    (when (and (>= level 0) (<= level 100))
      ;; 'call-process' runs the command synchronously
      (call-process "pactl" nil nil nil "set-sink-volume" "@DEFAULT_SINK@" (format "%s%%" level))
      (message "Volume set to %d%%" level)))
  (setq emms-volume-change-amount 5) ;; lower / raise volume in increments of 5 instead of 2.
  ;; because it takes too long to lower / raise volume with 2
  (setq emms-mode-line-format "")
  (setq emms-mode-line-icon-enabled-p nil)
  (setq emms-playing-time-display-format "")
  :config
  (emms-all)
  (emms-default-players))

;;; Chat

;; irc client
(use-package erc :ensure nil :defer t
  :custom
  ;; Join channels in the background.  Use this name, not the old alias
  ;; `erc-join-buffer': a value set through that before ERC loads is lost.
  (erc-buffer-display 'bury)
  (erc-hide-list '("JOIN" "PART" "QUIT" "MODE" "NICK" "TOPIC" "AWAY" "INVITE" "KICK" "324" "329"))
  (erc-nick "wickedjargon")
  (erc-autojoin-channels-alist
   '((".*\\.libera\\.chat"
      "#programming"
      "#emacs"
      "#archlinux"
      "#devuan"
      "#python"
      "#javascript"
      "#rust"
      "##rust-offtopic"
      "#zig"
      "#c"
      "#haskell"
      "#linux"
      "#debian"
      "#weather"
      "#latex")))
  (erc-hide-timestamps t)
  (erc-server-auto-reconnect t)
  (erc-server-reconnect-attempts 5)
  (erc-server-reconnect-timeout 3)
  (erc-log-channels-directory (locate-user-emacs-file "erc-logs/"))
  (erc-save-buffer-on-part t)
  (erc-save-queries-on-quit t)
  (erc-log-write-after-send t)
  (erc-log-write-after-insert t)
  (erc-log-file-coding-system 'utf-8)
  :config
  (require 'erc-log)
  (add-to-list 'erc-modules 'log)
  (erc-update-modules)
  (make-directory erc-log-channels-directory t)
  (fff-leader-set-key-for-mode 'erc-mode "x B" #'consult-erc))

(use-package consult-erc
  ;; Our fork of mekeor/consult-erc (archived on Codeberg); working copy in
  ;; ~/d/projects.
  :straight (consult-erc :type git :host github :repo "wickedjargon/consult-erc")
  :commands (consult-erc))

(declare-function erc-buffer-list "erc")
(declare-function erc-open-server-buffer-p "erc")

(defun fff-erc ()
  "Pick an ERC buffer, or connect if ERC is not connected.
Connecting asks for the server, port, nick and password, as
\\[erc-tls] does; `consult-erc-dwim' would connect without asking."
  (interactive)
  (if (and (featurep 'erc) (erc-buffer-list #'erc-open-server-buffer-p))
      (consult-erc)
    (call-interactively #'erc-tls)))

;;; Reading

;; A PDF opens at the page I closed it on: this makes `save-place-mode'
;; (fff-emacs-essentials.el) keep a PDF's page, not a cursor position.
(use-package saveplace-pdf-view :straight t
  :after saveplace)

(use-package pdf-tools :straight t :defer t
  :mode ("\\.pdf\\'" . pdf-view-mode)
  :init
  (add-hook 'pdf-view-mode-hook (lambda ()
                                  (define-key pdf-view-mode-map (kbd "<tab>") 'pdf-outline)
                                  (pdf-view-themed-minor-mode)))
  :config
  (pdf-tools-install :no-query)

  ;; Super+s speaks what is selected in a PDF, as in other programs.
  (dolist (command '(pdf-view-mouse-set-region pdf-view-mark-whole-page))
    (advice-add command :after #'fff-pdf-set-primary))

  (defun fff-pdf-refresh-theme (&rest _)
    "Re-apply theme colors in open PDF buffers that have theming on.
Errors become messages, so a broken PDF cannot interrupt a theme switch."
    (dolist (buf (buffer-list))
      (with-current-buffer buf
        (when (and (derived-mode-p 'pdf-view-mode)
                   (bound-and-true-p pdf-view-themed-minor-mode))
          (with-demoted-errors "PDF theme refresh: %S"
            (pdf-view-themed-minor-mode 1))))))

  ;; Runs for every way of loading a theme, plain `load-theme' included.
  (add-hook 'enable-theme-functions #'fff-pdf-refresh-theme))

(use-package nov :straight t :defer t
  :init
  (add-to-list 'auto-mode-alist '("\\.epub\\'" . nov-mode))
  :config
  ;; Look something up and come back, as with a PDF's outline: t (the
  ;; contents page) or SPC i m (the chapters as a list) to go, C-o to
  ;; return to the spot left.  nov has this history on l and r, which
  ;; are evil's own in normal state, so it is on evil's jump keys here.
  ;;
  ;; A terminal sends the same key for C-i and for <tab>, the next link
  ;; there, so C-i goes forward in a graphical frame only; gf does in
  ;; both.
  (with-eval-after-load 'evil
    (evil-define-key 'normal nov-mode-map
      (kbd "C-o") #'nov-history-back
      (kbd "gf") #'nov-history-forward
      (kbd "C-i") `(menu-item "" nov-history-forward
                              :filter ,(lambda (command)
                                         (if (display-graphic-p)
                                             command
                                           #'shr-next-link)))))
  ;; On a link nov's own keys came first, ahead of evil's: a link had a
  ;; copy of every key of `nov-mode-map'.  There SPC scrolled, so SPC s s
  ;; showed the page's HTML (s is `nov-view-source'), g redrew the page
  ;; and TAB was the next link whatever the keys above say.  Leave a
  ;; link only its own keys, the rest work on one as anywhere else.
  ;;
  ;; nov's map also inherits `shr-map', which on a link has w and u copy
  ;; its address and v open it, in place of evil's keys; so not that
  ;; either.  <follow-link> is from it: a click follows the link.
  (setq nov-button-map
        (let ((map (make-sparse-keymap)))
          (define-key map (kbd "<follow-link>") 'mouse-face)
          (define-key map (kbd "RET") #'nov-browse-url)
          (define-key map (kbd "<mouse-2>") #'nov-browse-url)
          (define-key map (kbd "c") #'nov-copy-url)
          map))
  ;; nov's imenu jump pretends to be on the contents page while it finds
  ;; the chapter.  That leaves the history saying the jump came from
  ;; there, so C-o went to the contents page, and leaves nov counting
  ;; from the chapter left, so the next chapter was the wrong one.
  (defun fff-nov-imenu-goto (_name filename target)
    "Go to FILENAME and TARGET of an imenu item, keeping the spot left.
The spot goes on `nov-history', for `nov-history-back'."
    (let ((origin (list nov-documents-index (point)))
          (history nov-history)
          destination)
      (let ((nov-documents-index 0))
        (nov-visit-relative-file filename target)
        (setq destination nov-documents-index))
      (setq nov-documents-index destination
            nov-history (cons origin history))))
  (advice-add 'nov-imenu-goto-function :override #'fff-nov-imenu-goto)
  ;; Some books (those converted with Calibre, often) have no <p>: every
  ;; paragraph is a <div>, set apart by the book's stylesheet, which shr
  ;; does not read.  The paragraphs then come out with no line between
  ;; them.  Draw a <div> that holds text and no block of its own as the
  ;; paragraph it is; one that only wraps other blocks stays as it was.
  (defun fff-nov-render-div (dom)
    "Render the <div> DOM as a paragraph if it holds no block element."
    (if (seq-some (lambda (child)
                    (and (consp child)
                         (memq (dom-tag child)
                               '(div p ul ol dl table blockquote pre
                                 section article figure
                                 h1 h2 h3 h4 h5 h6))))
                  (dom-children dom))
        (shr-tag-div dom)
      (shr-tag-p dom)))
  (add-to-list 'nov-shr-rendering-functions '(div . fff-nov-render-div))
  ;; A terminal cannot draw an image.  nov puts the image's alternative
  ;; text there instead, with nothing to say it stands for an image, and
  ;; many images have none: those leave no trace.  Mark each one.
  (defvar fff-nov-image-placeholder "[image]"
    "What a terminal frame shows where a book has an image, or nil.
An image with alternative text shows it too, as in \"[image: a
map]\".  With nil nov shows the alternative text alone, and nothing
for an image without any.")

  (defun fff-nov-image-placeholder (insert path alt)
    "Mark the image at PATH with `fff-nov-image-placeholder' in a terminal.
In a graphical frame, or with no placeholder set, call INSERT with
PATH and ALT."
    (if (or (display-graphic-p) (not fff-nov-image-placeholder))
        (funcall insert path alt)
      (let ((alt (string-trim (or alt ""))))
        (insert (if (string-empty-p alt)
                    fff-nov-image-placeholder
                  (format "%s: %s]"
                          (string-remove-suffix "]" fff-nov-image-placeholder)
                          alt))))))
  (advice-add 'nov-insert-image :around #'fff-nov-image-placeholder))

(provide 'fff-emacs-apps)
