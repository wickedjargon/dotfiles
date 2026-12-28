;;; fff-emacs-email.el --- read and send email -*- lexical-binding: t; -*-

;;; Commentary:

;; Notmuch for email@mrff.io, modelled on prot's prot-emacs-email.el.
;;
;; - Fetching: `notmuch new' runs mbsync first (~/.config/isyncrc and
;;   ~/.config/notmuch/default/hooks/pre-new).
;;   The home page does that in the background, and shows the number of
;;   new messages (fff-lisp/fff-home.el).
;; - Sending: the built-in smtpmail.
;; - Password: the pass entry mail.mrff.io, for both.
;; - Commands: no keys are bound; they are listed in fff-notes/HELP.md,
;;   which the home page links to.
;;
;; notmuch is an apt package, not a straight one: its Emacs code must
;; match the version of the notmuch program.

;;; Code:

;;; Sending

(use-package message :ensure nil :defer t
  :custom
  (message-send-mail-function #'smtpmail-send-it)
  (message-kill-buffer-on-exit t)
  ;; No line breaks while typing: they are sent, and look ragged on phones.
  ;; Long lines wrap on screen instead (`text-mode-hook').
  (message-fill-column nil)
  :config
  (setq user-mail-address "email@mrff.io")
  ;; My name is not in the dotfiles: it is git's user.name, in
  ;; ~/.gitconfig, which `secrets pull' restores.  notmuch (the From of
  ;; new mail and of replies) takes it from NAME.
  (when-let* ((name (ignore-errors
                      (car (process-lines "git" "config" "--global"
                                          "user.name")))))
    (setq user-full-name name)
    (setenv "NAME" name)))

(use-package smtpmail :ensure nil :defer t
  :custom
  (smtpmail-smtp-server "mail.mrff.io")
  (smtpmail-smtp-service 587)
  (smtpmail-stream-type 'starttls)
  (smtpmail-smtp-user "email")
  :config
  ;; Look passwords up in ~/.password-store
  (auth-source-pass-enable))

;;; Reading

(defun fff-mail--fetch ()
  "Fetch and index new mail, making the mail directory the first time."
  (unless (file-directory-p "~/.mail")
    (with-file-modes #o700
      (make-directory "~/.mail")))
  ;; The home page fetches mail in the background.
  (when (fboundp 'fff-home-mail-wait)
    (fff-home-mail-wait))
  (notmuch-poll))

(defun fff-mail ()
  "Open notmuch.
The first time, fetch before that: notmuch can't open without an index."
  (interactive)
  (unless (file-directory-p "~/.mail/.notmuch")
    (fff-mail--fetch))
  (notmuch))

(defun fff-mail-fetch ()
  "Fetch new mail, then open notmuch."
  (interactive)
  (fff-mail--fetch)
  (notmuch))

(when-let* (((executable-find "notmuch"))
            (dir (car (last (file-expand-wildcards
                             "/usr/share/emacs/site-lisp/elpa/notmuch-[0-9]*")))))
  (add-to-list 'load-path dir)

  (use-package notmuch :ensure nil :defer t
    :commands (notmuch notmuch-mua-new-mail notmuch-poll)
    :custom
    (notmuch-show-logo nil)
    (notmuch-search-oldest-first nil)
    ;; File a copy of sent mail here; the next fetch uploads it.
    (notmuch-fcc-dirs "mrff/Sent +sent -inbox -unread")
    (notmuch-saved-searches
     '((:name "inbox" :query "tag:inbox" :key "i")
       (:name "unread" :query "tag:unread and tag:inbox" :key "u")
       (:name "sent" :query "tag:sent" :key "s")
       (:name "drafts" :query "tag:draft" :key "d")
       (:name "all mail" :query "*" :key "a")))))

(provide 'fff-emacs-email)
;;; fff-emacs-email.el ends here
