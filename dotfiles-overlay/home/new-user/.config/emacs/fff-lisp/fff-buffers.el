;;; fff-buffers.el --- Buffer and window management commands -*- lexical-binding: t; -*-

;;; Commentary:

;; Personal commands, split out of the old fff-functions.el.

;;; Code:

;;;; Buffer Management

(defun fff-buffer-list-switch ()
  "Switch to buffer list and activate the window"
  (interactive)
  (list-buffers)
  (select-window (get-buffer-window "*Buffer List*" 0)))

(defun fff-switch-to-last-buffer ()
  "Switch to the buffer this window showed before the current one.
Again switches back.  A window that has shown no other buffer goes to
the next buffer of the buffer list instead; again switches back from
that one too, since the window has then shown two."
  (interactive)
  (let ((previous (seq-find (lambda (entry)
                              (not (eq (car entry) (window-buffer))))
                            (window-prev-buffers))))
    (if previous
        (switch-to-buffer (car previous))
      (mode-line-other-buffer))))

(defun fff-kill-this-buffer ()
  "Kill the current buffer without asking."
  (interactive)
  (kill-buffer (current-buffer)))

(defvar fff-closed-files nil
  "Files whose buffers were killed in this session, most recent first.")

(defun fff-closed-files-record ()
  "Add the current buffer's file to `fff-closed-files'.
For `kill-buffer-hook'.  Only a buffer that a window has shown counts:
packages open and kill file buffers that I never see."
  (when (and buffer-file-name (> buffer-display-count 0))
    (setq fff-closed-files
          (cons buffer-file-name
                (delete buffer-file-name fff-closed-files)))))

(defun fff-reopen-closed-file ()
  "Reopen the file closed most recently, as Ctrl+Shift+T does in VS Code.
Again reopens the one closed before it.  Files that are open again, or
no longer exist, are skipped.  A buried buffer is not closed."
  (interactive)
  (let (file)
    (while (and fff-closed-files (not file))
      (let ((candidate (pop fff-closed-files)))
        (when (and (not (get-file-buffer candidate))
                   (file-exists-p candidate))
          (setq file candidate))))
    (if file
        (find-file file)
      (user-error "No closed file to reopen"))))

(defun fff-save-and-bury-buffer ()
  "save and kill buffer"
  (interactive)
  (save-buffer)
  (bury-buffer))

(defun fff-revert-and-bury-buffer ()
  "save and kill buffer"
  (interactive)
  (revert-buffer)
  (bury-buffer))

(defun fff-copy-file-path ()
  "Put the current file path on the clipboard"
  (interactive)
  (let ((filename (if (equal major-mode 'dired-mode)
                      (dired-get-filename nil t)
                    (buffer-file-name))))
    (when filename
      (with-temp-buffer
        (insert filename)
        (clipboard-kill-region (point-min) (point-max)))
      (message filename))))

(defun fff-force-kill-this-buffer ()
  (interactive)
  (set-buffer-modified-p nil)
  (kill-buffer (current-buffer)))

(defun fff-switch-to-previous-buffer ()
  (interactive)
  (switch-to-buffer (other-buffer (current-buffer) 1)))

(defun fff-kill-entire-buffer-list ()
  (interactive)
  (dolist (cur (buffer-list))
    (kill-buffer cur)))

(defun fff-copy-buffer-name ()
  "Copy the name of the current buffer to the kill ring."
  (interactive)
  (kill-new (buffer-name))
  (message "Buffer name '%s' copied to the kill ring." (buffer-name)))

(declare-function fff-wrap-lines "fff-ui" ())

(defun fff-tab-bar-new-tab (name)
  "Open a new tab named NAME, showing a new scratch buffer.
An explicit name stays put; unnamed tabs are named after their buffer and
change as it does.  An empty NAME gives \"Tab N\"."
  (interactive (list (read-string "New tab name: ")))
  (let ((name (if (string-blank-p name)
                  (format "Tab %d" (1+ (length (tab-bar-tabs))))
                name)))
    (tab-new)
    (tab-bar-rename-tab name)
    (switch-to-buffer (generate-new-buffer "*scratch*"))
    (fff-wrap-lines)))

(defun fff-tab-bar-left ()
  "Select the tab to the left; at the first tab, stay there."
  (interactive)
  (let ((index (tab-bar--current-tab-index)))
    (if (zerop index)
        (message "Already at the first tab")
      ;; `tab-bar-select-tab' counts from 1.
      (tab-bar-select-tab index))))

(defun fff-tab-bar-right ()
  "Select the tab to the right; at the last tab, stay there."
  (interactive)
  (let ((index (tab-bar--current-tab-index)))
    (if (= index (1- (length (tab-bar-tabs))))
        (message "Already at the last tab")
      (tab-bar-select-tab (+ index 2)))))

(defun fff-tab-bar-name-first-tab (&optional frame)
  "Name FRAME's current tab \"Main\" unless it already has a name.
For startup and `after-make-frame-functions', so that the first tab keeps
a fixed name instead of following its buffer."
  (with-selected-frame (or frame (selected-frame))
    (unless (alist-get 'explicit-name (tab-bar--current-tab))
      (tab-bar-rename-tab "Main"))))

(defun fff-delete-window-and-bury-buffer ()
  "Delete the current window and bury the buffer."
  (interactive)
  (bury-buffer)
  (delete-window))

(defun fff-buffer-switch-pop ()
  (interactive)
  (let ((last-buf (last-buffer)))
    (when last-buf
      (switch-to-buffer last-buf))))

(defun fff-save-close-reopen-file ()
  "Save the current file, close it, and then reopen it."
  (interactive)
  (let ((filename (buffer-file-name)))
    (when filename
      (save-buffer)
      (kill-buffer)
      (find-file filename))))

(defun fff-switch-to-scratch-buffer ()
  (interactive)
  (let ((current-buffer-name (buffer-name))
        max-number
        max-buffer)
    (progn
      (dolist (buf (buffer-list))
        (when (string-match "\\*scratch\\*<\\([0-9]+\\)>" (buffer-name buf))
          (let ((num (string-to-number (match-string 1 (buffer-name buf)))))
            (unless max-number
              (setq max-number num
                    max-buffer buf))
            (when (> num max-number)
              (setq max-number num
                    max-buffer buf)))))
      (if max-buffer
          (switch-to-buffer max-buffer)
        (progn
          (switch-to-buffer (get-buffer-create "*scratch*"))
          (fundamental-mode)
          (fff-wrap-lines))))))

(defun fff-switch-to-new-scratch-buffer ()
  (interactive)
  (let ((new-buffer-name (generate-new-buffer-name "*scratch*")))
    (switch-to-buffer new-buffer-name)
    (fff-wrap-lines)))


;;;; Window Management

(defun fff-toggle-window-split ()
  (interactive)
  (if (= (count-windows) 2)
      (let* ((this-win-buffer (window-buffer))
             (next-win-buffer (window-buffer (next-window)))
             (this-win-edges (window-edges (selected-window)))
             (next-win-edges (window-edges (next-window)))
             (this-win-2nd (not (and (<= (car this-win-edges)
                                         (car next-win-edges))
                                     (<= (cadr this-win-edges)
                                         (cadr next-win-edges)))))
             (splitter
              (if (= (car this-win-edges)
                     (car (window-edges (next-window))))
                  'split-window-horizontally
                'split-window-vertically)))
        (delete-other-windows)
        (let ((first-win (selected-window)))
          (funcall splitter)
          (if this-win-2nd (other-window 1))
          (set-window-buffer (selected-window) this-win-buffer)
          (set-window-buffer (next-window) next-win-buffer)
          (select-window first-win)
          (if this-win-2nd (other-window 1))))))

(defun fff-swap-left-and-right-windows ()
  "Swap the buffers between the left and right windows."
  (interactive)
  (let ((window1 (selected-window))
        (window2 (next-window)))
    (unless (eq window2 window1)
      (let ((buffer1 (window-buffer window1))
            (start1 (window-start window1))
            (point1 (window-point window1))
            (buffer2 (window-buffer window2))
            (start2 (window-start window2))
            (point2 (window-point window2)))
        ;; Swap the buffers
        (set-window-buffer window1 buffer2)
        (set-window-buffer window2 buffer1)
        ;; Restore the window start and point positions
        (set-window-start window1 start2)
        (set-window-point window1 point2)
        (set-window-start window2 start1)
        (set-window-point window2 point1)))))

(defun fff-dired-open-other-window-no-focus ()
  "Open the file at point in the next window, without moving focus.
If this is the only window, split it and open the file on the right.
Goes through `display-buffer', which records how the window was used,
so `quit-window' (q) there closes a window it split and otherwise
brings back the buffer the window showed before.  A window split this
way stays marked as split when later files replace its buffer, so q
closes it however many files were opened in it."
  (interactive)
  (let* ((target (unless (one-window-p) (next-window)))
         (made-for-buffer (and target
                               (eq (car (window-parameter target 'quit-restore))
                                   'window)))
         (window (display-buffer
                  (find-file-noselect (dired-get-file-for-visit))
                  (if target
                      `((display-buffer-use-some-window)
                        (some-window . ,(lambda (_buffer _alist) target))
                        (inhibit-same-window . t))
                    '((display-buffer-in-direction) (direction . right))))))
    ;; Reusing the window records the previous file to go back to; keep
    ;; it marked as split instead, now for the new file.  `quit-window'
    ;; deletes a window only when it has no previous buffers, so forget
    ;; the files shown in it before (they stay open as buffers).
    (when (and made-for-buffer (eq window target))
      (let ((qr (window-parameter window 'quit-restore)))
        (set-window-parameter
         window 'quit-restore
         (list 'window 'window (nth 2 qr) (window-buffer window)))
        (set-window-prev-buffers window nil)))))

(defun fff-split-window-below-and-focus ()
  "Split the window below and move focus to the new window."
  (interactive)
  (select-window (split-window-below)))

(defun fff-split-window-right-and-focus ()
  "Split the window right and move focus to the new window."
  (interactive)
  (select-window (split-window-right)))

;; evil
(declare-function evil-move-window "evil-commands" (side))

(defun fff-move-window (direction)
  "Move the current window in DIRECTION and keep it selected.
DIRECTION is `left', `right', `above' or `below'.  Swap with the window
on that side; without one, move to that edge of the frame.  The only
window is split instead: its buffer goes to the new side, and the old
window goes back to its previous buffer."
  (let ((target (window-in-direction direction nil nil nil nil 'never)))
    (cond
     (target
      (window-swap-states nil target)
      (select-window target))
     ((one-window-p t)
      (let ((old (selected-window))
            (new (split-window nil nil direction)))
        (select-window new)
        (switch-to-prev-buffer old)))
     (t
      (evil-move-window direction)))))

(defun fff-move-window-left ()
  "Move the current window left.  See `fff-move-window'."
  (interactive)
  (fff-move-window 'left))

(defun fff-move-window-down ()
  "Move the current window down.  See `fff-move-window'."
  (interactive)
  (fff-move-window 'below))

(defun fff-move-window-up ()
  "Move the current window up.  See `fff-move-window'."
  (interactive)
  (fff-move-window 'above))

(defun fff-move-window-right ()
  "Move the current window right.  See `fff-move-window'."
  (interactive)
  (fff-move-window 'right))


(provide 'fff-buffers)
;;; fff-buffers.el ends here
