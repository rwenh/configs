;;; emacspire-windows.el --- Window layout helpers -*- lexical-binding: t; -*-

;;; Commentary:

;; Window helpers ported from the previous ide-window library.  Where Emacs
;; already provides a command (`toggle-window-split', `window-swap-states'),
;; it is used rather than reimplemented.  The width threshold for side-by-side
;; splits comes from config.yml: windows.split-width-threshold.

;;; Code:

(require 'cl-lib)
(require 'emacspire-config)

(defun emacspire-windows-split-direction (width threshold)
  "Return `right' when WIDTH reaches THRESHOLD columns, otherwise `below'."
  (if (>= width threshold) 'right 'below))

(defun emacspire-windows-split-sensibly (&optional window)
  "Split WINDOW side by side when it is wide enough, otherwise stacked."
  (interactive)
  (let* ((window (or window (selected-window)))
         (direction (emacspire-windows-split-direction
                     (window-total-width window)
                     (emacspire-config-get "windows.split-width-threshold" 160))))
    (split-window window nil direction)))

(defun emacspire-windows-toggle-split-direction ()
  "Switch a two-window frame between side by side and stacked."
  (interactive)
  (if (fboundp 'toggle-window-split)
      (toggle-window-split)
    (user-error "This Emacs cannot toggle the split direction")))

(defun emacspire-windows-swap-buffers ()
  "Swap the buffers shown in the selected window and the next one."
  (interactive)
  (when (= (count-windows) 1)
    (user-error "There is only one window"))
  (window-swap-states))

(defun emacspire-windows-new-frame-with-buffer ()
  "Show the current buffer in a new frame."
  (interactive)
  (let ((buffer (current-buffer)))
    (select-frame (make-frame))
    (switch-to-buffer buffer)))

(defun emacspire-windows-kill-side-windows ()
  "Close every side window, such as the REPL or a sidebar, in one step."
  (interactive)
  (dolist (window (window-list))
    (when (window-parameter window 'window-side)
      (ignore-errors (delete-window window)))))

(defun emacspire-windows-display-bottom (buffer alist)
  "Display BUFFER in a bottom side window.  Use as a `display-buffer-alist' action."
  (display-buffer-in-side-window
   buffer (append alist '((side . bottom) (slot . 0) (window-height . 0.35)))))

(defmacro emacspire-windows-with-restored-layout (&rest body)
  "Run BODY, then put back the window layout that was on screen before it."
  (declare (indent 0))
  (let ((config (make-symbol "layout")))
    `(let ((,config (current-window-configuration)))
       (unwind-protect
           (progn ,@body)
         (set-window-configuration ,config)))))

(provide 'emacspire-windows)
;;; emacspire-windows.el ends here
