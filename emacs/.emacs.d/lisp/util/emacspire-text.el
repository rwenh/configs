;;; emacspire-text.el --- Text and file commands -*- lexical-binding: t; -*-

;;; Commentary:

;; The everyday editing commands, ported from the previous ide-simple library.
;; Each command is small and says what it does in its docstring.  The pure
;; helpers are kept separate so they can be tested without moving point.

;;; Code:

(require 'cl-lib)
(require 'emacspire-project)

(defun emacspire-text-whitespace-sensitive-p ()
  "Return non-nil when trailing whitespace in this buffer is content.
Markdown and Org use two trailing spaces for a line break, and a unified diff
keeps the trailing spaces of its lines.  Trimming those changes the file."
  (or (derived-mode-p 'diff-mode 'markdown-mode 'org-mode)
      (and buffer-file-name
           (string-match-p "\\.\\(patch\\|diff\\|md\\|markdown\\|org\\)\\'" buffer-file-name))))

(defun emacspire-text-trim-trailing-whitespace ()
  "Delete trailing whitespace, except in files where it is content.
Return non-nil when it trimmed the buffer."
  (unless (emacspire-text-whitespace-sensitive-p)
    (delete-trailing-whitespace)
    t))

(defun emacspire-text-escape ()
  "Back out of whatever is in the way: the minibuffer, a region, or a command."
  (interactive)
  (cond ((minibufferp) (abort-recursive-edit))
        ((use-region-p) (deactivate-mark))
        (t (keyboard-quit))))

(defun emacspire-text-smart-beginning-of-line ()
  "Move to the first non-blank character, or to column 0 if already there."
  (interactive)
  (if (= (point) (save-excursion (back-to-indentation) (point)))
      (beginning-of-line)
    (back-to-indentation)))

(defun emacspire-text-kill-line-backward ()
  "Kill back to the indentation, or to the start of the line when already there."
  (interactive)
  (let ((indentation (save-excursion (back-to-indentation) (point))))
    (kill-region (if (> (point) indentation) indentation (line-beginning-position))
                 (point))))

(defun emacspire-text-open-line-below ()
  "Open an indented line below the current one, and move to it."
  (interactive)
  (end-of-line)
  (newline-and-indent))

(defun emacspire-text-open-line-above ()
  "Open an indented line above the current one, and move to it."
  (interactive)
  (beginning-of-line)
  (open-line 1)
  (indent-according-to-mode))

(defun emacspire-text-duplicate-line-or-region (&optional count)
  "Duplicate the current line, or the active region, COUNT times.
Point ends on the last copy when a line was duplicated."
  (interactive "p")
  (let* ((count (or count 1))
         (region (use-region-p))
         (beg (if region (region-beginning) (line-beginning-position)))
         (end (if region (region-end) (line-end-position)))
         (text (buffer-substring-no-properties beg end)))
    (if region
        (save-excursion
          (goto-char end)
          (dotimes (_ count) (insert text)))
      (save-excursion
        (end-of-line)
        (dotimes (_ count) (insert "\n" text)))
      (forward-line count))))

(defun emacspire-text-date-string (prefix &optional time)
  "Return the date for PREFIX at TIME (default now), as text to insert.
PREFIX 1 (no prefix argument) gives 2026-12-17.  PREFIX 4 (C-u) adds the time.
PREFIX 16 (C-u C-u) gives an Org inactive timestamp."
  (let ((time (or time (current-time))))
    (pcase prefix
      (4 (format-time-string "%Y-%m-%d %H:%M" time))
      (16 (format-time-string "[%Y-%m-%d %a %H:%M]" time))
      (_ (format-time-string "%Y-%m-%d" time)))))

(defun emacspire-text-insert-date ()
  "Insert the date at point.  C-u adds the time; C-u C-u inserts an Org timestamp."
  (interactive)
  (insert (emacspire-text-date-string (prefix-numeric-value current-prefix-arg))))

(defun emacspire-text-copy-file-name (&optional relative)
  "Copy the current file's path.  With a prefix, copy it relative to the project."
  (interactive "P")
  (let ((file (buffer-file-name)))
    (unless file (user-error "This buffer is not visiting a file"))
    (let ((name (if relative
                    (file-relative-name file (or (emacspire-project-root) default-directory))
                  file)))
      (kill-new name)
      (message "Copied %s" name))))

(defun emacspire-text-rename-file-and-buffer (new-name)
  "Rename the file behind this buffer to NEW-NAME, and point the buffer at it."
  (interactive "FRename to: ")
  (let ((file (buffer-file-name)))
    (unless file (user-error "This buffer is not visiting a file"))
    (rename-file file new-name)
    (set-visited-file-name new-name t t)))

(defun emacspire-text-delete-file-and-buffer ()
  "Delete the file behind this buffer, after confirmation, and kill the buffer."
  (interactive)
  (let ((file (buffer-file-name)))
    (unless file (user-error "This buffer is not visiting a file"))
    (when (yes-or-no-p (format "Delete %s? " file))
      (delete-file file)
      (kill-buffer))))

(defun emacspire-text-scratch-buffer-for-mode (mode)
  "Switch to a *scratch-MODE* buffer that runs the major mode MODE."
  (interactive
   (list (intern (completing-read "Major mode: " obarray
                                  (lambda (symbol)
                                    (and (fboundp symbol)
                                         (string-suffix-p "-mode" (symbol-name symbol))))
                                  t))))
  (let ((buffer (get-buffer-create (format "*scratch-%s*" mode))))
    (with-current-buffer buffer
      (when (fboundp mode) (funcall mode)))
    (switch-to-buffer buffer)))

(defvar emacspire-text--monocle nil
  "Window configuration saved by `emacspire-text-monocle', or nil when not zoomed.")

(defun emacspire-text-monocle ()
  "Zoom to a single window.  Run again to restore the previous layout."
  (interactive)
  (if emacspire-text--monocle
      (progn
        (set-window-configuration emacspire-text--monocle)
        (setq emacspire-text--monocle nil))
    (setq emacspire-text--monocle (current-window-configuration))
    (delete-other-windows)))

(provide 'emacspire-text)
;;; emacspire-text.el ends here
