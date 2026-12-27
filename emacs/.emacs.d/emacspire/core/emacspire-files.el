;;; emacspire-files.el --- Files and buffers: state folders, backups, recent files -*- lexical-binding: t; -*-

;;; Commentary:

;; Everything about files on disk that is not text editing: where backups and
;; auto-save files go (inside var/), the recent-file list, and the commands that
;; rename, delete or scratch a buffer.  It needs nothing beyond Emacs, so every
;; mode gets it.  Only the `var/' paths themselves are set in init.el, because
;; they must be in place before any module loads.

;;; Code:

(require 'emacspire-kernel)

(defvar recentf-max-saved-items)
(defvar recentf-save-file)
(declare-function recentf-mode "recentf")

(setq make-backup-files t
      backup-by-copying t
      version-control t
      delete-old-versions t
      kept-new-versions 6
      kept-old-versions 2
      vc-make-backup-files t
      backup-directory-alist
      `((".". ,(expand-file-name "backups/" emacspire-var-directory)))
      auto-save-default t
      auto-save-timeout 30
      auto-save-interval 300
      auto-save-list-file-prefix
      (expand-file-name "auto-save-list/.saves-" emacspire-var-directory))

(setq recentf-max-saved-items 200
      recentf-save-file (expand-file-name "recentf" emacspire-var-directory))
(recentf-mode 1)

(defun emacspire-files-rename-file-and-buffer (new-name)
  "Rename the file behind this buffer to NEW-NAME, and point the buffer at it."
  (interactive "FRename to: ")
  (let ((file (buffer-file-name)))
    (unless file (user-error "This buffer is not visiting a file"))
    (rename-file file new-name)
    (set-visited-file-name new-name t t)))

(defun emacspire-files-delete-file-and-buffer ()
  "Delete the file behind this buffer, after confirmation, and kill the buffer."
  (interactive)
  (let ((file (buffer-file-name)))
    (unless file (user-error "This buffer is not visiting a file"))
    (when (yes-or-no-p (format "Delete %s? " file))
      (delete-file file)
      (kill-buffer))))

(defun emacspire-files-scratch-buffer-for-mode (mode)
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

(provide 'emacspire-files)
;;; emacspire-files.el ends here
