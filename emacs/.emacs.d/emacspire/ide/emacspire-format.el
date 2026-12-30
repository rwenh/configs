;;; emacspire-format.el --- Formatting: one table, from config.yml -*- lexical-binding: t; -*-

;;; Commentary:

;; The formatter for each language comes from the `formatting' section of
;; config.yml, and from nowhere else.  The previous configuration had three
;; sources for the same choice (config.yml, each language module, and a patch
;; file), and they disagreed.  This module reads one table, and apheleia runs
;; the formatters asynchronously, so typing is never blocked.

;;; Code:

(require 'cl-lib)
(require 'emacspire-config)
(require 'emacspire-format-table)

(defvar apheleia-formatters)
(defvar apheleia-mode-alist)
(defvar apheleia-log-only-errors)

(defun emacspire-format--configure ()
  "Register the formatters and map each language to its configured one."
  (dolist (formatter emacspire-format-formatters)
    (setf (alist-get (intern (car formatter)) apheleia-formatters) (cdr formatter)))
  (dolist (pair (emacspire-format-plan (emacspire-config-children "formatting")))
    (setf (alist-get (car pair) apheleia-mode-alist) (intern (cdr pair))))
  (setq apheleia-log-only-errors
        (not (eq (emacspire-config-get "formatting.show-errors" 'errors) 'all))))

(declare-function apheleia-mode "apheleia")

(defun emacspire-format--apply ()
  "Format on save as formatting.on-save says, and keep the formatter table current.
Runs at load and on reload.  The save hook is added only when apheleia is
installed, so a missing package never breaks a buffer."
  (let ((on (emacspire-config-get "formatting.on-save" t)))
    (if (and on (locate-library "apheleia"))
        (add-hook 'prog-mode-hook #'apheleia-mode)
      (remove-hook 'prog-mode-hook #'apheleia-mode))
    (when (featurep 'apheleia)
      (emacspire-format--configure)
      (unless on
        (dolist (buffer (buffer-list))
          (with-current-buffer buffer
            (when (bound-and-true-p apheleia-mode)
              (apheleia-mode -1))))))))

(use-package apheleia
  :commands (apheleia-format-buffer apheleia-mode)
  :config
  (emacspire-format--apply))

(emacspire-format--apply)
(add-hook 'emacspire-config-reload-hook #'emacspire-format--apply)

(provide 'emacspire-format)
;;; emacspire-format.el ends here
