;;; emacspire-registers.el --- Quick-file registers from config.yml -*- lexical-binding: t; -*-

;;; Commentary:

;; The `registers' section of config.yml names files that should be one key
;; away.  Each name becomes a register, keyed by its first letter, so
;; `registers: {init: ..., config: ...}' yields registers i and c.  A clash
;; (two names with the same first letter) is reported, never silently resolved.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'emacspire-config)

(defun emacspire-registers-plan (children)
  "Turn CHILDREN, as from `emacspire-config-children', into register assignments.
Return (PLAN . CLASHES): PLAN is a list of (CHAR . PATH), and CLASHES lists the
names that could not be placed because their first letter was already taken."
  (let (plan clashes)
    (dolist (child children)
      (let* ((name (car child))
             (path (cdr child))
             (char (and (> (length name) 0) (aref name 0))))
        (cond
         ((not (and char (stringp path))) nil)
         ((assq char plan) (push name clashes))
         (t (push (cons char path) plan)))))
    (cons (nreverse plan) (nreverse clashes))))

(defun emacspire-registers-store-quick-files ()
  "Store the configured quick files in their registers.
Return how many were stored."
  (interactive)
  (let* ((result (emacspire-registers-plan (emacspire-config-children "registers")))
         (plan (car result))
         (clashes (cdr result)))
    (dolist (assignment plan)
      (set-register (car assignment) (cons 'file (cdr assignment))))
    (when clashes
      (message "emacspire: register names clash, not stored: %s"
               (string-join clashes ", ")))
    (length plan)))

(defun emacspire-registers--on-startup ()
  "Store the quick files once startup has finished."
  (emacspire-registers-store-quick-files))

(add-hook 'emacs-startup-hook #'emacspire-registers--on-startup 80)
(add-hook 'emacspire-config-reload-hook #'emacspire-registers-store-quick-files)

(provide 'emacspire-registers)
;;; emacspire-registers.el ends here
