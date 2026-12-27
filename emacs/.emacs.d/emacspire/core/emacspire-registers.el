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

(defvar emacspire-registers--owned nil
  "Registers that emacspire stored itself, which a config reload may replace.")

(defun emacspire-registers-store-quick-files ()
  "Store the configured quick files in their registers.
A register the user already uses is left alone.  emacspire replaces only the
registers it stored earlier, so a reload picks up a changed path.  Return how
many registers were stored."
  (interactive)
  (let* ((result (emacspire-registers-plan (emacspire-config-children "registers")))
         (plan (car result))
         (clashes (cdr result))
         (stored 0)
         (kept nil))
    (dolist (assignment plan)
      (let ((char (car assignment)))
        (if (and (get-register char) (not (memq char emacspire-registers--owned)))
            (push (char-to-string char) kept)
          (set-register char (cons 'file (cdr assignment)))
          (cl-pushnew char emacspire-registers--owned)
          (setq stored (1+ stored)))))
    (when clashes
      (message "emacspire: register names clash, not stored: %s"
               (string-join clashes ", ")))
    (when kept
      (message "emacspire: registers already in use, left alone: %s"
               (string-join (nreverse kept) ", ")))
    stored))


(defun emacspire-registers--on-startup ()
  "Store the quick files once startup has finished."
  (emacspire-registers-store-quick-files))

(add-hook 'emacs-startup-hook #'emacspire-registers--on-startup 80)
(add-hook 'emacspire-config-reload-hook #'emacspire-registers-store-quick-files)

(provide 'emacspire-registers)
;;; emacspire-registers.el ends here
