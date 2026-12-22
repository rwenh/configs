;;; emacspire-recovery.el --- Crash detection and last known good configuration -*- lexical-binding: t; -*-

;;; Commentary:

;; A run that ends without the clean-exit hook leaves a marker behind.  The
;; next start finds that marker, sees its process is gone, and counts a crash.
;; Consecutive crashes beyond `recovery.max-crashes' fail the health check and
;; make `emacspire-recovery-restore-last-good' worth running.  After a healthy
;; start, config.yml is copied to var/recovery/last-good.yml, so a restore
;; always has a configuration that started cleanly.

;;; Code:

(require 'cl-lib)
(require 'emacspire-kernel)
(require 'emacspire-health)
(require 'emacspire-config)

(defvar emacspire-recovery-directory
  (expand-file-name "recovery/" emacspire-var-directory)
  "Directory holding the running marker, the crash count and the last good config.")

(defvar emacspire-recovery-previous-crashed nil
  "Non-nil when the previous run ended without a clean exit.")

(defun emacspire-recovery--file (name)
  "Return the path of NAME inside `emacspire-recovery-directory'."
  (expand-file-name name emacspire-recovery-directory))

(defun emacspire-recovery--write (file text)
  "Write TEXT to FILE, creating its directory when needed."
  (make-directory (file-name-directory file) t)
  (with-temp-file file (insert text)))

(defun emacspire-recovery--read-number (file)
  "Return the integer stored in FILE, or 0 when it is absent or empty."
  (if (file-readable-p file)
      (with-temp-buffer
        (insert-file-contents file)
        (string-to-number (string-trim (buffer-string))))
    0))

(defun emacspire-recovery--pid-alive-p (pid)
  "Return non-nil when a process with PID exists.
`signal-process' reports a missing process with -1, not with an error, so the
return value is checked, not just whether the call signalled."
  (and (integerp pid) (> pid 0)
       (eql 0 (condition-case nil
                  (signal-process pid 0)
                (error -1)))))

(defun emacspire-recovery-crash-count ()
  "Return the number of consecutive crashes recorded so far."
  (emacspire-recovery--read-number (emacspire-recovery--file "crashes")))

(defun emacspire-recovery--set-crash-count (count)
  "Record COUNT as the number of consecutive crashes."
  (emacspire-recovery--write (emacspire-recovery--file "crashes")
                             (number-to-string count)))

(defun emacspire-recovery--clean-exit ()
  "Remove the running marker, because this run is ending normally."
  (let ((marker (emacspire-recovery--file "running")))
    (when (file-exists-p marker)
      (delete-file marker))))

(defun emacspire-recovery-begin ()
  "Record that this run has started.
Count a crash if the last run never exited.  Call once, early in startup.
Never signals."
  (let* ((previous (emacspire-recovery--read-number (emacspire-recovery--file "running")))
         (crashed (and (> previous 0)
                       (/= previous (emacs-pid))
                       (not (emacspire-recovery--pid-alive-p previous)))))
    (setq emacspire-recovery-previous-crashed crashed)
    (when crashed
      (emacspire-recovery--set-crash-count (1+ (emacspire-recovery-crash-count))))
    (emacspire-recovery--write (emacspire-recovery--file "running")
                               (number-to-string (emacs-pid)))
    (add-hook 'kill-emacs-hook #'emacspire-recovery--clean-exit)))

(defun emacspire-recovery-mark-healthy ()
  "Reset the crash count, and keep this configuration as the last good one.
Only call this after a start with no configuration problems and no
module failures."
  (emacspire-recovery--set-crash-count 0)
  (when (and (emacspire-config-get "recovery.keep-last-good" t)
             (file-exists-p emacspire-config-file))
    (emacspire-recovery--write (emacspire-recovery--file "last-good.yml")
                               (with-temp-buffer
                                 (insert-file-contents emacspire-config-file)
                                 (buffer-string)))))

(defun emacspire-recovery--restore-advised-p (crashes max-crashes)
  "Return non-nil when CRASHES has reached MAX-CRASHES, a positive limit."
  (and (integerp crashes) (integerp max-crashes)
       (> max-crashes 0) (>= crashes max-crashes)))

(defun emacspire-recovery--on-startup ()
  "Mark this start healthy when it had no configuration or module problems."
  (when (and (null (emacspire-config-problems)) (null emacspire-module-errors))
    (emacspire-guard "recovery" (emacspire-recovery-mark-healthy))))

(defun emacspire-recovery-restore-last-good ()
  "Replace config.yml with the last known good copy, then reload it."
  (interactive)
  (let ((good (emacspire-recovery--file "last-good.yml")))
    (unless (file-exists-p good)
      (user-error "There is no last known good configuration yet"))
    (when (yes-or-no-p "Replace config.yml with the last known good copy? ")
      (copy-file good emacspire-config-file t t)
      (emacspire-recovery--set-crash-count 0)
      (emacspire-config-reload))))

(emacspire-health-register
 "recovery"
 (lambda ()
   (let ((crashes (emacspire-recovery-crash-count))
         (limit (emacspire-config-get "recovery.max-crashes" 3)))
     (cond ((emacspire-recovery--restore-advised-p crashes limit)
            (cons 'fail (format "%d consecutive crashes; M-x emacspire-recovery-restore-last-good"
                                crashes)))
           ((> crashes 0)
            (cons 'warn (format "%d consecutive crash(es) recorded" crashes)))
           (t (cons 'ok "no recent crashes"))))))

(add-hook 'emacs-startup-hook #'emacspire-recovery--on-startup 96)

(provide 'emacspire-recovery)
;;; emacspire-recovery.el ends here
