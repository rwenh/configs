;;; emacspire-telemetry-record.el -*- lexical-binding: t; -*-

;;; Commentary:

;; After each start, one line is appended to var/telemetry/boot.log: the time,
;; the version, how long the start took, the mode, and the names of any failed
;; modules or runtime errors.  Messages are not recorded, because they can
;; contain paths.  Nothing leaves the machine.  Set telemetry.enabled to false
;; to stop, and delete the folder to erase the log.  The recorder lives in the
;; kernel because it must run at startup; the viewer is in lisp/diagnostics.

;;; Code:

(require 'cl-lib)
(require 'emacspire-kernel)
(require 'emacspire-config)

(defvar emacspire-packages-ready)

(defvar emacspire-telemetry-directory
  (expand-file-name "telemetry/" emacspire-var-directory)
  "Folder that holds the local boot log.")

(defun emacspire-telemetry-log-file ()
  "Return the path of the boot log."
  (expand-file-name "boot.log" emacspire-telemetry-directory))

(defun emacspire-telemetry--mode ()
  "Return the mode of this start: safe, degraded or normal."
  (cond (emacspire-safe-mode "safe")
        ((and (boundp 'emacspire-packages-ready)
              (not emacspire-packages-ready))
         "degraded")
        (t "normal")))

(defun emacspire-telemetry--labels (entries)
  "Return the unique names from ENTRIES, a list of (NAME . MESSAGE) pairs."
  (delete-dups (mapcar (lambda (entry) (format "%s" (car entry))) entries)))

(defun emacspire-telemetry--record (seconds environment mode failed runtime)
  "Return one boot record as a plist.  Only labels are kept, never messages."
  (list :time (format-time-string "%Y-%m-%dT%H:%M:%S%z")
        :version emacspire-version
        :emacs emacs-version
        :seconds (/ (round (* 1000 seconds)) 1000.0)
        :environment environment
        :mode mode
        :failed failed
        :runtime runtime))

(defun emacspire-telemetry--rotate (file max-size)
  "Move FILE aside, to FILE.1, once it grows past MAX-SIZE bytes."
  (when (and (file-exists-p file)
             (> (file-attribute-size (file-attributes file)) max-size))
    (rename-file file (concat file ".1") t)))

(defun emacspire-telemetry-record-boot ()
  "Append this start to the local boot log, when telemetry is on.  Never
  signals."
  (when (emacspire-config-get "telemetry.enabled" t)
    (emacspire-guard "telemetry"
      (let ((file (emacspire-telemetry-log-file))
            (record (emacspire-telemetry--record
                     (emacspire--seconds-since emacspire--boot-start)
                     (emacspire-config-environment)
                     (emacspire-telemetry--mode)
                     (emacspire-telemetry--labels emacspire-module-errors)
                     (emacspire-telemetry--labels emacspire-runtime-errors))))
        (make-directory (file-name-directory file) t)
        (emacspire-telemetry--rotate
         file (emacspire-config-get "telemetry.max-log-size" 10485760))
        (write-region (concat (prin1-to-string record) "\n") nil file t
        'silent)))))

(add-hook 'emacs-startup-hook #'emacspire-telemetry-record-boot 97)

(provide 'emacspire-telemetry-record)
;;; emacspire-telemetry-record.el ends here
