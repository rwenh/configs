;;; emacspire-telemetry.el --- Read the local boot log -*- lexical-binding: t; -*-

;;; Commentary:

;; Shows what the local boot log holds: how many starts were recorded, how long
;; they took, and which failures came up most.  The log is written by
;; emacspire/kernel/emacspire-telemetry-record.el.  Nothing here reads the network.

;;; Code:

(require 'cl-lib)
(require 'emacspire-telemetry-record)
(require 'emacspire-kernel)

(defvar read-eval)

(defun emacspire-telemetry-read ()
  "Return the records in the boot log, oldest first.  Unreadable lines are
  skipped."
  (let ((file (emacspire-telemetry-log-file))
        records)
    (when (file-readable-p file)
      (with-temp-buffer
        (insert-file-contents file)
        (goto-char (point-min))
        (while (not (eobp))
          (let ((line (buffer-substring-no-properties
                       (line-beginning-position) (line-end-position))))
            (when (> (length line) 0)
              (condition-case err
                  (let ((read-eval nil))
                    (push (read line) records))
                (error
                 (emacspire--record-runtime-error
                  "telemetry"
                  (format "skipped an unreadable boot record: %s"
                          (error-message-string err)))))))
          (forward-line 1))))
    (nreverse records)))

(defun emacspire-telemetry-summary (records)
  "Summarise RECORDS, a list of boot plists.
Return a plist: :boots, :median-seconds, :failing-boots and :top-labels, where
:top-labels is an alist of (LABEL . COUNT), most frequent first."
  (let* ((seconds (sort (mapcar (lambda (r) (plist-get r :seconds)) records)
  #'<))
         (counts (make-hash-table :test 'equal))
         (failing 0))
    (dolist (record records)
      (let ((labels (append (plist-get record :failed) (plist-get record
      :runtime))))
        (when labels (cl-incf failing))
        (dolist (label labels)
          (puthash label (1+ (gethash label counts 0)) counts))))
    (let (top)
      (maphash (lambda (label count) (push (cons label count) top)) counts)
      (list :boots (length records)
            :median-seconds (and seconds (nth (/ (length seconds) 2) seconds))
            :failing-boots failing
            :top-labels (sort top (lambda (a b) (> (cdr a) (cdr b))))))))

(defun emacspire-telemetry-show ()
  "Show a summary of the local boot log, and the most recent starts."
  (interactive)
  (let* ((records (emacspire-telemetry-read))
         (summary (emacspire-telemetry-summary records)))
    (with-current-buffer (get-buffer-create "*emacspire telemetry*")
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert "Local boot log.  It is never sent anywhere.\n")
        (insert (format "File: %s\n\n" (emacspire-telemetry-log-file)))
        (insert (format "Starts recorded: %d\n" (plist-get summary :boots)))
        (when (plist-get summary :median-seconds)
          (insert (format "Median start: %.2fs\n" (plist-get summary
          :median-seconds))))
        (insert (format "Starts with failures: %d\n" (plist-get summary
        :failing-boots)))
        (when (plist-get summary :top-labels)
          (insert "\nMost frequent failures:\n")
          (dolist (entry (plist-get summary :top-labels))
            (insert (format "  %4d  %s\n" (cdr entry) (car entry)))))
        (insert "\nMost recent starts:\n")
        (dolist (record (last records 10))
          (insert (format "  %s  %6.2fs  %-8s %s\n"
                          (plist-get record :time)
                          (plist-get record :seconds)
                          (plist-get record :mode)
                          (plist-get record :environment))))
        (special-mode))
      (pop-to-buffer (current-buffer)))))

(defun emacspire-telemetry-clear ()
  "Erase the local boot log, after asking."
  (interactive)
  (when (yes-or-no-p "Erase the local boot log? ")
    (dolist (file (list (emacspire-telemetry-log-file)
                        (concat (emacspire-telemetry-log-file) ".1")))
      (when (file-exists-p file)
        (delete-file file)))
    (message "emacspire: boot log erased")))

(provide 'emacspire-telemetry)
;;; emacspire-telemetry.el ends here
