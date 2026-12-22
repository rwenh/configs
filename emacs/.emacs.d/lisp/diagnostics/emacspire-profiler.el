;;; emacspire-profiler.el --- The built-in profiler, one key away -*- lexical-binding: t; -*-

;;; Commentary:

;; A thin layer over Emacs' own profiler.  One command starts CPU and memory
;; profiling, and the same command, run again, stops it and shows the report.
;; Nothing here runs unless it is asked to.

;;; Code:

(require 'profiler)

(defun emacspire-profiler-start ()
  "Start profiling CPU and memory."
  (interactive)
  (when (profiler-running-p)
    (user-error "The profiler is already running"))
  (profiler-start 'cpu+mem)
  (message "emacspire: profiling.  Press C-c i p again to stop and see the
  report."))

(defun emacspire-profiler-toggle ()
  "Start the profiler, or, when it is running, stop it and show the report."
  (interactive)
  (if (profiler-running-p)
      (progn
        (profiler-stop)
        (profiler-report))
    (emacspire-profiler-start)))

(defun emacspire-profiler-report ()
  "Show the report of the last profiling run."
  (interactive)
  (profiler-report))

(provide 'emacspire-profiler)
;;; emacspire-profiler.el ends here
