;;; emacspire-diagnose.el --- One report for self-checks and bug reports -*- lexical-binding: t; -*-

;;; Commentary:

;; The report gathers what someone needs to diagnose emacspire: the version and
;; environment, where startup time went, the health checks, the security audit,
;; the key map, languages and packages, memory, configuration problems and
;; runtime errors.  It reports the garbage-collection threshold as a value and
;; does not assert it.  The home folder is shown as ~, so a saved report can be
;; attached to a bug report without exposing the account.

;;; Code:

(require 'cl-lib)
(require 'emacspire-kernel)
(require 'subr-x)
(require 'emacspire-kernel)
(require 'emacspire-config)
(require 'emacspire-health)
(require 'emacspire-safety)
(require 'emacspire-keys)
(require 'emacspire-lang-registry)

(defvar emacspire-bootstrap-state)
(defvar emacspire-packages-ready)

(defvar emacspire-diagnose-directory
  (expand-file-name "diagnose/" emacspire-var-directory)
  "Folder where saved reports are written.")

(defun emacspire-diagnose--redact (text)
  "Return TEXT with personal details removed.
The home folder becomes ~, other users' home folders are shortened, and a
password in a URL is removed.  Error messages come from Emacs unchanged, so they
can still hold other details: read a report before attaching it."
  (let* ((home (directory-file-name (expand-file-name "~")))
         (text (if (string-empty-p home)
                   text
                 (replace-regexp-in-string (regexp-quote home) "~" text t t)))
         (text (replace-regexp-in-string
                "\\(://\\)[^/@ \t\n\"']+@" "\\1REDACTED@" text t))
         (text (replace-regexp-in-string
                "/\\(home\\|Users\\)/[^/ \t\n\"']+" "/\\1/<user>" text t)))
    text))


(defun emacspire-diagnose--section (title lines)
  "Return a report section titled TITLE, with LINES indented under it."
  (concat title "\n"
          (mapconcat (lambda (line) (concat "  " line))
                     (or lines '("none"))
                     "\n")
          "\n"))

(defun emacspire-diagnose--mode ()
  "Return the mode of this start: safe, degraded or normal."
  (cond (emacspire-safe-mode "safe")
        ((and (boundp 'emacspire-packages-ready) (not emacspire-packages-ready))
         "degraded")
        (t "normal")))

(defun emacspire-diagnose--environment ()
  "Return the lines that describe this Emacs and emacspire."
  (list (format "emacspire %s on Emacs %s" emacspire-version emacs-version)
        (format "system: %s (%s)" system-type system-configuration)
        (format "config environment: %s" (emacspire-config-environment))
        (format "start mode: %s" (emacspire-diagnose--mode))
        (format "native compilation: %s"
                (if (and (fboundp 'native-comp-available-p)
                (native-comp-available-p))
                    "available" "not available"))
        (format "tree-sitter: %s"
                (if (and (fboundp 'treesit-available-p) (treesit-available-p))
                    "built in" "not built in"))))

(defun emacspire-diagnose--timeline ()
  "Return the five slowest modules to load."
  (let ((sorted (sort (copy-sequence emacspire-module-timings)
                      (lambda (a b) (> (cdr a) (cdr b))))))
    (cons (format "kernel to now: %.3fs"
                  (emacspire--seconds-since emacspire--boot-start))
          (mapcar (lambda (entry) (format "%-34s %.3fs" (car entry) (cdr
          entry)))
                  (seq-take sorted 5)))))

(defun emacspire-diagnose--health ()
  "Return one line per health check."
  (mapcar (lambda (result)
            (format "[%s] %s: %s"
                    (upcase (symbol-name (nth 1 result)))
                    (nth 0 result) (nth 2 result)))
          (emacspire-health-run)))

(defun emacspire-diagnose--security ()
  "Return one line per security audit item."
  (mapcar (lambda (item)
            (format "[%s] %s" (upcase (symbol-name (car item))) (cdr item)))
          (emacspire-safety-audit)))

(defun emacspire-diagnose--keys ()
  "Return the key map counts, with the keys whose commands are not loaded."
  (let ((skipped (emacspire-keys-skipped)))
    (append (list (format "declared: %d" (length (emacspire-keys-table)))
                  (format "bound: %d" (- (length (emacspire-keys-table))
                  (length skipped)))
                  (format "conflicts: %d" (length emacspire-keys--conflicts)))
            (mapcar (lambda (entry) (format "not loaded: %s -> %s" (car
            entry) (cdr entry)))
                    (seq-take skipped 10)))))

(defun emacspire-diagnose--languages ()
  "Return the language counts, the packages state and missing language servers."
  (let ((counts (emacspire-lang-status-counts))
        (missing (emacspire-lang-missing-servers)))
    (append
     (list (format "straight.el: %s"
                   (or (and (boundp 'emacspire-bootstrap-state)
                            emacspire-bootstrap-state)
                       "not run"))
           (format "languages: %d active, %d off, %d waiting for packages"
                   (nth 0 counts) (nth 1 counts) (nth 2 counts)))
     (mapcar (lambda (entry) (format "server not installed: %s (%s)"
                                     (cdr entry) (car entry)))
             missing))))

(defun emacspire-diagnose--memory ()
  "Return the memory figures, and the garbage-collection threshold for
  reference."
  (append
   (when (fboundp 'memory-info)
     (let ((info (memory-info)))
       (when info
         (list (format "total memory: %d MB" (/ (nth 0 info) 1024))
               (format "free memory: %d MB" (/ (nth 1 info) 1024))))))
   (list (format "garbage-collection threshold now: %d MB"
                 (/ gc-cons-threshold 1048576))
         (format "configured after startup: %d MB"
                 (emacspire-kernel--setting "performance.gc-threshold-mb" 100)))))

(defun emacspire-diagnose--config ()
  "Return each configuration problem."
  (mapcar (lambda (problem) problem) (emacspire-config-problems)))

(defun emacspire-diagnose--runtime ()
  "Return each recent runtime error, as its label and message."
  (mapcar (lambda (entry) (format "[%s] %s" (car entry) (cdr entry)))
          emacspire-runtime-errors))

(defun emacspire-diagnose-report ()
  "Return the diagnostic report as text, with the home folder shown as ~."
  (emacspire-diagnose--redact
   (mapconcat
    #'identity
    (list (emacspire-diagnose--section "Environment"
    (emacspire-diagnose--environment))
          (emacspire-diagnose--section "Start" (emacspire-diagnose--timeline))
          (emacspire-diagnose--section "Health" (emacspire-diagnose--health))
          (emacspire-diagnose--section "Security"
          (emacspire-diagnose--security))
          (emacspire-diagnose--section "Keys" (emacspire-diagnose--keys))
          (emacspire-diagnose--section "Languages and packages"
                                       (emacspire-diagnose--languages))
          (emacspire-diagnose--section "Memory" (emacspire-diagnose--memory))
          (emacspire-diagnose--section "Configuration problems"
                                       (emacspire-diagnose--config))
          (emacspire-diagnose--section "Runtime errors"
          (emacspire-diagnose--runtime)))
    "\n")))

(defun emacspire-diagnose ()
  "Show the diagnostic report in a buffer."
  (interactive)
  (with-current-buffer (get-buffer-create "*emacspire diagnose*")
    (let ((inhibit-read-only t))
      (erase-buffer)
      (insert (emacspire-diagnose-report))
      (goto-char (point-min))
      (special-mode))
    (pop-to-buffer (current-buffer))))

(defun emacspire-diagnose-save ()
  "Save the report under var/diagnose.  The file is safe to attach to a bug
  report."
  (interactive)
  (let ((file (expand-file-name (format-time-string "report-%Y%m%d-%H%M%S.txt")
                                emacspire-diagnose-directory)))
    (make-directory emacspire-diagnose-directory t)
    (with-temp-file file
      (insert (emacspire-diagnose-report)))
    (message "emacspire: report saved to %s" (abbreviate-file-name file))
    file))

;; The built-in profiler, merged in from the former profiler module.  One command
;; starts CPU and memory profiling, and the same command, run again, stops it and
;; shows the report.

(require 'profiler)

(defun emacspire-profiler-start ()
  "Start profiling CPU and memory."
  (interactive)
  (when (profiler-running-p)
    (user-error "The profiler is already running"))
  (profiler-start 'cpu+mem)
  (message "emacspire: profiling.  Press C-c i p again to stop and see the report."))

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

(provide 'emacspire-diagnose)
;;; emacspire-diagnose.el ends here
