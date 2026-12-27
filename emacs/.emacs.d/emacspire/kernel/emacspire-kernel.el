;;; emacspire-kernel.el --- Kernel primitives for emacspire -*- lexical-binding: t; -*-

;;; Commentary:

;; The kernel is the only code that runs before every other module, so it
;; depends on nothing outside Emacs itself.  It provides:
;;
;;  - `emacspire-require'   load a module, record its time, never signal;
;;  - `emacspire-guard'     run a body from a hook, record errors, never signal;
;;  - the load-path layout and the boot timeline;
;;  - the garbage-collection policy that takes effect once startup is done.

;;; Code:

(require 'cl-lib)
(require 'seq)

(defconst emacspire-version "4.0.0"
  "Version of the emacspire configuration.")

(defconst emacspire-minimum-emacs "29.1"
  "Oldest Emacs release emacspire supports.")

(defgroup emacspire nil
  "The emacspire Emacs configuration."
  :group 'applications
  :prefix "emacspire-")

(defconst emacspire-var-directory
  (expand-file-name "var/" user-emacs-directory)
  "Directory for state that is never committed: caches, backups, logs.")

(defconst emacspire-lisp-subdirs
  '("kernel" "core" "ui" "editing" "completion" "ide" "tools" "workflows"
    "languages" "keys" "inspect")
  "Directories under emacspire/, in search order.
Earlier entries shadow later ones, so kernel code cannot be shadowed.")

(defvar emacspire-module-errors nil
  "Alist of (FEATURE . MESSAGE) for modules that failed to load.")

(defvar emacspire-module-timings nil
  "Alist of (FEATURE . SECONDS), most recently loaded first.")

(defvar emacspire-runtime-errors nil
  "Recent errors caught by `emacspire-guard', newest first (at most 50).")

(defvar emacspire-safe-mode nil
  "Non-nil when emacspire was started in safe mode: kernel only, no packages.
Set by early-init.el from the EMACSPIRE_SAFE environment variable.")

(defvar emacspire--boot-start (current-time)
  "Time at which the kernel was loaded.")

(defun emacspire--seconds-since (start)
  "Return the number of seconds elapsed since START, as a float."
  (float-time (time-subtract (current-time) start)))

(defun emacspire-extend-load-path (root)
  "Add the emacspire/ subdirectories of ROOT to `load-path', in search order."
  (dolist (sub emacspire-lisp-subdirs)
    (add-to-list 'load-path (expand-file-name (concat "emacspire/" sub) root) t)))

(defun emacspire-kernel-load-local (root)
  "Load local/init.el under ROOT when it exists, and return non-nil when it did.
The file is personal and git-ignored.  It is guarded, so a mistake in it is
recorded in `emacspire-runtime-errors' and never stops the boot.  It loads after
every module, so everything emacspire provides is already in place."
  (let ((file (expand-file-name "local/init.el" root)))
    (when (file-exists-p file)
      (emacspire-guard "local/init.el" (load file nil 'nomessage))
      t)))

(defun emacspire-kernel-native-comp-jobs (requested cpus)
  "Return the native-compilation job count for REQUESTED on a machine with CPUS.
Zero means automatic: half the CPUs, at least one, and at most four.  Any other
positive value is used as it is.  Emacs itself also reads zero as half the CPUs."
  (if (and (integerp requested) (> requested 0))
      requested
    (min 4 (max 1 (/ cpus 2)))))

(defun emacspire-require (feature)
  "Require FEATURE, recording how long it took.
Return non-nil on success.  Never signals: a failing module is recorded in
`emacspire-module-errors' and listed by `emacspire-timeline'."
  (let ((start (current-time)) (ok nil))
    (condition-case err
        (progn
          (require feature)
          (setq ok t
                emacspire-module-errors (assq-delete-all feature emacspire-module-errors)))
      (error
       (setq emacspire-module-errors
             (cons (cons feature (error-message-string err))
                   (assq-delete-all feature emacspire-module-errors)))
       (message "emacspire: %s failed to load: %s" feature (error-message-string err))))
    (push (cons feature (emacspire--seconds-since start)) emacspire-module-timings)
    ok))

(defun emacspire--record-runtime-error (label message)
  "Remember MESSAGE, raised under LABEL, keeping only the newest 50 entries."
  (push (cons label message) emacspire-runtime-errors)
  (setq emacspire-runtime-errors (seq-take emacspire-runtime-errors 50))
  (message "emacspire[%s]: %s" label message))

(defmacro emacspire-guard (label &rest body)
  "Evaluate BODY.  If it signals, record the error under LABEL and return nil.
Use this around the body of any hook so one broken hook cannot break others."
  (declare (indent 1) (debug (form body)))
  `(condition-case err
       (progn ,@body)
     (error (emacspire--record-runtime-error ,label (error-message-string err))
            nil)))

;;;; Garbage collection

(declare-function emacspire-config-get "emacspire-config")

(defun emacspire-kernel--setting (key default)
  "Return the configured value of KEY, or DEFAULT before the config is loaded."
  (if (fboundp 'emacspire-config-get)
      (emacspire-config-get key default)
    default))

(defvar emacspire--gc-started nil
  "Non-nil once startup has finished and the GC settings may be applied.")

(defvar emacspire--gc-timer nil
  "Idle timer that runs the opportunistic collection, once started.")

(defun emacspire--gc-apply ()
  "Apply the configured garbage-collection threshold and idle interval.
Nothing changes before startup has finished, so boot stays fast.  A reload calls
this again, so a changed value takes effect without a restart."
  (when emacspire--gc-started
    (setq gc-cons-threshold
          (* (emacspire-kernel--setting "performance.gc-threshold-mb" 100) 1024 1024)
          gc-cons-percentage 0.1)
    (when emacspire--gc-timer
      (cancel-timer emacspire--gc-timer))
    (setq emacspire--gc-timer
          (run-with-idle-timer
           (emacspire-kernel--setting "performance.gc-idle-seconds" 60) t
           #'garbage-collect))))

(defun emacspire--gc-after-startup ()
  "Start applying the GC settings.  Runs once, at startup."
  (setq emacspire--gc-started t)
  (emacspire--gc-apply))

(add-hook 'emacs-startup-hook #'emacspire--gc-after-startup 90)
(add-hook 'emacspire-config-reload-hook #'emacspire--gc-apply)

;;;; Timeline

(declare-function emacspire-config-environment "emacspire-config")

(defun emacspire-report-ready ()
  "Message the one-line boot summary.  Runs at the end of startup.
On an Emacs older than `emacspire-minimum-emacs' the summary says the
configuration is not ready, rather than claiming that it is."
  (if (not (emacspire-kernel-emacs-supported-p))
      (message "emacspire %s NOT ready: Emacs %s is older than the minimum %s"
               emacspire-version emacs-version emacspire-minimum-emacs)
    (message "emacspire %s ready: Lisp init %.2fs (%s)%s"
             emacspire-version
             (emacspire--seconds-since emacspire--boot-start)
             (if (fboundp 'emacspire-config-environment)
                 (emacspire-config-environment)
               "no environment")
             (cond (emacspire-safe-mode " [safe mode]")
                   (emacspire-module-errors
                    (format " [%d module(s) failed]" (length emacspire-module-errors)))
                   (t "")))))

(defun emacspire-timeline ()
  "Show module load times and any failures in a buffer."
  (interactive)
  (with-current-buffer (get-buffer-create "*emacspire timeline*")
    (let ((inhibit-read-only t))
      (erase-buffer)
      (insert (format "emacspire %s on Emacs %s\n" emacspire-version emacs-version))
      (insert (format "Lisp init so far: %.3fs\n\n"
                      (emacspire--seconds-since emacspire--boot-start)))
      (dolist (entry (sort (copy-sequence emacspire-module-timings)
                           (lambda (a b) (> (cdr a) (cdr b)))))
        (insert (format "  %-34s %8.3fs\n" (car entry) (cdr entry))))
      (when emacspire-module-errors
        (insert "\nFailed to load:\n")
        (dolist (entry emacspire-module-errors)
          (insert (format "  %s: %s\n" (car entry) (cdr entry)))))
      (when emacspire-runtime-errors
        (insert "\nRecent runtime errors (newest first):\n")
        (dolist (entry emacspire-runtime-errors)
          (insert (format "  [%s] %s\n" (car entry) (cdr entry)))))
      (special-mode))
    (pop-to-buffer (current-buffer))))

(defun emacspire-kernel-emacs-supported-p ()
  "Return non-nil when the running Emacs is at least `emacspire-minimum-emacs'."
  (version<= emacspire-minimum-emacs emacs-version))

(provide 'emacspire-kernel)
;;; emacspire-kernel.el ends here
