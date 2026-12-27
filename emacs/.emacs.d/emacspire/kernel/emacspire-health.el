;;; emacspire-health.el --- Health checks and summary -*- lexical-binding: t; -*-

;;; Commentary:

;; Every check returns (STATUS . MESSAGE), where STATUS is `ok', `warn' or
;; `fail'.  A check that signals is recorded as `fail' instead of breaking the
;; report.  Modules add their own checks with `emacspire-health-register', so
;; the report always reflects what is really installed on this machine.

;;; Code:

(require 'cl-lib)
(require 'emacspire-kernel)
(require 'emacspire-config)

(declare-function emacspire-safety-audit "emacspire-safety")
(defvar emacspire-bootstrap-state)

(defvar emacspire-health--checks nil
  "Ordered list of (NAME . FUNCTION) health checks.")

(defun emacspire-health-register (name function)
  "Register FUNCTION as the health check NAME.
FUNCTION takes no arguments and returns (STATUS . MESSAGE).
Registering a name again replaces the earlier check."
  (setq emacspire-health--checks
        (append (cl-remove name emacspire-health--checks :key #'car :test #'equal)
                (list (cons name function)))))

(defun emacspire-health-run ()
  "Run every registered check.
Return a list of (NAME STATUS MESSAGE), in registration order."
  (mapcar (lambda (check)
            (let ((result (condition-case err
                              (funcall (cdr check))
                            (error (cons 'fail (error-message-string err))))))
              (list (car check) (car result) (cdr result))))
          emacspire-health--checks))

(defun emacspire-health-summary ()
  "Return a one-line summary of a fresh run of the health checks."
  (let ((results (emacspire-health-run)))
    (format "%d ok, %d warning(s), %d failing"
            (cl-count 'ok results :key #'cadr)
            (cl-count 'warn results :key #'cadr)
            (cl-count 'fail results :key #'cadr))))

;;;; Built-in checks

(emacspire-health-register
 "emacs-version"
 (lambda ()
   (if (emacspire-kernel-emacs-supported-p)
       (cons 'ok (format "Emacs %s (needs %s or newer)" emacs-version emacspire-minimum-emacs))
     (cons 'fail (format "Emacs %s is older than %s" emacs-version emacspire-minimum-emacs)))))

(emacspire-health-register
 "configuration"
 (lambda ()
   (let ((problems (emacspire-config-problems)))
     (if problems
         (cons 'warn (format "%d problem(s) in config.yml; see M-x emacspire-config-show"
                             (length problems)))
       (cons 'ok (format "config.yml is valid (environment: %s)"
                         (emacspire-config-environment)))))))

(emacspire-health-register
 "modules"
 (lambda ()
   (if emacspire-module-errors
       (cons 'fail (format "failed to load: %s"
                           (mapconcat (lambda (entry) (symbol-name (car entry)))
                                      emacspire-module-errors ", ")))
     (cons 'ok (format "%d module(s) loaded" (length emacspire-module-timings))))))

(emacspire-health-register
 "packages"
 (lambda ()
   (pcase (and (boundp 'emacspire-bootstrap-state) emacspire-bootstrap-state)
     ('ready (cons 'ok "straight.el is at its pinned commit"))
     ('degraded (cons 'warn "packages are unavailable (degraded mode)"))
     (_ (cons 'warn "package bootstrap has not run")))))

(emacspire-health-register
 "git"
 (lambda ()
   (if (executable-find "git")
       (cons 'ok "git is on PATH")
     (cons 'fail "git is not on PATH; packages cannot be installed"))))

(emacspire-health-register
 "native-compilation"
 (lambda ()
   (if (and (fboundp 'native-comp-available-p) (native-comp-available-p))
       (cons 'ok "native compilation is available")
     (cons 'warn "native compilation is unavailable; packages run more slowly"))))

(emacspire-health-register
 "security"
 (lambda ()
   (let* ((items (and (fboundp 'emacspire-safety-audit) (emacspire-safety-audit)))
          (fails (cl-count 'fail items :key #'car))
          (warns (cl-count 'warn items :key #'car)))
     (cond ((> fails 0)
            (cons 'fail (format "%d failing and %d warning security check(s)" fails warns)))
           ((> warns 0)
            (cons 'warn (format "%d security warning(s); see M-x emacspire-safety-show" warns)))
           (t (cons 'ok "all security checks pass"))))))

(emacspire-health-register
 "runtime"
 (lambda ()
   (let ((count (length emacspire-runtime-errors)))
     (if (zerop count)
         (cons 'ok "no runtime errors recorded")
       (cons 'warn (format "%d runtime error(s); see M-x emacspire-timeline" count))))))

(defun emacspire-health-show ()
  "Show every health check and its result in a buffer."
  (interactive)
  (with-current-buffer (get-buffer-create "*emacspire health*")
    (let ((inhibit-read-only t))
      (erase-buffer)
      (insert (format "emacspire health: %s\n\n" (emacspire-health-summary)))
      (dolist (result (emacspire-health-run))
        (insert (format "  [%-4s] %-18s %s\n"
                        (upcase (symbol-name (nth 1 result)))
                        (nth 0 result)
                        (nth 2 result))))
      (special-mode))
    (pop-to-buffer (current-buffer))))

(provide 'emacspire-health)
;;; emacspire-health.el ends here
