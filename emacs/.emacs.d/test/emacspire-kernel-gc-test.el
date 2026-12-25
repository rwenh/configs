;;; emacspire-kernel-gc-test.el --- Garbage-collection settings come from config.yml -*- lexical-binding: t; -*-

;;; Code:

(require 'emacspire-test-helper)
(require 'emacspire-config)
(require 'emacspire-kernel)

(defmacro emacspire-kernel-gc-test--with-config (text &rest body)
  "Run BODY with TEXT as the active configuration."
  (declare (indent 1))
  `(let* ((file (emacspire-test-write-file ,text))
          (emacspire-config--current
           (unwind-protect (emacspire-config-build file)
             (delete-file file))))
     ,@body))

(ert-deftest emacspire-kernel-gc-threshold-comes-from-config ()
  (emacspire-kernel-gc-test--with-config "performance:\n  gc-threshold-mb: 200\n"
    (should (= 200 (emacspire-kernel--setting "performance.gc-threshold-mb" 100)))))

(ert-deftest emacspire-kernel-gc-threshold-defaults-to-100-megabytes ()
  (let ((emacspire-config--current nil))
    (should (= 100 (emacspire-kernel--setting "performance.gc-threshold-mb" 100)))))

(ert-deftest emacspire-kernel-gc-changes-nothing-before-startup-finishes ()
  (let ((emacspire--gc-started nil)
        (gc-cons-threshold 12345))
    (emacspire--gc-apply)
    (should (= gc-cons-threshold 12345))))

(ert-deftest emacspire-kernel-gc-apply-sets-the-configured-threshold ()
  (emacspire-kernel-gc-test--with-config "performance:\n  gc-threshold-mb: 150\n  gc-idle-seconds: 30\n"
    (let ((emacspire--gc-started t)
          (emacspire--gc-timer nil)
          (gc-cons-threshold 0))
      (unwind-protect
          (progn
            (emacspire--gc-apply)
            (should (= gc-cons-threshold (* 150 1024 1024)))
            (should emacspire--gc-timer))
        (when emacspire--gc-timer
          (cancel-timer emacspire--gc-timer))))))

(provide 'emacspire-kernel-gc-test)
;;; emacspire-kernel-gc-test.el ends here
