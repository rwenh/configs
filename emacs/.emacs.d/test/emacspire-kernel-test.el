;;; emacspire-kernel-test.el --- Tests for the kernel -*- lexical-binding: t; -*-

;;; Code:

(require 'emacspire-test-helper)
(require 'emacspire-kernel)

(ert-deftest emacspire-kernel-require-records-failures-without-signalling ()
  (let ((emacspire-module-errors nil))
    (should-not (emacspire-require 'emacspire-no-such-module-xyz))
    (should (assq 'emacspire-no-such-module-xyz emacspire-module-errors))))

(ert-deftest emacspire-kernel-require-succeeds-and-clears-old-failures ()
  (let ((emacspire-module-errors (list (cons 'emacspire-kernel "stale"))))
    (should (emacspire-require 'emacspire-kernel))
    (should-not (assq 'emacspire-kernel emacspire-module-errors))))

(ert-deftest emacspire-kernel-guard-returns-value-or-nil-and-records ()
  (let ((emacspire-runtime-errors nil))
    (should (= 3 (emacspire-guard "ok" (+ 1 2))))
    (should-not (emacspire-guard "boom" (error "kaboom")))
    (should (assoc "boom" emacspire-runtime-errors))))

(ert-deftest emacspire-kernel-runtime-errors-are-capped-at-fifty ()
  (let ((emacspire-runtime-errors nil)
        (inhibit-message t))
    (dotimes (i 70)
      (emacspire--record-runtime-error "x" (number-to-string i)))
    (should (= 50 (length emacspire-runtime-errors)))))

(ert-deftest emacspire-kernel-load-path-keeps-earlier-entries-first ()
  (let ((load-path (list "/keep")))
    (emacspire-extend-load-path "/tmp/root/")
    (should (equal "/keep" (car load-path)))
    (should (equal "/tmp/root/emacspire/kernel" (nth 1 load-path)))))

(ert-deftest emacspire-kernel-supports-the-minimum-emacs ()
  (should (emacspire-kernel-emacs-supported-p)))

(defvar emacspire-test-local-loaded nil)

(ert-deftest emacspire-kernel-load-local-runs-a-personal-file-when-present ()
  (let ((root (make-temp-file "emacspire-local" t)))
    (unwind-protect
        (progn
          (make-directory (expand-file-name "local" root))
          (with-temp-file (expand-file-name "local/init.el" root)
            (insert "(setq emacspire-test-local-loaded t)\n"))
          (should (emacspire-kernel-load-local root))
          (should emacspire-test-local-loaded))
      (setq emacspire-test-local-loaded nil)
      (delete-directory root t))))

(ert-deftest emacspire-kernel-load-local-does-nothing-when-absent ()
  (let ((root (make-temp-file "emacspire-local" t)))
    (unwind-protect
        (should-not (emacspire-kernel-load-local root))
      (delete-directory root t))))

(ert-deftest emacspire-kernel-load-local-error-is-recorded-not-raised ()
  (let ((root (make-temp-file "emacspire-local" t))
        (emacspire-runtime-errors nil))
    (unwind-protect
        (progn
          (make-directory (expand-file-name "local" root))
          (with-temp-file (expand-file-name "local/init.el" root)
            (insert "(error \"local broke\")\n"))
          (should (emacspire-kernel-load-local root))
          (should (assoc "local/init.el" emacspire-runtime-errors)))
      (delete-directory root t))))

(defmacro emacspire-kernel-gc-test--with-config (text &rest body)
  "Run BODY with TEXT as the active configuration."
  (declare (indent 1))
  `(let* ((file (emacspire-test-write-file ,text))
          (emacspire-config--current
           (unwind-protect (emacspire-config-build file)
             (delete-file file))))
     ,@body))

(ert-deftest emacspire-kernel-native-comp-jobs-is-automatic-at-zero ()
  (should (= 4 (emacspire-kernel-native-comp-jobs 0 16)))
  (should (= 2 (emacspire-kernel-native-comp-jobs 0 4)))
  (should (= 1 (emacspire-kernel-native-comp-jobs 0 1)))
  (should (= 1 (emacspire-kernel-native-comp-jobs 0 0))))

(ert-deftest emacspire-kernel-native-comp-jobs-uses-a-fixed-count-as-given ()
  (should (= 3 (emacspire-kernel-native-comp-jobs 3 16)))
  (should (= 8 (emacspire-kernel-native-comp-jobs 8 2))))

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

(provide 'emacspire-kernel-test)
;;; emacspire-kernel-test.el ends here
