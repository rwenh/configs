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

(provide 'emacspire-kernel-test)
;;; emacspire-kernel-test.el ends here
