;;; emacspire-recovery-test.el --- Tests for crash recovery -*- lexical-binding: t; -*-

;;; Code:

(require 'emacspire-test-helper)
(require 'emacspire-config)
(require 'emacspire-recovery)

(ert-deftest emacspire-recovery-counts-a-crash-from-a-dead-process ()
  (let* ((emacspire-recovery-directory (emacspire-test-temp-dir))
         (kill-emacs-hook kill-emacs-hook)
         (emacspire-recovery-previous-crashed nil))
    (emacspire-recovery--write (emacspire-recovery--file "running") "999999")
    (emacspire-recovery-begin)
    (should emacspire-recovery-previous-crashed)
    (should (= 1 (emacspire-recovery-crash-count)))))

(ert-deftest emacspire-recovery-ignores-a-marker-left-by-this-process ()
  (let* ((emacspire-recovery-directory (emacspire-test-temp-dir))
         (kill-emacs-hook kill-emacs-hook)
         (emacspire-recovery-previous-crashed nil))
    (emacspire-recovery--write (emacspire-recovery--file "running")
                               (number-to-string (emacs-pid)))
    (emacspire-recovery-begin)
    (should-not emacspire-recovery-previous-crashed)
    (should (= 0 (emacspire-recovery-crash-count)))))

(ert-deftest emacspire-recovery-healthy-start-resets-and-keeps-last-good ()
  (let* ((emacspire-recovery-directory (emacspire-test-temp-dir))
         (config (emacspire-test-write-file "general:\n  theme: ef-dark\n"))
         (emacspire-config-file config))
    (unwind-protect
        (progn
          (emacspire-recovery--set-crash-count 2)
          (emacspire-recovery-mark-healthy)
          (should (= 0 (emacspire-recovery-crash-count)))
          (should (file-exists-p (emacspire-recovery--file "last-good.yml"))))
      (delete-file config))))

(ert-deftest emacspire-recovery-advises-restore-only-at-the-limit ()
  (should (emacspire-recovery--restore-advised-p 3 3))
  (should (emacspire-recovery--restore-advised-p 5 3))
  (should-not (emacspire-recovery--restore-advised-p 2 3))
  (should-not (emacspire-recovery--restore-advised-p 5 0)))

(provide 'emacspire-recovery-test-test)
;;; emacspire-recovery-test.el ends here
