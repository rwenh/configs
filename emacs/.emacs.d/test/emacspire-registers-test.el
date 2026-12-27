;;; emacspire-registers-test.el --- Tests for quick-file registers -*- lexical-binding: t; -*-

;;; Code:

(require 'emacspire-test-helper)
(require 'emacspire-config)
(require 'emacspire-registers)

(ert-deftest emacspire-registers-plan-names-by-first-letter-and-reports-clashes ()
  (let* ((result (emacspire-registers-plan
                  '(("config" . "/c") ("init" . "/i") ("inbox" . "/n") ("todo" . "/t"))))
         (plan (car result))
         (clashes (cdr result)))
    (should (equal '((?c . "/c") (?i . "/i") (?t . "/t")) plan))
    (should (equal '("inbox") clashes))))

(ert-deftest emacspire-registers-plan-skips-non-path-values ()
  (let ((result (emacspire-registers-plan '(("init" . t) ("todo" . "/t")))))
    (should (equal '((?t . "/t")) (car result)))))

(ert-deftest emacspire-audit-registers-leave-a-users-own-register-alone ()
  (require 'emacspire-registers)
  (let ((emacspire-registers--owned nil))
    (unwind-protect
        (progn
          (set-register ?i (cons 'file "/home/me/notes.org"))
          (emacspire-audit-test--store "/home/me/.emacs.d/init.el")
          (should (equal '(file . "/home/me/notes.org") (get-register ?i))))
      (set-register ?i nil))))

(ert-deftest emacspire-audit-registers-reload-updates-its-own-register ()
  (require 'emacspire-registers)
  (let ((emacspire-registers--owned nil))
    (unwind-protect
        (progn
          (emacspire-audit-test--store "/a/init.el")
          (emacspire-audit-test--store "/b/init.el")
          (should (equal '(file . "/b/init.el") (get-register ?i))))
      (set-register ?i nil))))

(provide 'emacspire-registers-test-test)
;;; emacspire-registers-test.el ends here
