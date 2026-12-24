;;; emacspire-lang-install-test.el --- A language whose packages fail is not active -*- lexical-binding: t; -*-

;;; Code:

(require 'emacspire-test-helper)
(require 'emacspire-lang-registry)

(defmacro emacspire-lang-install-test--with-language (&rest body)
  "Run BODY with a scratch language whose packages are `zz-good' and `zz-bad'."
  (declare (indent 0))
  `(let ((emacspire-lang--table (copy-alist emacspire-lang--table))
         (emacspire-lang--status (copy-alist emacspire-lang--status))
         (emacspire-runtime-errors nil))
     (emacspire-lang-define "zz-install" :modes '(zz-install-mode)
                            :packages '(zz-good zz-bad))
     ,@body))

(ert-deftest emacspire-lang-a-package-that-fails-marks-the-language-failed ()
  (emacspire-lang-install-test--with-language
    (cl-letf (((symbol-function 'emacspire-lang--packages-ready-p) (lambda () t))
              ((symbol-function 'straight-use-package)
               (lambda (package) (when (eq package 'zz-bad) (error "no network")) t)))
      (should (eq 'failed (emacspire-lang-prepare "zz-install"))))
    (should (eq 'failed (cdr (assoc "zz-install" emacspire-lang--status))))
    (should (member "install zz-bad" (mapcar #'car emacspire-runtime-errors)))
    (should (equal '("zz-install") (emacspire-lang-failed-names)))))

(ert-deftest emacspire-lang-packages-that-all-install-leave-the-language-active ()
  (emacspire-lang-install-test--with-language
    (cl-letf (((symbol-function 'emacspire-lang--packages-ready-p) (lambda () t))
              ((symbol-function 'straight-use-package) (lambda (_package) t)))
      (should (eq 'active (emacspire-lang-prepare "zz-install"))))
    (should-not (emacspire-lang-failed-names))))

(provide 'emacspire-lang-install-test)
;;; emacspire-lang-install-test.el ends here
