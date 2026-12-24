;;; emacspire-startup-test.el --- The boot summary says what it measures -*- lexical-binding: t; -*-

;;; Code:

(require 'emacspire-test-helper)
(require 'emacspire-kernel)

(defun emacspire-startup-test--summary ()
  "Return the text of the boot summary that `emacspire-report-ready' messages."
  (let (captured)
    (cl-letf (((symbol-function 'message)
               (lambda (format &rest args)
                 (setq captured (apply #'format format args)))))
      (emacspire-report-ready))
    captured))

(ert-deftest emacspire-startup-summary-names-what-it-measures ()
  (should (string-match-p "ready: Lisp init [0-9.]+s"
                          (emacspire-startup-test--summary))))

(ert-deftest emacspire-startup-summary-does-not-claim-ready-on-an-old-emacs ()
  (let* ((emacspire-minimum-emacs "99.1")
         (summary (emacspire-startup-test--summary)))
    (should (string-match-p "NOT ready" summary))
    (should-not (string-match-p "ready: Lisp" summary))))

(provide 'emacspire-startup-test)
;;; emacspire-startup-test.el ends here
