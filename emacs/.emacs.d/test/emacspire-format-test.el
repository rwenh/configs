;;; emacspire-format-test.el --- Formatter names in config.yml are checked -*- lexical-binding: t; -*-

;;; Code:

(require 'emacspire-test-helper)
(require 'emacspire-config)
(require 'emacspire-format)

(defun emacspire-format-test--problems (text)
  "Return the configuration problems that TEXT produces."
  (let ((file (emacspire-test-write-file text)))
    (unwind-protect
        (plist-get (emacspire-config-build file) :problems)
      (delete-file file))))

(defun emacspire-format-test--plan (text)
  "Return the formatter plan that the configuration TEXT produces."
  (let* ((file (emacspire-test-write-file text))
         (emacspire-config--current (emacspire-config-build file)))
    (unwind-protect
        (emacspire-format-plan (emacspire-config-children "formatting"))
      (delete-file file))))

(ert-deftest emacspire-format-misspelled-formatter-is-reported ()
  (let ((problems (emacspire-format-test--problems "formatting:\n  python: blakc\n")))
    (should (cl-some (lambda (problem) (string-match-p "formatting\\.python.*blakc" problem))
                     problems))))

(ert-deftest emacspire-format-known-formatter-is-not-reported ()
  (should-not (emacspire-format-test--problems "formatting:\n  python: black\n")))

(ert-deftest emacspire-format-misspelled-formatter-runs-nothing ()
  (should-not (emacspire-format-test--plan "formatting:\n  python: blakc\n"))
  (should (equal '((python-mode . "black") (python-ts-mode . "black"))
                 (emacspire-format-test--plan "formatting:\n  python: black\n"))))

(ert-deftest emacspire-format-config-names-match-the-formatter-table ()
  (should (equal (sort (mapcar #'car emacspire-format-formatters) #'string<)
                 (sort (copy-sequence emacspire-config-formatter-names) #'string<))))

(ert-deftest emacspire-format-plan-maps-modes-to-the-configured-formatter ()
  (let ((plan (emacspire-format-plan
               '(("python" . "black") ("on-save" . t) ("show-errors" . errors)
                 ("rust" . "no-such-formatter")))))
    (should (member '(python-mode . "black") plan))
    (should (member '(python-ts-mode . "black") plan))
    (should-not (cl-find "no-such-formatter" plan :key #'cdr :test #'equal))
    (should-not (cl-find-if (lambda (pair) (memq (car pair) '(on-save show-errors))) plan))))

(provide 'emacspire-format-test)
;;; emacspire-format-test.el ends here
