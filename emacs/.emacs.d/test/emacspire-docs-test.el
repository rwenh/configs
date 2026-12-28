;;; emacspire-docs-test.el --- Tests for offline docsets and help -*- lexical-binding: t; -*-

;;; Code:

(require 'emacspire-test-helper)
(require 'emacspire-docs)

(ert-deftest emacspire-docs-docset-list-splits-the-configured-names ()
  (should (equal '("Python_3" "TypeScript" "Go")
                 (emacspire-docs--docset-list "Python_3, TypeScript,Go "))))

(ert-deftest emacspire-docs-apply-searches-the-configured-docsets ()
  (let ((dash-docs-docsets nil))
    (cl-letf (((symbol-function 'emacspire-config-get)
               (lambda (key &optional default)
                 (if (equal key "docs.docsets") "Go, C" default))))
      (emacspire-docs--apply))
    (should (equal '("Go" "C") dash-docs-docsets))))

(provide 'emacspire-docs-test)
;;; emacspire-docs-test.el ends here
