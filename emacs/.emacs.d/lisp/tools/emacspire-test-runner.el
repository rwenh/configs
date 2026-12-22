;;; emacspire-test-runner.el --- Run the tests of a file, project or function -*- lexical-binding: t; -*-

;;; Commentary:

;; Tests run through `compile', from the project root, so failures link back to
;; their lines.  The commands come from the language declaration (:test), where
;; %f is the file and %s is the function at point.  Nothing here knows any
;; particular test framework.

;;; Code:

(require 'cl-lib)
(require 'emacspire-lang-registry)

(declare-function which-function "which-func")

(defun emacspire-test--template (kind)
  "Return the test command template of KIND for the current language."
  (let* ((spec (emacspire-lang-spec-for-mode))
         (template (and spec (plist-get (plist-get spec :test) kind))))
    (unless template
      (user-error "No %s test command is set for %s" kind major-mode))
    template))

(defun emacspire-test--run (kind &optional function)
  "Run the tests of KIND, naming FUNCTION when one is given."
  (emacspire-lang-compile
   (emacspire-lang-expand (emacspire-test--template kind)
                          (buffer-file-name)
                          function)))

(defun emacspire-test-file ()
  "Run the tests of the current file."
  (interactive)
  (emacspire-test--run :file))

(defun emacspire-test-project ()
  "Run every test in the project."
  (interactive)
  (emacspire-test--run :project))

(defun emacspire-test-at-point ()
  "Run the test for the function or method at point."
  (interactive)
  (let ((function (which-function)))
    (unless function
      (user-error "Put point inside a function or method"))
    (emacspire-test--run :point function)))

(provide 'emacspire-test-runner)
;;; emacspire-test-runner.el ends here
