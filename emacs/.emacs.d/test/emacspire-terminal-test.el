;;; emacspire-terminal-test.el --- Tests for vterm's first-use setup -*- lexical-binding: t; -*-

;;; Code:

(require 'emacspire-test-helper)
(require 'emacspire-terminal)

(ert-deftest emacspire-terminal-names-every-missing-vterm-requirement ()
  (cl-letf (((symbol-function 'executable-find) (lambda (&rest _) nil))
            ((symbol-function 'emacspire-terminal--header-present-p) (lambda (_) nil)))
    (should (equal '("cmake" "libtoolize" "vterm.h")
                   (mapcar #'car (emacspire-terminal--missing-vterm-requirements))))))

(ert-deftest emacspire-terminal-stops-with-the-install-line-for-a-missing-tool ()
  (cl-letf (((symbol-function 'executable-find)
             (lambda (program &rest _) (unless (equal program "cmake") "/usr/bin/x")))
            ((symbol-function 'emacspire-terminal--header-present-p) (lambda (_) t)))
    (let ((message (condition-case e
                       (progn (emacspire-terminal--check-vterm-requirements) nil)
                     (user-error (error-message-string e)))))
      (should (string-match-p "missing cmake" message))
      (should (string-match-p "install cmake" message)))))

(ert-deftest emacspire-terminal-build-is-skipped-when-the-module-exists ()
  (let ((repo (make-temp-file "emacspire-vterm" t))
        (emacspire-var-directory (make-temp-file "emacspire-var" t)))
    (unwind-protect
        (progn
          (with-temp-file (expand-file-name "vterm-module.so" repo) (insert "built"))
          (cl-letf (((symbol-function 'call-process)
                     (lambda (&rest _) (error "should not build"))))
            (emacspire-terminal--build-vterm-module repo)))
      (delete-directory repo t)
      (delete-directory emacspire-var-directory t))))

(provide 'emacspire-terminal-test)
;;; emacspire-terminal-test.el ends here
