;;; emacspire-debug-test.el --- Debugging refuses cleanly when it cannot run -*- lexical-binding: t; -*-

;;; Code:

(require 'emacspire-test-helper)
(require 'emacspire-debug)

(ert-deftest emacspire-debug-start-refuses-when-debugging-is-off ()
  (cl-letf (((symbol-function 'emacspire-config-get)
             (lambda (key &optional default)
               (if (equal key "debug.enable") nil default))))
    (should-error (emacspire-debug-start) :type 'user-error)))

(ert-deftest emacspire-debug-start-refuses-a-mode-with-no-debugger ()
  (cl-letf (((symbol-function 'emacspire-lang-spec-for-mode) (lambda () nil)))
    (with-temp-buffer
      (should-error (emacspire-debug-start) :type 'user-error))))

(provide 'emacspire-debug-test)
;;; emacspire-debug-test.el ends here
