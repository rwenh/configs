;;; emacspire-hooks-test.el --- A failing hook never breaks the hooks around it -*- lexical-binding: t; -*-

;;; Code:

(require 'emacspire-test-helper)
(require 'emacspire-defaults)
(require 'emacspire-config)
(require 'emacspire-editing)
(require 'emacspire-lsp)

(defun emacspire-hooks-test--labels ()
  "Return the labels of the runtime errors recorded so far."
  (mapcar #'car emacspire-runtime-errors))

(ert-deftest emacspire-reload-runs-the-other-handlers-when-one-fails ()
  (let* ((file (emacspire-test-write-file "environment: default\n"))
         (emacspire-config-file file)
         (emacspire-config--current nil)
         (emacspire-runtime-errors nil)
         (ran nil)
         (emacspire-config-reload-hook
          (list (lambda () (error "a broken handler"))
                (lambda () (push 'second ran)))))
    (unwind-protect
        (emacspire-config-reload)
      (delete-file file))
    (should (memq 'second ran))
    (should (cl-some (lambda (label) (string-prefix-p "reload " label))
                     (emacspire-hooks-test--labels)))))

(ert-deftest emacspire-trim-on-save-cannot-stop-a-save ()
  (let ((emacspire-runtime-errors nil))
    (cl-letf (((symbol-function 'emacspire-text-trim-trailing-whitespace)
               (lambda () (error "trim broke"))))
      (should-not (emacspire-defaults--trim-on-save)))
    (should (member "trim on save" (emacspire-hooks-test--labels)))))

(ert-deftest emacspire-lsp-start-cannot-break-opening-a-buffer ()
  (let ((emacspire-runtime-errors nil))
    (cl-letf (((symbol-function 'emacspire-lsp--worth-starting-p)
               (lambda () (error "size check broke"))))
      (should-not (emacspire-lsp--start)))
    (should (member "language server start" (emacspire-hooks-test--labels)))))

(provide 'emacspire-hooks-test)
;;; emacspire-hooks-test.el ends here
