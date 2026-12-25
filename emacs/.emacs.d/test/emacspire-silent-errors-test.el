;;; emacspire-silent-errors-test.el --- Failures in these modules are reported, not hidden -*- lexical-binding: t; -*-

;;; Code:

(require 'emacspire-test-helper)
(require 'emacspire-config)
(require 'emacspire-project)
(require 'emacspire-windows)
(require 'emacspire-telemetry)

(ert-deftest emacspire-project-a-failed-lookup-is-recorded-not-hidden ()
  (let ((emacspire-runtime-errors nil)
        (emacspire-config--current nil))
    (cl-letf (((symbol-function 'project-current)
               (lambda (&rest _args) (error "lookup broke"))))
      (should-not (emacspire-project-root "/tmp/")))
    (should (member "project" (mapcar #'car emacspire-runtime-errors)))))

(ert-deftest emacspire-project-no-project-is-not-an-error ()
  (let ((emacspire-runtime-errors nil)
        (emacspire-config--current nil))
    (cl-letf (((symbol-function 'project-current)
               (lambda (&rest _args) nil)))
      (should-not (emacspire-project-root "/tmp/")))
    (should-not emacspire-runtime-errors)))

(ert-deftest emacspire-windows-kill-side-windows-skips-the-undeletable-and-records-failures ()
  (let ((emacspire-runtime-errors nil)
        (deleted nil))
    (cl-letf (((symbol-function 'window-list)
               (lambda (&rest _args) '(w-kept w-gone w-bad)))
              ((symbol-function 'window-parameter)
               (lambda (_window _parameter) 'left))
              ((symbol-function 'window-deletable-p)
               (lambda (window) (not (eq window 'w-kept))))
              ((symbol-function 'delete-window)
               (lambda (window)
                 (if (eq window 'w-bad)
                     (error "cannot delete")
                   (push window deleted)))))
      (emacspire-windows-kill-side-windows))
    (should (equal '(w-gone) deleted))
    (should (member "windows" (mapcar #'car emacspire-runtime-errors)))))

(ert-deftest emacspire-telemetry-an-unreadable-boot-record-is-recorded-and-skipped ()
  (let* ((file (make-temp-file "emacspire-boot-log"))
         (emacspire-runtime-errors nil))
    (unwind-protect
        (progn
          (with-temp-file file
            (insert "(:seconds 0.4)\n(:seconds\n"))
          (cl-letf (((symbol-function 'emacspire-telemetry-log-file)
                     (lambda () file)))
            (should (equal '((:seconds 0.4)) (emacspire-telemetry-read))))
          (should (member "telemetry" (mapcar #'car emacspire-runtime-errors))))
      (delete-file file))))

(provide 'emacspire-silent-errors-test)
;;; emacspire-silent-errors-test.el ends here
