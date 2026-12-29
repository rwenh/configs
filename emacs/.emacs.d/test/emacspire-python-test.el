;;; emacspire-python-test.el --- The Python debugger setting -*- lexical-binding: t; -*-

;;; Commentary:

;; dap-mode defaults to ptvsd, which this configuration does not install.  Loading
;; dap-python must switch the debugger to debugpy.  A stand-in dap-python.el takes
;; the package's place, so the test runs without the package.

;;; Code:

(require 'ert)
(require 'emacspire-test-helper)

(defvar dap-python-debugger)

(ert-deftest emacspire-python-dap-uses-debugpy-once-dap-python-loads ()
  (emacspire-test-load-languages)
  (let* ((dir (emacspire-test-temp-dir))
         (file (expand-file-name "dap-python.el" dir)))
    (unwind-protect
        (progn
          (with-temp-file file
            (insert "(defvar dap-python-debugger 'ptvsd)\n(provide 'dap-python)\n"))
          (let ((dap-python-debugger 'ptvsd))
            (should (eq dap-python-debugger 'ptvsd))
            (load file nil t)
            (should (eq dap-python-debugger 'debugpy))))
      (delete-directory dir t))))
