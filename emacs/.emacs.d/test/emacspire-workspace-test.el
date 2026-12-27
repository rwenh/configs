;;; emacspire-workspace-test.el --- Tests for workspace defaults -*- lexical-binding: t; -*-

;;; Code:

(require 'emacspire-test-helper)
(require 'emacspire-config)
(require 'emacspire-workspace)

(ert-deftest emacspire-workspace-defaults-come-from-config ()
  (let ((file (emacspire-test-write-file "workspace:\n  defaults:\n    - main\n    - notes\n")))
    (unwind-protect
        (progn
          (emacspire-test-with-environment nil (emacspire-config-load file))
          (should (equal '("main" "notes") (emacspire-workspace-defaults))))
      (delete-file file))))

(provide 'emacspire-workspace-test-test)
;;; emacspire-workspace-test.el ends here
