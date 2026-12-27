;;; emacspire-windows-test.el --- Tests for window layout -*- lexical-binding: t; -*-

;;; Code:

(require 'emacspire-test-helper)
(require 'emacspire-config)
(require 'emacspire-windows)

(ert-deftest emacspire-windows-split-direction-follows-the-threshold ()
  (should (eq 'right (emacspire-windows-split-direction 200 160)))
  (should (eq 'right (emacspire-windows-split-direction 160 160)))
  (should (eq 'below (emacspire-windows-split-direction 120 160))))

(provide 'emacspire-windows-test-test)
;;; emacspire-windows-test.el ends here
