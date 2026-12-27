;;; emacspire-dashboard-test.el --- Tests for the dashboard footer -*- lexical-binding: t; -*-

;;; Code:

(require 'emacspire-test-helper)
(require 'emacspire-config)
(require 'emacspire-dashboard)

(ert-deftest emacspire-dashboard-footer-states-the-version-and-health ()
  (should (string-match-p "emacspire 4.0.0.*6 ok"
                          (emacspire-dashboard-footer-text "6 ok, 0 warning(s), 0 failing"))))

(provide 'emacspire-dashboard-test-test)
;;; emacspire-dashboard-test.el ends here
