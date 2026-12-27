;;; emacspire-look-test.el --- Tests for the health glyph in the mode line -*- lexical-binding: t; -*-

;;; Code:

(require 'emacspire-test-helper)
(require 'emacspire-config)
(require 'emacspire-health)
(require 'emacspire-look)

(ert-deftest emacspire-look-health-glyph-ranks-failures-above-warnings ()
  (should (equal "✓" (emacspire-look-health-glyph '(("a" ok "x")))))
  (should (equal "!" (emacspire-look-health-glyph '(("a" ok "x") ("b" warn "y")))))
  (should (equal "✗" (emacspire-look-health-glyph '(("a" warn "y") ("b" fail "z"))))))

(provide 'emacspire-look-test-test)
;;; emacspire-look-test.el ends here
