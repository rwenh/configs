;;; emacspire-completion-test.el --- Tests for completion styles -*- lexical-binding: t; -*-

;;; Code:

(require 'emacspire-test-helper)
(require 'emacspire-config)
(require 'emacspire-completion)

(ert-deftest emacspire-completion-styles-follow-fuzzy-matching ()
  (should (equal '(orderless basic) (emacspire-completion-styles t)))
  (should (equal '(basic partial-completion) (emacspire-completion-styles nil))))

(provide 'emacspire-completion-test-test)
;;; emacspire-completion-test.el ends here
