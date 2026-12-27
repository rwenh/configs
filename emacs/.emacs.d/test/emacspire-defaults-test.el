;;; emacspire-defaults-test.el --- Tests for built-in editing defaults -*- lexical-binding: t; -*-

;;; Code:

(require 'emacspire-test-helper)
(require 'emacspire-defaults)

(ert-deftest emacspire-defaults-leave-indentation-spaces-and-save-place-on ()
  (require 'emacspire-defaults)
  (should-not (default-value 'indent-tabs-mode))
  (should (= 4 (default-value 'tab-width)))
  (should (default-value 'require-final-newline)))

(ert-deftest emacspire-audit-trim-keeps-whitespace-that-is-content ()
  (require 'emacspire-text)
  (with-temp-buffer
    (insert "--- a/x\n+++ b/x\n@@ -1,3 +1,3 @@\n a\n \n-b\n+c   \n")
    (setq buffer-file-name "/tmp/emacspire-audit/change.patch")
    (should-not (emacspire-text-trim-trailing-whitespace))
    (should (string-match-p "\n \n-b\n\\+c   \n" (buffer-string)))
    (setq buffer-file-name nil))
  (with-temp-buffer
    (insert "Line one  \nLine two\n")
    (setq buffer-file-name "/tmp/emacspire-audit/notes.md")
    (should-not (emacspire-text-trim-trailing-whitespace))
    (should (equal "Line one  \nLine two\n" (buffer-string)))
    (setq buffer-file-name nil)))

(ert-deftest emacspire-audit-trim-still-trims-code ()
  (require 'emacspire-text)
  (with-temp-buffer
    (insert "x = 1   \n")
    (setq buffer-file-name "/tmp/emacspire-audit/code.py")
    (should (emacspire-text-trim-trailing-whitespace))
    (should (equal "x = 1\n" (buffer-string)))
    (setq buffer-file-name nil)))

(provide 'emacspire-defaults-test-test)
;;; emacspire-defaults-test.el ends here
