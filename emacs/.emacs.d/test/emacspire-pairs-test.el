;;; emacspire-pairs-test.el --- Tests for paired-delimiter wrapping -*- lexical-binding: t; -*-

;;; Code:

(require 'emacspire-test-helper)
(require 'emacspire-pairs)

(ert-deftest emacspire-pairs-wraps-the-region-on-both-sides ()
  (let ((transient-mark-mode t))
    (with-temp-buffer
      (insert "abc")
      (set-mark 1)
      (goto-char 4)
      (activate-mark)
      (emacspire-pairs-insert-or-wrap "*")
      (should (equal "*abc*" (buffer-string))))))

(ert-deftest emacspire-pairs-inserts-without-a-region ()
  (with-temp-buffer
    (emacspire-pairs-insert-or-wrap "_")
    (should (equal "_" (buffer-string)))))

(provide 'emacspire-pairs-test-test)
;;; emacspire-pairs-test.el ends here
