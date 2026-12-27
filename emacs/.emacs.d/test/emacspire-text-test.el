;;; emacspire-text-test.el --- Tests for the everyday text commands -*- lexical-binding: t; -*-

;;; Code:

(require 'emacspire-test-helper)
(require 'emacspire-config)
(require 'emacspire-text)

(ert-deftest emacspire-text-date-string-follows-the-prefix ()
  (let ((moment (encode-time (list 30 30 14 17 12 2026 nil nil nil))))
    (should (equal "2026-12-17" (emacspire-text-date-string 1 moment)))
    (should (equal "2026-12-17 14:30" (emacspire-text-date-string 4 moment)))
    (should (string-match-p "\\`\\[2026-12-17 [A-Za-z]+ 14:30\\]\\'"
                            (emacspire-text-date-string 16 moment)))))

(ert-deftest emacspire-text-smart-beginning-of-line-toggles ()
  (with-temp-buffer
    (insert "  foo")
    (emacspire-text-smart-beginning-of-line)
    (should (= 3 (point)))
    (emacspire-text-smart-beginning-of-line)
    (should (= 1 (point)))))

(ert-deftest emacspire-text-kill-line-backward-stops-at-indentation ()
  (with-temp-buffer
    (insert "    foo")
    (emacspire-text-kill-line-backward)
    (should (equal "    " (buffer-string)))))

(ert-deftest emacspire-text-duplicate-line-leaves-point-on-the-copy ()
  (with-temp-buffer
    (insert "abc")
    (goto-char 1)
    (emacspire-text-duplicate-line-or-region 1)
    (should (equal "abc\nabc" (buffer-string)))
    (should (= 2 (line-number-at-pos)))))

(ert-deftest emacspire-text-open-line-below-starts-a-new-line ()
  (with-temp-buffer
    (insert "foo")
    (goto-char 1)
    (emacspire-text-open-line-below)
    (should (equal "foo\n" (buffer-string)))
    (should (= 2 (line-number-at-pos)))))

(provide 'emacspire-text-test-test)
;;; emacspire-text-test.el ends here
