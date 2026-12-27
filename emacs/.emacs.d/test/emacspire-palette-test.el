;;; emacspire-palette-test.el --- Tests for the command palette -*- lexical-binding: t; -*-

;;; Code:

(require 'emacspire-test-helper)
(require 'emacspire-keys)
(require 'emacspire-palette)

(ert-deftest emacspire-palette-lists-the-declared-keys-with-their-commands ()
  (emacspire-keys-declare-defaults)
  (let ((entries (emacspire-palette-entries)))
    (should (cl-some (lambda (e) (string-match-p "C-c i p" (car e))) entries))
    (should (cl-every (lambda (e) (and (stringp (car e)) (symbolp (cdr e)))) entries))))

(provide 'emacspire-palette-test-test)
;;; emacspire-palette-test.el ends here
