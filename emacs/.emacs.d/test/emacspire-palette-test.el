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

(ert-deftest emacspire-palette-runs-the-command-that-was-chosen ()
  "Choosing an entry runs that command, and only that command."
  (emacspire-keys-declare-defaults)
  (let* ((entry (cl-find-if (lambda (e) (eq (cdr e) 'emacspire-config-show))
                            (emacspire-palette-entries)))
         (ran nil))
    (should entry)
    (cl-letf (((symbol-function 'completing-read)
               (lambda (&rest _) (car entry)))
              ((symbol-function 'call-interactively)
               (lambda (command &rest _) (setq ran command))))
      (emacspire-palette))
    (should (eq ran 'emacspire-config-show))))

(provide 'emacspire-palette-test-test)
;;; emacspire-palette-test.el ends here
