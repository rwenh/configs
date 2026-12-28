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

(require 'emacspire-writing)

(ert-deftest emacspire-writing-toggle-wraps-at-the-configured-width-and-restores ()
  (with-temp-buffer
    (emacspire-writing-toggle)
    (should (= 72 fill-column))
    (should (bound-and-true-p visual-line-mode))
    (emacspire-writing-toggle)
    (should-not (bound-and-true-p visual-line-mode))
    (should-not emacspire-writing--saved)))

(ert-deftest emacspire-writing-count-counts-words-and-characters ()
  (with-temp-buffer
    (insert "one two three")
    (should (string-match-p "3 words, 13 characters" (let (msg)
                                                       (cl-letf (((symbol-function 'message)
                                                                  (lambda (fmt &rest args)
                                                                    (setq msg (apply #'format fmt args)))))
                                                         (emacspire-writing-count))
                                                       msg)))))

(provide 'emacspire-palette-test-test)
;;; emacspire-palette-test.el ends here
