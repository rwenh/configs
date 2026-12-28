;;; emacspire-cli-test.el --- Tests for the emacspire command line -*- lexical-binding: t; -*-

;;; Code:

(require 'emacspire-test-helper)

(defun emacspire-cli-test--run (&rest args)
  "Run bin/emacspire with ARGS; return (EXIT-CODE . OUTPUT)."
  (with-temp-buffer
    (let ((code (apply #'call-process "bash" nil t nil
                       (expand-file-name "bin/emacspire" emacspire-test-root) args)))
      (cons code (buffer-string)))))

(ert-deftest emacspire-cli-help-lists-every-command ()
  (let ((result (emacspire-cli-test--run "help")))
    (should (= 0 (car result)))
    (dolist (command '("env" "sync" "doctor" "check" "lock" "thaw" "upgrade"))
      (should (string-match-p (concat "^  " command "\\b") (cdr result))))))

(ert-deftest emacspire-cli-unknown-command-exits-with-usage-error ()
  (let ((result (emacspire-cli-test--run "no-such-command")))
    (should (= 2 (car result)))
    (should (string-match-p "unknown command" (cdr result)))))

(provide 'emacspire-cli-test)
;;; emacspire-cli-test.el ends here
