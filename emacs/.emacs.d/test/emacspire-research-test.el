;;; emacspire-research-test.el --- Tests for project search and occur helpers -*- lexical-binding: t; -*-

;;; Code:

(require 'emacspire-test-helper)
(require 'emacspire-research)

(ert-deftest emacspire-search-rg-arguments-end-options-before-the-pattern ()
  (should (equal '("--line-number" "--no-heading" "--color=never" "--" "x-y")
                 (emacspire-search-rg-arguments "x-y"))))

(ert-deftest emacspire-search-todo-regexp-finds-markers-only-as-words ()
  (should (string-match-p emacspire-search-todo-regexp "TODO: refactor"))
  (should-not (string-match-p emacspire-search-todo-regexp "TODOS are not markers")))

(provide 'emacspire-research-test-test)
;;; emacspire-research-test.el ends here
