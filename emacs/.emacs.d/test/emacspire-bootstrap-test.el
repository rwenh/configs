;;; emacspire-bootstrap-test.el --- Network tests for the pinned bootstrap -*- lexical-binding: t; -*-

;;; Commentary:
;; These tests clone straight.el from GitHub, so they run only when
;; EMACSPIRE_NETWORK_TESTS is set.  They verify the pin, not the network.

;;; Code:

(require 'emacspire-test-helper)
(require 'emacspire-bootstrap)

(ert-deftest emacspire-bootstrap-clones-and-pins-straight-el ()
  (skip-unless (getenv "EMACSPIRE_NETWORK_TESTS"))
  (skip-unless (executable-find "git"))
  (let* ((user-emacs-directory (file-name-as-directory (emacspire-test-temp-dir)))
         (dir (emacspire-bootstrap--directory)))
    (should (emacspire-bootstrap--clone dir))
    (should (emacspire-bootstrap--pin dir))
    (should (equal emacspire-bootstrap-commit (emacspire-bootstrap--head dir)))
    (should (file-exists-p (expand-file-name "bootstrap.el" dir)))))

(ert-deftest emacspire-bootstrap-pin-is-a-full-commit-hash ()
  (should (string-match-p "\\`[0-9a-f]\\{40\\}\\'" emacspire-bootstrap-commit)))

(provide 'emacspire-bootstrap-test)
;;; emacspire-bootstrap-test.el ends here
