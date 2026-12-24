;;; emacspire-terraform-test.el --- Terraform has its own language module -*- lexical-binding: t; -*-

;;; Code:

(require 'emacspire-test-helper)
(require 'emacspire-lazy)

(ert-deftest emacspire-terraform-has-its-own-language-module ()
  (should (file-exists-p
           (expand-file-name "lisp/lang/emacspire-terraform.el" emacspire-test-root))))

(ert-deftest emacspire-terraform-files-route-to-that-module ()
  (let ((entry (emacspire-lazy-entry-for-file "/tmp/infra/main.tf")))
    (should (equal "terraform" (nth 0 entry)))
    (should (eq 'emacspire-terraform (nth 1 entry)))))

(ert-deftest emacspire-terraform-is-not-declared-in-the-prose-module ()
  (with-temp-buffer
    (insert-file-contents
     (expand-file-name "lisp/lang/emacspire-prose.el" emacspire-test-root))
    (should-not (search-forward "terraform" nil t))))

(provide 'emacspire-terraform-test)
;;; emacspire-terraform-test.el ends here
