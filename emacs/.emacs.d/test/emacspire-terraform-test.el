;;; emacspire-terraform-test.el --- Terraform has its own language module -*- lexical-binding: t; -*-

;;; Code:

(require 'emacspire-test-helper)
(require 'emacspire-lang-registry)

(ert-deftest emacspire-terraform-has-its-own-language-module ()
  (should (file-exists-p
           (expand-file-name "emacspire/languages/emacspire-infra.el" emacspire-test-root))))

(ert-deftest emacspire-terraform-files-route-to-that-module ()
  (emacspire-test-load-languages)
  (should (equal "terraform"
                 (plist-get (emacspire-lang-entry-for-file "/tmp/infra/main.tf") :name))))

(ert-deftest emacspire-terraform-is-not-declared-in-the-prose-module ()
  (with-temp-buffer
    (insert-file-contents
     (expand-file-name "emacspire/languages/emacspire-prose.el" emacspire-test-root))
    (should-not (search-forward "terraform" nil t))))

(provide 'emacspire-terraform-test)
;;; emacspire-terraform-test.el ends here
