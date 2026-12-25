;;; emacspire-config-env-test.el --- Environment overrides are checked -*- lexical-binding: t; -*-

;;; Code:

(require 'emacspire-test-helper)
(require 'emacspire-config)

(defun emacspire-config-env-test--problems (text)
  "Return the configuration problems that TEXT produces."
  (let ((file (emacspire-test-write-file text)))
    (unwind-protect
        (plist-get (emacspire-config-build file) :problems)
      (delete-file file))))

(defun emacspire-config-env-test--mentions (problems key)
  "Non-nil when one of PROBLEMS mentions KEY."
  (cl-some (lambda (problem) (string-match-p (regexp-quote key) problem)) problems))

(ert-deftest emacspire-config-env-a-misspelled-environment-key-is-reported ()
  (should (emacspire-config-env-test--mentions
           (emacspire-config-env-test--problems
            "environment: work\nenvironments:\n  work:\n    git-user-mail: someone@example.com\n")
           "git-user-mail")))

(ert-deftest emacspire-config-env-a-declared-environment-key-is-accepted ()
  (should-not (emacspire-config-env-test--mentions
               (emacspire-config-env-test--problems
                "environment: work\nenvironments:\n  work:\n    git-user-name: Work Person\n")
               "git-user-name")))

(ert-deftest emacspire-config-env-match-is-accepted ()
  (should-not (emacspire-config-env-test--problems
               "environment: work\nenvironments:\n  work:\n    match: corp\n")))

(ert-deftest emacspire-config-env-every-override-the-modules-read-is-declared ()
  (dolist (key '("theme" "git-user-name" "git-user-email" "org-directory" "org-agenda-files"))
    (should (assoc key emacspire-config-environment-keys))))

(provide 'emacspire-config-env-test)
;;; emacspire-config-env-test.el ends here
