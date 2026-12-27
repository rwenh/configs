;;; emacspire-git-test.el --- Commit identity follows the active config -*- lexical-binding: t; -*-

;;; Code:

(require 'emacspire-test-helper)
(require 'emacspire-kernel)
(require 'emacspire-config)
(require 'emacspire-git)

(defun emacspire-git-test--config (name email &optional git-off)
  "Return the text of a config whose work environment has NAME and EMAIL.
A nil NAME or EMAIL is written as ~, which means no value.  GIT-OFF turns Git off."
  (format "environment: work\ngit:\n  enable: %s\nenvironments:\n  work:\n    git-user-name: %s\n    git-user-email: %s\n"
          (if git-off "false" "true")
          (or name "~")
          (or email "~")))

(defun emacspire-git-test--apply (text)
  "Make TEXT the active configuration, then apply the identity it names."
  (let* ((file (emacspire-test-write-file text))
         (emacspire-config--current
          (emacspire-test-with-environment "work"
            (emacspire-config-build file))))
    (unwind-protect
        (emacspire-git-apply-identity)
      (delete-file file))))

(defmacro emacspire-git-test--isolated (&rest body)
  "Run BODY with its own copy of the process environment and no exported state."
  (declare (indent 0))
  `(let ((process-environment (copy-sequence process-environment))
         (emacspire-git--exported nil))
     ,@body))

(ert-deftest emacspire-git-identity-is-exported-from-the-environment-config ()
  (emacspire-git-test--isolated
    (emacspire-git-test--apply
     (emacspire-git-test--config "Work Person" "work@example.com"))
    (should (equal "Work Person" (getenv "GIT_AUTHOR_NAME")))
    (should (equal "Work Person" (getenv "GIT_COMMITTER_NAME")))
    (should (equal "work@example.com" (getenv "GIT_AUTHOR_EMAIL")))))

(ert-deftest emacspire-git-removed-identity-is-cleared-on-reload ()
  (emacspire-git-test--isolated
    (emacspire-git-test--apply
     (emacspire-git-test--config "Work Person" "work@example.com"))
    (emacspire-git-test--apply (emacspire-git-test--config nil nil))
    (should-not (getenv "GIT_AUTHOR_NAME"))
    (should-not (getenv "GIT_COMMITTER_NAME"))
    (should-not (getenv "GIT_AUTHOR_EMAIL"))
    (should-not emacspire-git--exported)))

(ert-deftest emacspire-git-reload-gives-back-a-value-the-environment-held ()
  (emacspire-git-test--isolated
    (setenv "GIT_AUTHOR_NAME" "From the shell")
    (emacspire-git-test--apply (emacspire-git-test--config "Work Person" nil))
    (should (equal "Work Person" (getenv "GIT_AUTHOR_NAME")))
    (emacspire-git-test--apply (emacspire-git-test--config nil nil))
    (should (equal "From the shell" (getenv "GIT_AUTHOR_NAME")))))

(ert-deftest emacspire-git-identity-exports-nothing-while-git-is-off ()
  (emacspire-git-test--isolated
    (emacspire-git-test--apply
     (emacspire-git-test--config "Work Person" "work@example.com" t))
    (should-not (getenv "GIT_AUTHOR_NAME"))
    (should-not (getenv "GIT_AUTHOR_EMAIL"))))

(ert-deftest emacspire-git-enabled-follows-the-config ()
  (let ((file (emacspire-test-write-file "git:\n  enable: false\n")))
    (unwind-protect
        (progn
          (emacspire-test-with-environment nil (emacspire-config-load file))
          (should-not (emacspire-git-enabled-p)))
      (delete-file file))))

(provide 'emacspire-git-test)
;;; emacspire-git-test.el ends here
