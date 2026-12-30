;;; emacspire-safety-test.el --- Tests for the security policy and health -*- lexical-binding: t; -*-

;;; Code:

(require 'emacspire-test-helper)
(require 'emacspire-safety)
(require 'emacspire-health)

(defvar package-check-signature)

(ert-deftest emacspire-safety-audit-never-claims-signatures-are-verified ()
  "The signature line says the truth, as information, not as a permanent warning."
  (let ((item (cl-find-if (lambda (r) (string-match-p "not verified" (cdr r)))
                          (emacspire-safety-audit))))
    (should item)
    (should (eq 'info (car item)))))

(ert-deftest emacspire-safety-signature-line-names-a-lock-file-only-when-it-exists ()
  "The signature line must not cite a lock file that is not there."
  (let* ((dir (file-name-as-directory (emacspire-test-temp-dir)))
         (user-emacs-directory dir)
         (line (lambda ()
                 (cdr (cl-find-if (lambda (r) (string-match-p "not verified" (cdr r)))
                                  (emacspire-safety-audit))))))
    (should (string-match-p "no lock file is present" (funcall line)))
    (should-not (string-match-p "emacspire\\.lock\\.el" (funcall line)))
    (with-temp-file (expand-file-name "emacspire.lock.el" dir)
      (insert ";; lock\n"))
    (should (string-match-p "emacspire\\.lock\\.el" (funcall line)))
    (should-not (string-match-p "no lock file is present" (funcall line)))))

(ert-deftest emacspire-safety-signature-setting-is-reported-as-having-no-effect ()
  (let ((file (emacspire-test-write-file "security:\n  package-signatures: allow-unsigned\n")))
    (unwind-protect
        (emacspire-test-with-environment nil
          (emacspire-config-load file)
          (should (eq 'info (car (cl-find-if (lambda (r) (string-match-p "no effect" (cdr r)))
                                             (emacspire-safety-audit))))))
      (delete-file file)
      (emacspire-config-load (expand-file-name "config.yml" emacspire-test-root))
      (emacspire-safety-apply))))

(ert-deftest emacspire-safety-the-policy-is-re-applied-on-reload ()
  (should (memq #'emacspire-safety-apply emacspire-config-reload-hook)))

(ert-deftest emacspire-safety-apply-enforces-the-configured-policy ()
  (let ((file (emacspire-test-write-file
               "security:\n  package-signatures: require\n  tls-verify: true\n")))
    (unwind-protect
        (emacspire-test-with-environment nil
          (emacspire-config-load file)
          (should (emacspire-safety-apply))
          (should (emacspire-safety-apply))
          (should-not (cl-find-if (lambda (r) (string-match-p "no effect" (cdr r)))
                                  (emacspire-safety-audit))))
      (delete-file file))))

(ert-deftest emacspire-safety-apply-can-relax-signatures-explicitly ()
  (let ((file (emacspire-test-write-file "security:\n  package-signatures: allow-unsigned\n")))
    (unwind-protect
        (emacspire-test-with-environment nil
          (emacspire-config-load file)
          (emacspire-safety-apply)
          (should (cl-find-if (lambda (r) (string-match-p "no effect" (cdr r)))
                              (emacspire-safety-audit))))
      (delete-file file)
      (emacspire-config-load (expand-file-name "config.yml" emacspire-test-root))
      (emacspire-safety-apply))))

(defun emacspire-safety-test--line (regexp)
  "Return the audit item whose text matches REGEXP."
  (cl-find-if (lambda (r) (string-match-p regexp (cdr r))) (emacspire-safety-audit)))

(ert-deftest emacspire-safety-tls-off-is-a-failure ()
  (let ((gnutls-verify-error nil))
    (should (eq 'fail (car (emacspire-safety-test--line "certificate verification is OFF"))))))

(ert-deftest emacspire-safety-plaintext-source-is-a-warning-even-beside-an-encrypted-one ()
  (let ((auth-sources '("~/.authinfo.gpg" "~/.netrc")))
    (let ((item (emacspire-safety-test--line "plaintext credential source")))
      (should (eq 'warn (car item)))
      (should (string-match-p "\\.netrc" (cdr item))))))

(ert-deftest emacspire-safety-encrypted-only-sources-are-ok ()
  (let ((auth-sources '("~/.authinfo.gpg")))
    (should (eq 'ok (car (emacspire-safety-test--line "no plaintext credential source"))))))

(ert-deftest emacspire-safety-missing-lock-is-a-warning-and-a-present-lock-is-ok ()
  (let* ((dir (file-name-as-directory (emacspire-test-temp-dir)))
         (user-emacs-directory dir))
    (should (eq 'warn (car (emacspire-safety-test--line "no emacspire.lock.el"))))
    (with-temp-file (expand-file-name "emacspire.lock.el" dir)
      (insert ";; lock\n"))
    (should (eq 'ok (car (emacspire-safety-test--line "pinned by emacspire.lock.el"))))))

(ert-deftest emacspire-safety-weak-prime-size-is-a-failure-and-2048-a-warning ()
  (let ((gnutls-min-prime-bits 1024))
    (should (eq 'fail (car (emacspire-safety-test--line "only 1024 bits")))))
  (let ((gnutls-min-prime-bits 2048))
    (should (eq 'warn (car (emacspire-safety-test--line "2048 bits; 3072")))))
  (let ((gnutls-min-prime-bits 3072))
    (should (eq 'ok (car (emacspire-safety-test--line "minimum prime size is 3072 bits"))))))

(ert-deftest emacspire-safety-missing-git-is-a-failure ()
  (cl-letf (((symbol-function 'executable-find)
             (lambda (program &rest _) (unless (equal program "git") "/usr/bin/x"))))
    (should (eq 'fail (car (emacspire-safety-test--line "git is missing"))))))

(ert-deftest emacspire-safety-no-encrypted-source-and-no-gpg-are-warnings ()
  (let ((auth-sources nil))
    (should (eq 'warn (car (emacspire-safety-test--line "no encrypted credential file")))))
  (cl-letf (((symbol-function 'executable-find)
             (lambda (program &rest _) (unless (equal program "gpg") "/usr/bin/x"))))
    (should (eq 'warn (car (emacspire-safety-test--line "gpg was not found"))))))

(ert-deftest emacspire-safety-custom-settings-written-into-init-is-a-warning ()
  (let ((custom-file user-init-file))
    (should (eq 'warn (car (emacspire-safety-test--line "written into init.el"))))))

(ert-deftest emacspire-safety-tls-state-unknown-without-gnutls-is-a-warning ()
  "When gnutls is not loaded the audit says so, rather than claiming TLS is checked."
  (let ((saved (and (boundp 'gnutls-verify-error) (symbol-value 'gnutls-verify-error))))
    (unwind-protect
        (progn
          (makunbound 'gnutls-verify-error)
          (should (eq 'warn (car (emacspire-safety-test--line "gnutls is not loaded")))))
      (set 'gnutls-verify-error saved))))

(ert-deftest emacspire-health-runs-registered-checks-in-order ()
  (let ((emacspire-health--checks nil))
    (emacspire-health-register "always-ok" (lambda () (cons 'ok "fine")))
    (emacspire-health-register "broken" (lambda () (error "nope")))
    (let ((results (emacspire-health-run)))
      (should (equal '("always-ok" "broken") (mapcar #'car results)))
      (should (eq 'ok (nth 1 (nth 0 results))))
      (should (eq 'fail (nth 1 (nth 1 results))))
      (should (string-match-p "nope" (nth 2 (nth 1 results)))))))

(ert-deftest emacspire-health-register-replaces-an-earlier-check ()
  (let ((emacspire-health--checks nil))
    (emacspire-health-register "x" (lambda () (cons 'ok "one")))
    (emacspire-health-register "x" (lambda () (cons 'warn "two")))
    (should (= 1 (length emacspire-health--checks)))
    (should (eq 'warn (nth 1 (car (emacspire-health-run)))))))

(ert-deftest emacspire-health-builtin-checks-are-present ()
  (let ((names (mapcar #'car (emacspire-health-run))))
    (dolist (required '("emacs-version" "configuration" "modules" "security" "git"))
      (should (member required names)))))

(provide 'emacspire-safety-test)
;;; emacspire-safety-test.el ends here
