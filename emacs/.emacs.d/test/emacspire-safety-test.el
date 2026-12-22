;;; emacspire-safety-test.el --- Tests for the security policy and health -*- lexical-binding: t; -*-

;;; Code:

(require 'emacspire-test-helper)
(require 'emacspire-safety)
(require 'emacspire-health)

(defvar package-check-signature)

(ert-deftest emacspire-safety-audit-does-not-pass-allow-unsigned ()
  (let* ((package-check-signature 'allow-unsigned)
         (item (cl-find-if (lambda (r) (string-match-p "unsigned" (cdr r)))
                           (emacspire-safety-audit))))
    (should item)
    (should (eq 'warn (car item)))))

(ert-deftest emacspire-safety-audit-passes-required-signatures ()
  (let* ((package-check-signature t)
         (item (cl-find-if (lambda (r) (string-match-p "must be signed" (cdr r)))
                           (emacspire-safety-audit))))
    (should (eq 'ok (car item)))))

(ert-deftest emacspire-safety-apply-enforces-the-configured-policy ()
  (let ((file (emacspire-test-write-file
               "security:\n  package-signatures: require\n  tls-verify: true\n")))
    (unwind-protect
        (emacspire-test-with-environment nil
          (emacspire-config-load file)
          (should (emacspire-safety-apply))
          (should (eq t package-check-signature)))
      (delete-file file))))

(ert-deftest emacspire-safety-apply-can-relax-signatures-explicitly ()
  (let ((file (emacspire-test-write-file "security:\n  package-signatures: allow-unsigned\n")))
    (unwind-protect
        (emacspire-test-with-environment nil
          (emacspire-config-load file)
          (emacspire-safety-apply)
          (should (eq 'allow-unsigned package-check-signature)))
      (delete-file file)
      (emacspire-config-load (expand-file-name "config.yml" emacspire-test-root))
      (emacspire-safety-apply))))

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
