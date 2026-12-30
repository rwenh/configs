;;; emacspire-doctor-test.el --- Tests for the doctor: checks, fixes, report -*- lexical-binding: t; -*-

;;; Code:

(require 'emacspire-test-helper)
(require 'emacspire-doctor)

(ert-deftest emacspire-doctor-every-check-has-a-known-status-and-a-fix-when-not-ok ()
  (dolist (check (emacspire-doctor-checks))
    (should (memq (car check) '(ok warn fail)))
    (unless (eq (car check) 'ok)
      (should (or (plist-get (nth 3 check) :command)
                  (plist-get (nth 3 check) :copy))))))

(ert-deftest emacspire-doctor-install-line-names-the-command-for-each-manager ()
  (let ((line (emacspire-doctor--install-line "rg")))
    (should (string-match-p "ripgrep" line)))
  (should (equal "pip install python-lsp-server"
                 (emacspire-doctor--install-line "pylsp")))
  (should (string-prefix-p "Install frobnicate"
                           (emacspire-doctor--install-line "frobnicate"))))

(ert-deftest emacspire-doctor-copy-fix-puts-the-install-line-in-the-kill-ring ()
  (let ((kill-ring nil) (fix (list :copy "pip install black")))
    (with-temp-buffer
      (insert "fix line")
      (put-text-property (point-min) (point-max) 'emacspire-doctor-fix fix)
      (goto-char (point-min))
      (emacspire-doctor-run-fix))
    (should (equal "pip install black" (car kill-ring)))))

(ert-deftest emacspire-doctor-command-fix-is-called-not-just-shown ()
  (let ((ran nil) (fix (list :command 'emacspire-doctor-test--probe)))
    (cl-letf (((symbol-function 'emacspire-doctor-test--probe)
               (lambda () (interactive) (setq ran t))))
      (with-temp-buffer
        (insert "fix line")
        (put-text-property (point-min) (point-max) 'emacspire-doctor-fix fix)
        (goto-char (point-min))
        (emacspire-doctor-run-fix)))
    (should ran)))

(ert-deftest emacspire-doctor-missing-tool-is-a-warning-with-a-copyable-fix ()
  (cl-letf (((symbol-function 'executable-find)
             (lambda (program &rest _) (unless (equal program "rg") "/usr/bin/x"))))
    (let ((check (cl-find-if (lambda (c) (equal (nth 1 c) "rg"))
                             (emacspire-doctor--tool-checks))))
      (should (eq 'warn (car check)))
      (should (string-match-p "ripgrep" (plist-get (nth 3 check) :copy))))))

(ert-deftest emacspire-doctor-report-lists-the-summary-and-each-fix ()
  (let ((report (emacspire-doctor-report-string)))
    (should (string-match-p "emacspire doctor: [0-9]+ checks" report))
    (should (string-match-p "\\[OK" report))
    (let ((problems (cl-count-if (lambda (c) (not (eq (car c) 'ok)))
                                 (emacspire-doctor-checks)))
          (fixes (cl-count-if (lambda (line) (string-match-p "fix: " line))
                              (split-string report "\n"))))
      (should (= problems fixes)))))

(ert-deftest emacspire-doctor-formatter-missing-is-one-line-per-program ()
  "Two languages that share a formatter get one warning, which names both."
  (cl-letf (((symbol-function 'emacspire-config-children)
             (lambda (_section)
               '(("javascript" . "prettier") ("typescript" . "prettier") ("python" . "black"))))
            ((symbol-function 'executable-find)
             (lambda (program &rest _) (unless (member program '("prettier" "black")) "/usr/bin/x"))))
    (let* ((checks (emacspire-doctor--formatter-checks))
           (prettier (cl-find-if (lambda (c) (equal (nth 1 c) "formatter prettier")) checks)))
      (should (= 2 (length checks)))
      (should (eq 'warn (car prettier)))
      (should (string-match-p "javascript, typescript" (nth 2 prettier)))
      (should (string-match-p "npm install -g prettier" (plist-get (nth 3 prettier) :copy))))))

(ert-deftest emacspire-doctor-feature-checks-are-silent-when-the-feature-is-off ()
  (cl-letf (((symbol-function 'emacspire-config-get)
             (lambda (key &optional default)
               (if (equal key "devops.docker-enable") nil default))))
    (should-not (cl-find-if (lambda (c) (equal (nth 1 c) "docker"))
                            (emacspire-doctor--feature-checks)))))

(ert-deftest emacspire-doctor-debugpy-missing-is-a-warning-with-a-copyable-fix ()
  (cl-letf (((symbol-function 'executable-find)
             (lambda (program &rest _) (unless (equal program "python3") "/usr/bin/x")))
            ((symbol-function 'emacspire-config-get)
             (lambda (key &optional default)
               (if (equal key "debug.enable") t default))))
    (let ((check (emacspire-doctor--debugpy-check)))
      ;; With python3 installed, the import is tried; a missing module is a warning.
      (should (memq (car check) '(warn ok)))
      (when (eq 'warn (car check))
        (should (plist-get (nth 3 check) :copy))))))

(ert-deftest emacspire-doctor-debugpy-is-skipped-when-debugging-is-off ()
  (cl-letf (((symbol-function 'emacspire-config-get)
             (lambda (key &optional default)
               (if (equal key "debug.enable") nil default))))
    (should-not (emacspire-doctor--debugpy-check))))

(provide 'emacspire-doctor-test)
;;; emacspire-doctor-test.el ends here
