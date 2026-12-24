;;; emacspire-audit-test.el --- Regression tests for the audit fixes -*- lexical-binding: t; -*-

;;; Commentary:

;; Each test here guards one defect found in the audit (see AUDIT-REPORT.md),
;; so the defect cannot come back unnoticed.

;;; Code:

(require 'ert)
(require 'cl-lib)

;;;; Tree-sitter fallback: a missing grammar must not leave a dead buffer

(defun emacspire-audit-test--fallback (language feature classic)
  "Check that LANGUAGE declares CLASSIC as the fallback when its grammar is missing."
  (require feature)
  (let* ((plist (cdr (assoc language emacspire-lang--table)))
         (modes (plist-get plist :modes)))
    (should (memq classic modes))
    (should (member classic (plist-get plist :packages)))
    (cl-letf (((symbol-function classic) #'ignore))
      (should (equal (list (cons (intern (replace-regexp-in-string
                                          "-mode\\'" "-ts-mode" (symbol-name classic)))
                                 classic))
                     (emacspire-lang--remap-pairs modes nil))))))

(ert-deftest emacspire-audit-typescript-declares-a-classic-fallback ()
  (emacspire-audit-test--fallback "typescript" 'emacspire-web 'typescript-mode))

(ert-deftest emacspire-audit-csharp-declares-a-classic-fallback ()
  (emacspire-audit-test--fallback "csharp" 'emacspire-csharp 'csharp-mode))

;;;; Language routing on every find-file

(ert-deftest emacspire-audit-remote-files-are-routed-without-marker-probes ()
  "A TRAMP file is routed by name; project markers must not be probed remotely."
  (require 'emacspire-lazy)
  (cl-letf (((symbol-function 'emacspire-project-root)
             (lambda (&rest _) (error "project root probed for a remote file")))
            ((symbol-function 'file-remote-p)
             (lambda (file &rest _) (and (string-prefix-p "/ssh:" file) "/ssh:host:"))))
    ;; A name that a pattern claims is routed without any probe.
    (should (equal "python" (nth 0 (emacspire-lazy-entry-for-file "/ssh:host:/srv/app/tool.py"))))
    ;; A name only a project marker could claim must not probe the remote
    ;; project root: it is left unrouted, and no error escapes.
    (should-not (emacspire-lazy-entry-for-file "/ssh:host:/srv/app/Makefile"))))

(ert-deftest emacspire-audit-routing-error-does-not-block-find-file ()
  "An error while routing must be recorded, not raised into find-file."
  (require 'emacspire-lazy)
  (cl-letf (((symbol-function 'emacspire-lazy-entry-for-file)
             (lambda (&rest _) (error "routing broke"))))
    (with-temp-buffer
      (setq buffer-file-name "/tmp/emacspire-audit-x.py")
      (should-not (emacspire-lazy--on-find-file))
      (setq buffer-file-name nil))))

;;;; Terraform apply plans first, asks next, and applies only the saved plan

(ert-deftest emacspire-audit-terraform-apply-applies-a-saved-plan ()
  (require 'emacspire-devops)
  (let ((default-directory (file-name-as-directory (emacspire-test-temp-dir)))
        (commands nil))
    (cl-letf (((symbol-function 'emacspire-lang-compile)
               (lambda (command)
                 (push command commands)
                 (generate-new-buffer " *audit terraform*")))
              ((symbol-function 'yes-or-no-p) (lambda (_prompt) t))
              ((symbol-function 'run-at-time)
               (lambda (_secs _repeat function &rest args) (apply function args))))
      (let ((emacspire-devops--steps nil)
            (emacspire-devops--plan-path nil))
        (emacspire-devops-terraform-apply)
        (emacspire-devops--on-finish (car (car emacspire-devops--steps)) "finished\n")))
    (setq commands (reverse commands))
    (should (= 2 (length commands)))
    (should (string-match-p "terraform plan -input=false -out=" (nth 0 commands)))
    (should (equal "terraform apply -input=false emacspire.tfplan" (nth 1 commands)))))

;;;; Trailing whitespace is content in diffs and Markdown, and nowhere else

(ert-deftest emacspire-audit-trim-keeps-whitespace-that-is-content ()
  (require 'emacspire-text)
  (with-temp-buffer
    (insert "--- a/x\n+++ b/x\n@@ -1,3 +1,3 @@\n a\n \n-b\n+c   \n")
    (setq buffer-file-name "/tmp/emacspire-audit/change.patch")
    (should-not (emacspire-text-trim-trailing-whitespace))
    (should (string-match-p "\n \n-b\n\\+c   \n" (buffer-string)))
    (setq buffer-file-name nil))
  (with-temp-buffer
    (insert "Line one  \nLine two\n")
    (setq buffer-file-name "/tmp/emacspire-audit/notes.md")
    (should-not (emacspire-text-trim-trailing-whitespace))
    (should (equal "Line one  \nLine two\n" (buffer-string)))
    (setq buffer-file-name nil)))

(ert-deftest emacspire-audit-trim-still-trims-code ()
  (require 'emacspire-text)
  (with-temp-buffer
    (insert "x = 1   \n")
    (setq buffer-file-name "/tmp/emacspire-audit/code.py")
    (should (emacspire-text-trim-trailing-whitespace))
    (should (equal "x = 1\n" (buffer-string)))
    (setq buffer-file-name nil)))

;;;; No declared command downloads and runs a package it does not have

(defun emacspire-audit-test--commands (plist)
  "Return the command templates in the language declaration PLIST."
  (let ((tests (plist-get plist :test)))
    (delq nil (list (plist-get plist :run)
                    (plist-get tests :file)
                    (plist-get tests :project)
                    (plist-get tests :point)))))

(ert-deftest emacspire-audit-no-declared-command-uses-npx ()
  "npx downloads and runs the latest npm package when none is installed locally."
  (require 'emacspire-web)
  (require 'emacspire-format)
  (dolist (entry emacspire-lang--table)
    (dolist (command (emacspire-audit-test--commands (cdr entry)))
      (should-not (string-match-p "\\_<npx\\_>" command))))
  (dolist (formatter emacspire-format-formatters)
    (should-not (member "npx" (cdr formatter)))))

;;;; The diagnostic report hides credentials and other users' folders

(ert-deftest emacspire-audit-redact-removes-url-passwords-and-other-users ()
  (require 'emacspire-diagnose)
  (let ((text (emacspire-diagnose--redact
               "git clone https://user:ghp_SECRET@github.com/x/y failed in /home/otheruser/proj")))
    (should-not (string-match-p "ghp_SECRET" text))
    (should-not (string-match-p "otheruser" text))
    (should (string-match-p "https://REDACTED@github.com/x/y" text))))

;;;; A user's own register is never overwritten; emacspire's own is updated on reload

(defun emacspire-audit-test--store (path)
  "Store PATH as the quick file init, and return the registers stored."
  (cl-letf (((symbol-function 'emacspire-config-children)
             (lambda (_prefix) (list (cons "init" path)))))
    (emacspire-registers-store-quick-files)))

(ert-deftest emacspire-audit-registers-leave-a-users-own-register-alone ()
  (require 'emacspire-registers)
  (let ((emacspire-registers--owned nil))
    (unwind-protect
        (progn
          (set-register ?i (cons 'file "/home/me/notes.org"))
          (emacspire-audit-test--store "/home/me/.emacs.d/init.el")
          (should (equal '(file . "/home/me/notes.org") (get-register ?i))))
      (set-register ?i nil))))

(ert-deftest emacspire-audit-registers-reload-updates-its-own-register ()
  (require 'emacspire-registers)
  (let ((emacspire-registers--owned nil))
    (unwind-protect
        (progn
          (emacspire-audit-test--store "/a/init.el")
          (emacspire-audit-test--store "/b/init.el")
          (should (equal '(file . "/b/init.el") (get-register ?i))))
      (set-register ?i nil))))

;;;; Language names in the config are checked, and must match the index

(ert-deftest emacspire-audit-unknown-language-names-are-reported ()
  (require 'emacspire-config)
  (let ((file (make-temp-file "emacspire-audit-" nil ".yml")))
    (unwind-protect
        (progn
          (with-temp-file file
            (insert "languages:\n  pyhton: false\nformatting:\n  pyhton: black\n  python: black\n"))
          (let ((problems (plist-get (emacspire-config-build file) :problems)))
            (should (cl-some (lambda (p) (string-match-p "languages\\.pyhton" p)) problems))
            (should (cl-some (lambda (p) (string-match-p "formatting\\.pyhton" p)) problems))
            (should-not (cl-some (lambda (p) (string-match-p "formatting\\.python" p)) problems))))
      (delete-file file))))

(ert-deftest emacspire-audit-language-names-match-the-language-index ()
  (require 'emacspire-lazy)
  (should (equal (sort (mapcar #'car emacspire-lazy-index) #'string<)
                 (sort (copy-sequence emacspire-config-language-names) #'string<))))

;;;; The shipped config names no placeholder identity

(ert-deftest emacspire-audit-shipped-config-has-no-placeholder-identity ()
  (with-temp-buffer
    (insert-file-contents (expand-file-name "config.yml" emacspire-test-root))
    (should-not (re-search-forward "Your Name\\|you@company\\|you@personal" nil t))))

(provide 'emacspire-audit-test)
;;; emacspire-audit-test.el ends here
