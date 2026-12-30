;;; emacspire-lock-test.el --- The on-demand packages in the lock -*- lexical-binding: t; -*-

;;; Commentary:

;; `emacspire lock' installs what the boot does not: the packages that tools install
;; on first use.  These tests keep that list in step with the sources, and check
;; that a failed install is reported rather than raised.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'emacspire-test-helper)
(require 'emacspire-bootstrap)

(defconst emacspire-lock-test--boot-packages '(use-package ef-themes)
  "Packages the boot installs, so they are not on the on-demand list.")

(defun emacspire-lock-test--named-by-sources ()
  "Return the packages named in (straight-use-package 'NAME) under emacspire/."
  (let (names)
    (dolist (file (directory-files-recursively
                   (expand-file-name "emacspire" emacspire-test-root) "\\.el\\'"))
      (with-temp-buffer
        (insert-file-contents file)
        (goto-char (point-min))
        ;; Two ways a tool installs a package by name: a direct
        ;; `straight-use-package' call, and the devops helper that wraps it.
        (while (re-search-forward "(\\(?:straight-use-package\\|emacspire-devops--ensure\\) '\\([^ ()\n]+\\))" nil t)
          (push (intern (match-string 1)) names))))
    (delete-dups names)))

(ert-deftest emacspire-lock-on-demand-list-covers-every-tool-install ()
  (let ((missing
         (cl-remove-if (lambda (package)
                         (or (memq package emacspire-lock-test--boot-packages)
                             (memq package emacspire-bootstrap-on-demand-packages)))
                       (emacspire-lock-test--named-by-sources))))
    (should-not missing)))

(ert-deftest emacspire-lock-install-on-demand-reports-every-failure ()
  (cl-letf (((symbol-function 'straight-use-package)
             (lambda (package)
               (when (memq package '(dap-mode restclient))
                 (error "clone failed")))))
    (should (equal (cl-letf (((symbol-function 'message) #'ignore))
                     (emacspire-bootstrap-install-on-demand))
                   '(dap-mode restclient)))))

(ert-deftest emacspire-lock-install-on-demand-returns-nil-when-all-install ()
  (cl-letf (((symbol-function 'straight-use-package) (lambda (_package) t)))
    (should-not (emacspire-bootstrap-install-on-demand))))
