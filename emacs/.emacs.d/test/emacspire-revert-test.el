;;; emacspire-revert-test.el --- Auto-revert follows Git work trees -*- lexical-binding: t; -*-

;;; Code:

(require 'emacspire-test-helper)
(require 'emacspire-config)
(require 'emacspire-editing)
(require 'autorevert)

(defun emacspire-revert-test--files ()
  "Return (INSIDE . OUTSIDE): a file in a Git work tree, and one outside it."
  (let* ((root (file-name-as-directory (emacspire-test-temp-dir)))
         (repo (file-name-as-directory (expand-file-name "repo" root)))
         (inside (expand-file-name "tracked.txt" repo))
         (outside (expand-file-name "plain.txt" root)))
    (make-directory (expand-file-name ".git" repo) t)
    (write-region "text\n" nil inside)
    (write-region "text\n" nil outside)
    (cons inside outside)))

(defun emacspire-revert-test--auto-revert-p (file &optional config-text)
  "Return non-nil when visiting FILE turns auto-revert on, under CONFIG-TEXT."
  (let ((emacspire-config--current
         (when config-text
           (let ((cfg (emacspire-test-write-file config-text)))
             (unwind-protect (emacspire-config-build cfg)
               (delete-file cfg))))))
    (with-current-buffer (find-file-noselect file)
      (prog1 (and auto-revert-mode t)
        (kill-buffer)))))

(ert-deftest emacspire-revert-a-file-in-a-git-work-tree-is-refreshed ()
  (should (emacspire-revert-test--auto-revert-p (car (emacspire-revert-test--files)))))

(ert-deftest emacspire-revert-a-file-outside-git-is-left-alone ()
  (should-not (emacspire-revert-test--auto-revert-p (cdr (emacspire-revert-test--files)))))

(ert-deftest emacspire-revert-the-git-setting-turns-it-off ()
  (should-not (emacspire-revert-test--auto-revert-p
               (car (emacspire-revert-test--files))
               "git:\n  auto-revert: false\n")))

(provide 'emacspire-revert-test)
;;; emacspire-revert-test.el ends here
