;;; emacspire-files-test.el --- Tests for files and state folders -*- lexical-binding: t; -*-

;;; Code:

(require 'emacspire-test-helper)
(require 'emacspire-files)

(ert-deftest emacspire-files-keep-backups-and-recent-files-inside-var ()
  (require 'emacspire-files)
  (should (string-prefix-p (expand-file-name emacspire-var-directory)
                           (expand-file-name (cdr (car backup-directory-alist)))))
  (should (string-prefix-p (expand-file-name emacspire-var-directory)
                           (expand-file-name recentf-save-file))))

(provide 'emacspire-files-test-test)
;;; emacspire-files-test.el ends here
