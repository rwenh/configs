;;; emacspire-rules-test.el --- Project rules the code must keep -*- lexical-binding: t; -*-

;;; Commentary:

;; Rules that can be checked mechanically are checked on every run here, so a
;; change that breaks one fails the gate rather than waiting for a review.

;;; Code:

(require 'emacspire-test-helper)
(require 'cl-lib)

(defconst emacspire-rules-test--triggers
  '(:demand :hook :commands :bind :bind-keymap :after)
  "Keywords that tell use-package how a package is started.")

(defvar emacspire-rules-test--missing nil
  "The use-package forms found without a trigger, as FILE:PACKAGE strings.")

(defun emacspire-rules-test--scan (form file)
  "Record in `emacspire-rules-test--missing' the use-package forms inside FORM."
  (when (consp form)
    (when (and (eq (car form) 'use-package)
               (cadr form)
               (not (cl-some (lambda (key) (memq key (cddr form)))
                             emacspire-rules-test--triggers)))
      (push (format "%s:%s" (file-name-nondirectory file) (cadr form))
            emacspire-rules-test--missing))
    (let ((tail form))
      (while (consp tail)
        (emacspire-rules-test--scan (car tail) file)
        (setq tail (cdr tail))))))

(ert-deftest emacspire-rules-every-use-package-names-how-it-starts ()
  (let ((emacspire-rules-test--missing nil))
    (dolist (file (directory-files-recursively
                   (expand-file-name "lisp" emacspire-test-root) "\\.el\\'"))
      (with-temp-buffer
        (insert-file-contents file)
        (goto-char (point-min))
        (condition-case nil
            (while t
              (emacspire-rules-test--scan (read (current-buffer)) file))
          (end-of-file nil))))
    (should-not emacspire-rules-test--missing)))

(provide 'emacspire-rules-test)
;;; emacspire-rules-test.el ends here
