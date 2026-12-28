;;; language-check.el --- Start one language server for real and check it -*- lexical-binding: t; -*-

;;; Commentary:

;; Used by scripts/language-check.sh, run in batch Emacs after the configuration has
;; loaded.  It opens a sample file in a project, checks that the language server
;; attaches, saves a changed buffer, and checks that the formatter rewrote the file.
;; Eglot connects on the first command, so the check runs that command itself.

;;; Code:

(require 'emacspire-lsp)

(defun language-check--wait (seconds predicate)
  "Wait up to SECONDS for PREDICATE to return non-nil; return its last value."
  (let ((deadline (+ (float-time) seconds)) value)
    (while (and (< (float-time) deadline)
                (not (setq value (funcall predicate))))
      (accept-process-output nil 0.5))
    value))

;; Batch Emacs does not run apheleia's after-save formatting, so the check calls the
;; same formatter that format-on-save calls, then saves, as format-on-save does.  The
;; after-save path itself was checked in an interactive session.
(require 'apheleia nil t)
(require 'apheleia-formatters nil t)

(defun language-check-run (name file want)
  "Check language NAME on FILE: the server attaches, and the formatter rewrites it.
WANT is a string the formatted file must contain.  Exit Emacs with 0 on success."
  (let (attached ran written)
    (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) nil)))
      (with-current-buffer (find-file-noselect file)
        (run-hooks 'find-file-hook)
        (emacspire-lsp--start)
        (run-hooks 'post-command-hook)
        (setq attached (language-check--wait
                        120 (lambda () (bound-and-true-p eglot--managed-mode))))
        (apheleia-format-buffer (apheleia--get-formatters))
        (setq ran (language-check--wait
                   60 (lambda () (string-match-p (regexp-quote want) (buffer-string)))))
        (save-buffer)
        (setq written
              (language-check--wait
               10 (lambda ()
                    (with-temp-buffer
                      (insert-file-contents file)
                      (search-forward want nil t)))))))
    (message "LANGUAGE-CHECK %s: server-attached=%s formatter-ran=%s saved=%s"
             name (and attached t) (and ran t) (and written t))
    (kill-emacs (if (and attached ran written) 0 1))))

(provide 'language-check)
;;; language-check.el ends here
