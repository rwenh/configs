;;; compile-stubs.el --- Compile use-package bodies without installing packages -*- lexical-binding: t; -*-

;;; Commentary:
;; Used by scripts/check.sh when it byte-compiles modules that use packages.
;; `use-package' expands to its :init and :config forms, so they are compiled
;; and checked, but nothing is installed or loaded.  Warnings about symbols
;; that only packages define are suppressed by check.sh, because they cannot
;; be resolved without the packages.  The real boot is tested with packages
;; installed in CI.

;;; Code:

(defmacro use-package (_name &rest args)
  "Expand to the :init and :config forms of ARGS, so they are compiled."
  (declare (indent 1))
  (let (forms mode)
    (while args
      (let ((keyword (pop args)))
        (cond ((memq keyword '(:init :config)) (setq mode t))
              ((keywordp keyword) (setq mode nil) (pop args))
              (mode (push keyword forms)))))
    `(progn ,@(nreverse forms))))

(defmacro defhydra (&rest _args)
  "Ignored while compiling: hydra heads are data, not calls."
  nil)

(provide 'compile-stubs)
;;; compile-stubs.el ends here
