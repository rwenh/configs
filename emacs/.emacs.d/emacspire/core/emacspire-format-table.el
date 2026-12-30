;;; emacspire-format-table.el --- Which formatter runs for which language -*- lexical-binding: t; -*-

;;; Commentary:

;; The formatter table, kept apart from emacspire-format.el.  The doctor reads it
;; to check the formatters a configuration names, and it must not load apheleia to
;; do so.  Everything here is data or a pure function: nothing installs or runs
;; a formatter.

;;; Code:

(defconst emacspire-format-language-modes
  '(("python" python-mode python-ts-mode)
    ("javascript" js-mode js-ts-mode js2-mode)
    ("typescript" typescript-mode typescript-ts-mode)
    ("html" html-mode mhtml-mode)
    ("css" css-mode css-ts-mode)
    ("rust" rust-mode rust-ts-mode)
    ("go" go-mode go-ts-mode)
    ("c" c-mode c-ts-mode c++-mode c++-ts-mode)
    ("shell" sh-mode bash-ts-mode)
    ("lua" lua-mode))
  "Language name, as written in config.yml, and the major modes it covers.
Entries are (LANGUAGE MODE...).")

(defconst emacspire-format-formatters
  '(("black" . ("black" "-q" "-"))
    ("ruff" . ("ruff" "format" "--stdin-filename" filepath "-"))
    ("prettier" . ("prettier" "--stdin-filepath" filepath))
    ("rustfmt" . ("rustfmt" "--edition" "2021"))
    ("gofmt" . ("gofmt"))
    ("clang-format" . ("clang-format" "-assume-filename" filepath))
    ("shfmt" . ("shfmt"))
    ("stylua" . ("stylua" "-")))
  "Formatter name, as written in config.yml, and the command apheleia runs.
Entries are (NAME . COMMAND).")

(defun emacspire-format-plan (children)
  "Return (MODE . FORMATTER-NAME) pairs for the formatting CHILDREN.
CHILDREN comes from `emacspire-config-children'.  Settings that are not
language names (on-save, show-errors) are skipped, and so are unknown
formatters."
  (let (plan)
    (dolist (child children)
      (let ((modes (cdr (assoc (car child) emacspire-format-language-modes)))
            (formatter (cdr child)))
        (when (and (stringp formatter)
                   (assoc formatter emacspire-format-formatters))
          (dolist (mode modes)
            (push (cons mode formatter) plan)))))
    (nreverse plan)))

(defun emacspire-format-configured (children)
  "Return (LANGUAGE . FORMATTER-NAME) pairs for the formatting CHILDREN.
Settings that are not language names (on-save, show-errors) are skipped, and so
are formatters that the table does not know."
  (let (pairs)
    (dolist (child children)
      (let ((formatter (cdr child)))
        (when (and (assoc (car child) emacspire-format-language-modes)
                   (stringp formatter)
                   (assoc formatter emacspire-format-formatters))
          (push (cons (car child) formatter) pairs))))
    (nreverse pairs)))

(defun emacspire-format-program (formatter)
  "Return the program that FORMATTER runs, or nil when the table does not know it."
  (car (cdr (assoc formatter emacspire-format-formatters))))

(provide 'emacspire-format-table)
;;; emacspire-format-table.el ends here
