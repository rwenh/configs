;;; emacspire-search.el --- Occur, project search and isearch helpers -*- lexical-binding: t; -*-

;;; Commentary:

;; Search helpers ported from the previous ide-search library.  Project search
;; uses ripgrep through an argument list, and quotes any text that reaches a
;; shell, so a symbol with odd characters cannot change the command.

;;; Code:

(require 'cl-lib)
(require 'emacspire-config)
(require 'emacspire-project)

(defvar isearch-other-end)
(declare-function consult-ripgrep "consult")

(defconst emacspire-search-url-regexp
  "https?://[^ \t\n\"'<>]+"
  "Regexp that matches a web address.")

(defconst emacspire-search-todo-regexp
  "\\<\\(TODO\\|FIXME\\|HACK\\|XXX\\|NOTE\\)\\>"
  "Regexp that matches a conventional comment marker.")

(defun emacspire-search-rg-arguments (pattern)
  "Return the ripgrep arguments that search for PATTERN, with no shell involved."
  (list "--line-number" "--no-heading" "--color=never" "--" pattern))

(defun emacspire-search-occur-urls ()
  "List every web address in this buffer with `occur'."
  (interactive)
  (occur emacspire-search-url-regexp))

(defun emacspire-search-occur-long-lines (&optional length)
  "List lines longer than LENGTH characters.  Default: search.long-line-length."
  (interactive)
  (occur (format ".\\{%d,\\}"
                 (or length (emacspire-config-get "search.long-line-length" 100)))))

(defun emacspire-search-occur-todos ()
  "List conventional comment markers (TODO, FIXME, and so on) in this buffer."
  (interactive)
  (occur emacspire-search-todo-regexp))

(defun emacspire-search-project-grep (symbol)
  "Search the project for SYMBOL, using consult-ripgrep, else ripgrep directly."
  (interactive (list (or (thing-at-point 'symbol t)
                         (read-string "Search the project for: "))))
  (let ((root (or (emacspire-project-root) default-directory)))
    (cond
     ((fboundp 'consult-ripgrep) (consult-ripgrep root symbol))
     ((executable-find "rg")
      (let ((default-directory root))
        (compilation-start
         (mapconcat #'shell-quote-argument
                    (cons "rg" (emacspire-search-rg-arguments symbol))
                    " ")
         'grep-mode)))
     (t (user-error "Install ripgrep (rg), or the consult package")))))

(defun emacspire-search-isearch-other-end ()
  "Finish the search at the opposite end of the current match."
  (interactive)
  (let ((other isearch-other-end))
    (isearch-exit)
    (when other (goto-char other))))

(provide 'emacspire-search)
;;; emacspire-search.el ends here
