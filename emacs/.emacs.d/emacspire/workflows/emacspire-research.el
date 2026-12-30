;;; emacspire-research.el --- Finding things: project search and linked notes -*- lexical-binding: t; -*-

;;; Commentary:

;; Two ways to find things.  Project search uses consult-ripgrep when consult is
;; installed, and ripgrep directly otherwise.  `occur' lists web addresses, long
;; lines and TODO markers in a buffer.  Notes are org-roam notes in a roam folder
;; inside the active Org root, installed the first time a note command runs.
;; This file was the search and notes modules, merged.
;;
;; It loads at startup on purpose: it registers the notes health check, which has
;; to appear in the first health report, not only after a note command runs.

;;; Code:

(require 'cl-lib)
(require 'emacspire-config)
(require 'emacspire-project)
(require 'emacspire-org)
(require 'emacspire-health)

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

(defvar emacspire-packages-ready)
(defvar org-roam-directory)
(declare-function straight-use-package "straight")
(declare-function org-roam-node-find "org-roam")
(declare-function org-roam-node-insert "org-roam")
(declare-function org-roam-buffer-toggle "org-roam")
(declare-function org-roam-db-autosync-mode "org-roam")

(defvar emacspire-notes--ready nil
  "Non-nil once org-roam is installed, loaded and set up in this session.")

(defun emacspire-notes-directory ()
  "Return the notes folder: roam/ inside the active Org root."
  (file-name-as-directory
   (expand-file-name "roam" (emacspire-org-directory))))

(defun emacspire-notes--ensure ()
  "Install and set up org-roam, the first time a note command runs."
  (unless emacspire-notes--ready
    (unless (and (boundp 'emacspire-packages-ready) emacspire-packages-ready)
      (user-error "Packages are not ready: see M-x emacspire-health-show"))
    (unless (executable-find "sqlite3")
      (user-error "Notes need the sqlite3 program"))
    (straight-use-package 'org-roam)
    (require 'org-roam)
    (setq org-roam-directory (emacspire-notes-directory))
    (make-directory org-roam-directory t)
    (org-roam-db-autosync-mode 1)
    (setq emacspire-notes--ready t)))

(defun emacspire-notes-find ()
  "Find a note by title, or create one."
  (interactive)
  (emacspire-notes--ensure)
  (org-roam-node-find))

(defun emacspire-notes-insert ()
  "Insert a link to a note, creating the note if needed."
  (interactive)
  (emacspire-notes--ensure)
  (org-roam-node-insert))

(defun emacspire-notes-toggle-backlinks ()
  "Show or hide the backlinks of the current note."
  (interactive)
  (emacspire-notes--ensure)
  (org-roam-buffer-toggle))

(emacspire-health-register
 "notes"
 (lambda ()
   (if (executable-find "sqlite3")
       (cons 'ok "sqlite3 is installed (notes are available)")
     (cons 'warn "sqlite3 is not installed; notes need it"))))

(provide 'emacspire-research)
;;; emacspire-research.el ends here
