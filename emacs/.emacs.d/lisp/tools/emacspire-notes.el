;;; emacspire-notes.el --- Linked notes with org-roam, installed on first use -*- lexical-binding: t; -*-

;;; Commentary:

;; Notes live in a roam folder inside the active Org root, so each environment
;; keeps its own.  org-roam needs the sqlite3 program, and it is installed the
;; first time a note command runs, not at startup.

;;; Code:

(require 'emacspire-config)
(require 'emacspire-org)
(require 'emacspire-health)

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

(provide 'emacspire-notes)
;;; emacspire-notes.el ends here
