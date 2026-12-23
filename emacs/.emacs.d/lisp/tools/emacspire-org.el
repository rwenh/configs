;;; emacspire-org.el --- Org: directories, agenda and capture -*- lexical-binding: t; -*-

;;; Commentary:

;; Org ships with Emacs, so this module needs no package.  It never loads Org
;; and never creates a directory at startup.  The settings are applied the
;; first time Org itself loads, through `with-eval-after-load'.
;;
;; This module fixes a defect in the previous configuration, where the
;; organisation directory came back from the YAML parser as a symbol and made
;; the whole Org stack fail to load on work and home machines.  Paths are now
;; typed at the config boundary, so they arrive here as strings.

;;; Code:

(require 'cl-lib)
(require 'emacspire-config)

;; The entry points are declared now and loaded on first use.  Emacs already
;; autoloads `org-agenda' and `org-capture'; `org-store-link' lives in ol.el and
;; needs its own autoload, so its key can be bound without loading Org.
(autoload 'org-store-link "ol" "Store a link to the current location." t)

(defvar org-directory)
(defvar org-default-notes-file)
(defvar org-agenda-files)
(defvar org-agenda-custom-commands)
(defvar org-capture-templates)
(defvar org-startup-indented)
(defvar org-hide-emphasis-markers)
(defvar org-hide-leading-stars)
(defvar org-ellipsis)
(defvar org-log-done)
(defvar org-return-follows-link)
(defvar org-src-fontify-natively)
(defvar org-confirm-babel-evaluate)

(defun emacspire-org-directory ()
  "Return the Org root for the active environment, as an absolute path.
`environments.<name>.org-directory' wins over the general `org.directory'."
  (or (emacspire-config-env-get "org-directory" 'path nil)
      (emacspire-config-get "org.directory" (expand-file-name "~/org"))))

(defun emacspire-org-agenda-files ()
  "Return the agenda files for the active environment.
Explicit environment files come first, then `org.agenda-files', then every
.org file in the Org root."
  (or (emacspire-config-env-get "org-agenda-files" 'paths nil)
      (emacspire-config-get "org.agenda-files" nil)
      (let ((dir (emacspire-org-directory)))
        (and (file-directory-p dir)
             (directory-files dir t "\\.org\\'" t)))))

(defun emacspire-org-capture-templates ()
  "Return the capture templates, anchored in the Org root's inbox."
  (let ((inbox (expand-file-name "inbox.org" (emacspire-org-directory))))
    `(("t" "Task" entry (file+headline ,inbox "Tasks")
       "* TODO %?\n  %U\n  %a")
      ("n" "Note" entry (file+headline ,inbox "Notes")
       "* %? :note:\n  %U")
      ("m" "Meeting" entry (file+headline ,inbox "Meetings")
       "* %? :meeting:\n  %U\n** Attendees\n** Notes\n** Actions")
      ("b" "Bug" entry (file+headline ,inbox "Bugs")
       "* BUG %? :bug:\n  %U\n  %a"))))

(defun emacspire-org-agenda-commands ()
  "Return the custom agenda views."
  '(("d" "Today and deadlines" agenda "" ((org-agenda-span 1)))
    ("n" "Next actions" todo "NEXT")
    ("w" "Waiting for" todo "WAITING")))

(defun emacspire-org-confirm-babel-p (_language _body)
  "Always ask before running Babel code, wherever the file lives.
This is Org's own default.  The earlier version skipped the question for
files under the home directory, where downloads and clones usually sit,
so their code ran without asking."
  t)

(defun emacspire-org-configure ()
  "Apply the emacspire Org settings.  Safe to call more than once."
  (let* ((dir (emacspire-org-directory))
         (inbox (expand-file-name "inbox.org" dir)))
    (unless (file-directory-p dir)
      (make-directory dir t))
    (setq org-directory dir
          org-default-notes-file inbox
          org-agenda-files (emacspire-org-agenda-files)
          org-agenda-custom-commands (emacspire-org-agenda-commands)
          org-capture-templates (emacspire-org-capture-templates)
          org-startup-indented t
          org-hide-emphasis-markers t
          org-hide-leading-stars t
          org-ellipsis " ▾"
          org-log-done 'time
          org-return-follows-link t
          org-src-fontify-natively t
          org-confirm-babel-evaluate #'emacspire-org-confirm-babel-p)))

(defun emacspire-org--on-reload ()
  "Re-apply Org settings after a config reload, if Org is already loaded."
  (when (featurep 'org)
    (emacspire-org-configure)))

(with-eval-after-load 'org
  (emacspire-org-configure))

(add-hook 'emacspire-config-reload-hook #'emacspire-org--on-reload)

(provide 'emacspire-org)
;;; emacspire-org.el ends here
