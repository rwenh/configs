;;; emacspire-lang-core.el --- The language table and its queries, for tools -*-
;;; lexical-binding: t; -*-

;;; Commentary:

;; Tools ask which language the current buffer is in, expand a command template
;; for it, and run the command.  This file holds the table of declared languages
;; and their status, and the queries and command builders that read them.  It
;; needs no package, so it sits below the tools layer.  The registry in
;; emacspire/languages/ declares languages into this table and installs their packages.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'emacspire-project)

(defvar emacspire-lang--table nil
  "Alist of (NAME . PLIST) for every declared language, in declaration order.")

(defvar emacspire-lang--status nil
  "Alist of (NAME . STATUS).  STATUS is `active', `disabled' or
  `needs-packages'.")

(defun emacspire-lang-spec-for-mode ()
  "Return the declaration of the active language for the current major mode,
  or nil."
  (cl-loop for (name . plist) in emacspire-lang--table
           when (and (eq (cdr (assoc name emacspire-lang--status)) 'active)
                     (apply #'derived-mode-p (plist-get plist :modes)))
           return plist))

(defun emacspire-lang-expand (template file &optional function)
  "Expand the command TEMPLATE for FILE and FUNCTION, quoting every value.
%f is the file name, %b the file name without its extension, and %s FUNCTION."
  (format-spec template
               `((?f . ,(shell-quote-argument (or file "")))
                 (?b . ,(shell-quote-argument
                         (if file (file-name-sans-extension
                                   (file-name-nondirectory file))
                           "")))
                 (?s . ,(shell-quote-argument (or function ""))))
               t))

(defun emacspire-lang-missing-tool (command)
  "Return the program COMMAND starts with, if it is not installed.  Otherwise
  nil."
  (let ((program (car (split-string-and-unquote command))))
    (and program
         (not (string-prefix-p "." program))
         (not (string-prefix-p "/" program))
         (not (executable-find program))
         program)))

(defun emacspire-lang-compile (command)
  "Run COMMAND in a compilation buffer, from the project root."
  (let ((missing (emacspire-lang-missing-tool command)))
    (when missing
      (user-error "%s is not installed" missing)))
  (let ((default-directory (or (emacspire-project-root) default-directory)))
    (compile command)))

(provide 'emacspire-lang-core)
;;; emacspire-lang-core.el ends here
