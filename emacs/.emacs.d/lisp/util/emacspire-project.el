;;; emacspire-project.el --- The one definition of a project root -*- lexical-binding: t; -*-

;;; Commentary:

;; Every module asks this file where a project starts.  That is the only place
;; the question is answered, so a fix here reaches every caller.  project.el is
;; built into Emacs and is preferred.  Projectile is consulted only when it is
;; already loaded.  Neither path signals or prompts.

;;; Code:

(require 'cl-lib)

(declare-function project-current "project")
(declare-function project-root "project")
(declare-function projectile-project-root "projectile")

(defun emacspire-project-root (&optional dir)
  "Return the root of the project containing DIR, or nil.
DIR defaults to `default-directory'.  The result ends in a slash."
  (let* ((dir (expand-file-name (or dir default-directory)))
         (project (condition-case nil
                      (project-current nil dir)
                    (error nil))))
    (cond
     (project (project-root project))
     ((and (featurep 'projectile) (fboundp 'projectile-project-root))
      (condition-case nil
          (projectile-project-root dir)
        (error nil)))
     (t nil))))

(defun emacspire-project-name (&optional dir)
  "Return the name of the project containing DIR, or nil."
  (let ((root (emacspire-project-root dir)))
    (and root (file-name-nondirectory (directory-file-name root)))))

(provide 'emacspire-project)
;;; emacspire-project.el ends here
