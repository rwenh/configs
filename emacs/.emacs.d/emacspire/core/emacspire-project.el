;;; emacspire-project.el --- The one definition of a project root -*- lexical-binding: t; -*-

;;; Commentary:

;; Every module asks this file where a project starts.  That is the only place
;; the question is answered, so a fix here reaches every caller.  project.el is
;; built into Emacs and is preferred.  Projectile is consulted only when it is
;; already loaded.  Neither path signals or prompts.  With project.enable off,
;; emacspire's own project awareness is off, and callers use the current folder.
;; `emacspire-project-open' lists the git repositories under
;; project.search-paths, skipping project.ignored-directories, and opens one.

;;; Code:

(require 'cl-lib)
(require 'emacspire-config)

(require 'emacspire-kernel)

(declare-function project-current "project")
(declare-function project-root "project")
(declare-function project-switch-project "project")
(declare-function projectile-project-root "projectile")

(defun emacspire-project--attempt (what thunk)
  "Call THUNK and return its value.
A failure is recorded under WHAT and gives nil, so a broken lookup is reported
rather than hidden."
  (condition-case err
      (funcall thunk)
    (error
     (emacspire--record-runtime-error what (error-message-string err))
     nil)))

(defun emacspire-project-root (&optional dir)
  "Return the root of the project containing DIR, or nil.
DIR defaults to `default-directory'.  The result ends in a slash.  Return nil
when project.enable is off."
  (when (emacspire-config-get "project.enable" t)
    (let* ((dir (expand-file-name (or dir default-directory)))
           (project (emacspire-project--attempt
                     "project" (lambda () (project-current nil dir)))))
      (cond
       (project (project-root project))
       ((and (featurep 'projectile) (fboundp 'projectile-project-root))
        (emacspire-project--attempt
         "projectile" (lambda () (projectile-project-root dir))))
       (t nil)))))

(defun emacspire-project-name (&optional dir)
  "Return the name of the project containing DIR, or nil."
  (let ((root (emacspire-project-root dir)))
    (and root (file-name-nondirectory (directory-file-name root)))))

(defun emacspire-project--repositories-under (dir depth ignored)
  "Return the git repositories under DIR, looking DEPTH folders down.
Folders named in IGNORED are skipped.  The inside of a repository is not
searched."
  (when (and (> depth 0) (file-directory-p dir))
    (apply #'append
           (mapcar
            (lambda (name)
              (let ((path (file-name-as-directory (expand-file-name name dir))))
                (cond ((member name ignored) nil)
                      ((not (file-directory-p path)) nil)
                      ((file-exists-p (expand-file-name ".git" path)) (list path))
                      (t (emacspire-project--repositories-under
                          path (1- depth) ignored)))))
            (directory-files dir nil "\\`[^.]" t)))))

(defun emacspire-project-candidates ()
  "Return the git repositories under project.search-paths.
The list is sorted and has no duplicates."
  (let ((ignored (emacspire-config-get "project.ignored-directories" nil))
        (found nil))
    (dolist (path (emacspire-config-get "project.search-paths" nil))
      (setq found (append found
                          (emacspire-project--repositories-under path 2 ignored))))
    (sort (delete-dups found) #'string<)))

(defun emacspire-project-open ()
  "Choose a git project from project.search-paths, and switch to it."
  (interactive)
  (let ((candidates (emacspire-project-candidates)))
    (unless candidates
      (user-error "No git projects found under project.search-paths"))
    (project-switch-project (completing-read "Open project: " candidates nil t))))

(provide 'emacspire-project)
;;; emacspire-project.el ends here
