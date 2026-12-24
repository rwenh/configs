;;; emacspire-git.el --- Git: Magit, gutter, time machine, links -*- lexical-binding: t; -*-

;;; Commentary:

;; Magit loads on demand, through its commands, rather than on every start.  The
;; gutter (diff-hl) turns on per buffer.  When git.enable is off, nothing here
;; installs or loads.

;;; Code:

(require 'emacspire-config)

(defvar git-commit-fill-column)
(defvar git-commit-summary-max-length)

(defun emacspire-git-enabled-p ()
  "Return non-nil when Git integration is enabled."
  (emacspire-config-get "git.enable" t))

(when (emacspire-git-enabled-p)
  (use-package magit
    :commands (magit-status magit-log-current magit-file-dispatch magit-blame-addition)
    :init
    (setq magit-display-buffer-function 'magit-display-buffer-same-window-except-diff-v1))

  (with-eval-after-load 'git-commit
    (setq git-commit-fill-column (emacspire-config-get "git.fill-column" 72)
          git-commit-summary-max-length (emacspire-config-get "git.summary-max-length" 50)))

  (use-package diff-hl
    :if (emacspire-config-get "git.gutter" t)
    :hook ((prog-mode text-mode) . diff-hl-mode)
    :config
    (add-hook 'magit-post-refresh-hook #'diff-hl-magit-post-refresh))

  (use-package git-timemachine :commands git-timemachine)
  (use-package git-link :commands (git-link git-link-commit git-link-homepage))
  (use-package magit-todos
    :after magit
    :config
    (magit-todos-mode 1)))

;;;; Commit identity for the active environment

(defvar emacspire-git--exported nil
  "Alist of (VARIABLE . ORIGINAL) for the identity variables this module set.
ORIGINAL is the value the variable had before, or nil when it was unset.")

(defun emacspire-git--export (variable value)
  "Set the environment VARIABLE to VALUE.
When VALUE is nil, give back the value VARIABLE had before this module set it,
so a variable the environment already held is never removed."
  (let ((entry (assoc variable emacspire-git--exported)))
    (cond
     (value
      (unless entry
        (push (cons variable (getenv variable)) emacspire-git--exported))
      (setenv variable value))
     (entry
      (setenv variable (cdr entry))
      (setq emacspire-git--exported
            (assoc-delete-all variable emacspire-git--exported))))))

(defun emacspire-git-apply-identity ()
  "Export the commit author and committer named for this environment.
They come from environments.<name>.git-user-name and git-user-email, and only
while Git is enabled.  A value left as ~ exports nothing, so Git's own
configuration applies.  Removing a value and reloading gives back what the
variable held before.  The variables are global for the Emacs process, so they
affect any git run from Emacs."
  (let* ((enabled (emacspire-git-enabled-p))
         (name (and enabled
                    (emacspire-config-env-get "git-user-name" 'string nil)))
         (email (and enabled
                     (emacspire-config-env-get "git-user-email" 'string nil))))
    (dolist (variable '("GIT_AUTHOR_NAME" "GIT_COMMITTER_NAME"))
      (emacspire-git--export variable name))
    (dolist (variable '("GIT_AUTHOR_EMAIL" "GIT_COMMITTER_EMAIL"))
      (emacspire-git--export variable email))))

(when (emacspire-git-enabled-p)
  (emacspire-guard "git-identity" (emacspire-git-apply-identity)))
(add-hook 'emacspire-config-reload-hook #'emacspire-git-apply-identity)

(provide 'emacspire-git)
;;; emacspire-git.el ends here
