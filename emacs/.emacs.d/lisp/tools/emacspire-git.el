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
    (setq magit-display-buffer-function #'magit-display-buffer-same-window-except-diff-v1))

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

(provide 'emacspire-git)
;;; emacspire-git.el ends here
