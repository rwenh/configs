;;; emacspire-workspace.el --- Perspective workspaces, one per project -*- lexical-binding: t; -*-

;;; Commentary:

;; Workspaces keep buffers and layouts apart.  The defaults come from
;; workspace.defaults, the state is saved to workspace.state-file on exit and
;; restored at the next start, and switching project can switch workspace
;; too (workspace.auto-switch).  The workspace prefix is C-c w.

;;; Code:

(require 'cl-lib)
(require 'emacspire-config)
(require 'emacspire-project)

(defvar persp-state-default-file)

(defun emacspire-workspace-defaults ()
  "Return the workspace names to create at startup, from workspace.defaults."
  (emacspire-config-get "workspace.defaults" '("main")))

(defun emacspire-workspace--after-project-switch (&rest _args)
  "Switch to the workspace named after the project just opened, when enabled."
  (let ((name (emacspire-project-name)))
    (when (and name (emacspire-config-get "workspace.auto-switch" t)
               (fboundp 'persp-switch))
      (persp-switch name))))

(defun emacspire-workspace--save ()
  "Save the workspaces on exit, when workspace.save-on-exit is on."
  (when (and (emacspire-config-get "workspace.save-on-exit" t)
             (fboundp 'persp-state-save))
    (emacspire-guard "workspace" (persp-state-save))))

(defun emacspire-workspace--start ()
  "Restore the saved workspaces, or create the defaults.
Restoring can fail (for example when saved window markers no longer resolve).
The state that would not load is set aside as a .broken file, perspective is
restarted, and the defaults are created, so one bad state file cannot stop the
workspace module.  A missing state-file setting means no saved state, not an
error.  Each failure is recorded in the runtime error list."
  (let* ((file (and (bound-and-true-p persp-state-default-file)
                    persp-state-default-file))
         (restored (and file (file-exists-p file)
                        (emacspire-guard "workspace-restore"
                          (persp-state-load file)
                          t))))
    (unless restored
      (when (and file (file-exists-p file))
        (rename-file file (concat file ".broken") t)
        (emacspire-guard "workspace-reset"
          (persp-mode -1)
          (persp-mode 1)))
      (dolist (name (reverse (emacspire-workspace-defaults)))
        (emacspire-guard "workspace-defaults" (persp-switch name))))))

(defun emacspire-workspace--apply ()
  "Set the workspace state file and the project-switch hook from config.yml.
Runs at load and on reload.  Turning the workspaces on or off as a whole is
decided at startup and needs a restart."
  (setq persp-state-default-file
        (emacspire-config-get "workspace.state-file"
                              (expand-file-name "var/persp-state" user-emacs-directory)))
  (if (emacspire-config-get "workspace.enable" t)
      (advice-add 'project-switch-project :after #'emacspire-workspace--after-project-switch)
    (advice-remove 'project-switch-project #'emacspire-workspace--after-project-switch)))

(add-hook 'emacspire-config-reload-hook #'emacspire-workspace--apply)
(emacspire-config-watch-for-restart "workspace.enable")

(use-package perspective
  :if (emacspire-config-get "workspace.enable" t)
  :demand t
  :init
  ;; emacspire binds the workspace keys itself, in the key registry (C-c w), so
  ;; perspective's own prefix map is not needed.  Without this flag, perspective
  ;; warns on every start under Emacs 28 and later.
  (setq persp-suppress-no-prefix-key-warning t)
  (emacspire-workspace--apply)
  :config
  (persp-mode 1)
  (emacspire-workspace--start)
  (add-hook 'kill-emacs-hook #'emacspire-workspace--save))

(emacspire-workspace--apply)

(provide 'emacspire-workspace)
;;; emacspire-workspace.el ends here
