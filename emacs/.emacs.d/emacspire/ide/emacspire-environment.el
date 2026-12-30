;;; emacspire-environment.el --- Per-project environments from .envrc -*- lexical-binding: t; -*-

;;; Commentary:

;; A project's virtual environment, Nix shell or tool versions come from its .envrc,
;; read by direnv.  envrc loads them into each buffer of the project, so run and test
;; commands see the same tools a shell does.  It needs the direnv program; without it,
;; envrc does nothing and says so.  Turn it off with project.direnv.
;;
;; The package is loaded at startup, not on first use: envrc-global-mode must be on
;; before the first file opens, including files named on the command line.

;;; Code:

(require 'emacspire-config)

(emacspire-config-watch-for-restart "project.direnv")
(defun emacspire-environment--apply ()
  "Turn envrc on or off to match project.direnv.  Runs at load and on reload."
  (when (fboundp 'envrc-global-mode)
    (envrc-global-mode (if (emacspire-config-get "project.direnv" t) 1 -1))))

(use-package envrc
  :if (emacspire-config-get "project.direnv" t)
  :demand t
  :config
  (emacspire-environment--apply))

(add-hook 'emacspire-config-reload-hook #'emacspire-environment--apply)

(provide 'emacspire-environment)
;;; emacspire-environment.el ends here
