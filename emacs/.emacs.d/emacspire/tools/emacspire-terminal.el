;;; emacspire-terminal.el --- Terminals: vterm, installed on first use, and eshell -*- lexical-binding: t; -*-

;;; Commentary:

;; vterm is the fast terminal, but it compiles a native module, so it is
;; installed the first time it is opened, never at startup.  eshell is built
;; into Emacs and always available.  terminal.* settings configure both.

;;; Code:

(require 'emacspire-config)

(defvar emacspire-packages-ready)
(defvar vterm-max-scrollback)
(defvar vterm-kill-buffer-on-exit)
(declare-function straight-use-package "straight")
(declare-function vterm "vterm")

;; Set before vterm loads: its own definitions keep these values.
(defun emacspire-terminal--apply ()
  "Set the vterm options from config.yml.  Runs at load and on reload."
  (setq vterm-max-scrollback (emacspire-config-get "terminal.max-scrollback" 100000)
        vterm-kill-buffer-on-exit (emacspire-config-get "terminal.kill-buffer-on-exit" t)))

(emacspire-terminal--apply)
(add-hook 'emacspire-config-reload-hook #'emacspire-terminal--apply)

(defun emacspire-terminal--require-enabled ()
  "Stop with a clear message unless terminals are enabled."
  (unless (emacspire-config-get "terminal.enable" t)
    (user-error "Terminals are off (terminal.enable in config.yml)")))

(defun emacspire-terminal-vterm ()
  "Open a vterm terminal, installing vterm the first time."
  (interactive)
  (emacspire-terminal--require-enabled)
  (unless (featurep 'vterm)
    (unless (and (boundp 'emacspire-packages-ready) emacspire-packages-ready)
      (user-error "Packages are not ready: see M-x emacspire-health-show"))
    (straight-use-package 'vterm)
    (require 'vterm))
  (call-interactively #'vterm))

(defun emacspire-terminal-eshell ()
  "Open an eshell shell."
  (interactive)
  (emacspire-terminal--require-enabled)
  (eshell))

(provide 'emacspire-terminal)
;;; emacspire-terminal.el ends here
