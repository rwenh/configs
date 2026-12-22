;;; emacspire-debug.el --- Debugging through dap-mode, installed on first use -*- lexical-binding: t; -*-

;;; Commentary:

;; dap-mode is large, and it needs a debug adapter, so it is installed the first
;; time a debug command runs, never at startup.  A language declares its adapter
;; with :debug :provider, and dap-mode offers the launch templates.  The
;; debug.enable setting turns the whole feature off.

;;; Code:

(require 'cl-lib)
(require 'emacspire-config)
(require 'emacspire-lang-registry)

(defvar emacspire-packages-ready)
(declare-function straight-use-package "straight")
(declare-function dap-debug "dap-mode")

(defun emacspire-debug--ensure ()
  "Install and load dap-mode, the first time it is needed."
  (unless (featurep 'dap-mode)
    (unless (and (boundp 'emacspire-packages-ready) emacspire-packages-ready)
      (user-error "Packages are not ready: see M-x emacspire-health-show"))
    (straight-use-package 'dap-mode)
    (require 'dap-mode)))

(defun emacspire-debug-start ()
  "Debug the current file, with the adapter that its language declares."
  (interactive)
  (unless (emacspire-config-get "debug.enable" t)
    (user-error "Debugging is off (debug.enable in config.yml)"))
  (let ((spec (emacspire-lang-spec-for-mode)))
    (unless spec
      (user-error "No debugger is set for %s" major-mode))
    (emacspire-debug--ensure)
    (let ((provider (plist-get (plist-get spec :debug) :provider)))
      (when (and provider (not (require provider nil t)))
        (message "emacspire: %s did not load; choose another template"
                 provider)))
    (call-interactively #'dap-debug)))

(provide 'emacspire-debug)
;;; emacspire-debug.el ends here
