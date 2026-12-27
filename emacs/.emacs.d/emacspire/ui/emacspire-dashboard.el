;;; emacspire-dashboard.el --- The start screen -*- lexical-binding: t; -*-

;;; Commentary:

;; The dashboard replaces *scratch* at startup, with recent files and projects
;; and a footer that states the health of this Emacs.  It is shown only when
;; both features.dashboard and general.show-dashboard are on.

;;; Code:

(require 'emacspire-config)
(require 'emacspire-kernel)
(require 'emacspire-health)

(defun emacspire-dashboard-footer-text (summary)
  "Return the footer line for SUMMARY, a one-line health summary."
  (format "emacspire %s  ·  %s" emacspire-version summary))

(defun emacspire-dashboard--apply ()
  "Set the dashboard options.  Runs at load and on reload, so the footer
tracks health."
  (setq dashboard-items '((recents . 8) (projects . 5))
        dashboard-center-content t
        dashboard-startup-banner 'logo
        dashboard-footer-messages
        (list (emacspire-dashboard-footer-text (emacspire-health-summary)))))

(add-hook 'emacspire-config-reload-hook #'emacspire-dashboard--apply)
(emacspire-config-watch-for-restart "features.dashboard")
(emacspire-config-watch-for-restart "general.show-dashboard")

(when (and (emacspire-config-get "features.dashboard" t)
           (emacspire-config-get "general.show-dashboard" t))
  (use-package dashboard
    :demand t
    :init
    (emacspire-dashboard--apply)
    :config
    (dashboard-setup-startup-hook)))

(provide 'emacspire-dashboard)
;;; emacspire-dashboard.el ends here
