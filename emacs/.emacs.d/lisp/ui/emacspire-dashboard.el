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

(when (and (emacspire-config-get "features.dashboard" t)
           (emacspire-config-get "general.show-dashboard" t))
  (use-package dashboard
    :demand t
    :init
    (setq dashboard-items '((recents . 8) (projects . 5))
          dashboard-center-content t
          dashboard-startup-banner 'logo
          dashboard-footer-messages
          (list (emacspire-dashboard-footer-text (emacspire-health-summary))))
    :config
    (dashboard-setup-startup-hook)))

(provide 'emacspire-dashboard)
;;; emacspire-dashboard.el ends here
