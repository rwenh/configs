;;; emacspire-theme.el --- Themes: environment, day/night, toggle -*- lexical-binding: t; -*-

;;; Commentary:

;; The theme comes from the active environment when one is set, and from the
;; general theme otherwise.  Optionally it follows the clock.  The pure logic
;; (choosing a theme, choosing dark or light by hour) is kept apart from the
;; side effects so it can be tested without a display or the ef-themes package.

;;; Code:

(require 'cl-lib)
(require 'emacspire-kernel)
(require 'emacspire-config)

(declare-function straight-use-package "straight")
(defvar custom-enabled-themes)

(defvar emacspire-theme--timer nil
  "Timer that re-checks the clock while automatic switching is on.")

(defun emacspire-theme-configured ()
  "Return the theme for the active environment, else the general theme."
  (or (emacspire-config-env-get "theme" 'symbol nil)
      (emacspire-config-get "general.theme" 'ef-dark)))

(defun emacspire-theme-mode-for-hour (hour dark-hour light-hour)
  "Return `dark' or `light' for HOUR, given the hours when dark and light begin."
  (if (or (>= hour dark-hour) (< hour light-hour)) 'dark 'light))

(defun emacspire-theme-current ()
  "Return the most recently enabled theme, or nil."
  (car custom-enabled-themes))

(defun emacspire-theme-load (theme)
  "Make THEME the only enabled theme.  Do nothing when it already is."
  (when (and theme (not (eq theme (emacspire-theme-current))))
    (mapc #'disable-theme custom-enabled-themes)
    (load-theme theme t)))

(defun emacspire-theme-auto-tick ()
  "Apply the dark or light theme that matches the current hour."
  (let* ((hour (nth 2 (decode-time)))
         (mode (emacspire-theme-mode-for-hour
                hour
                (emacspire-config-get "theme.dark-hour" 19)
                (emacspire-config-get "theme.light-hour" 7))))
    (emacspire-theme-load (if (eq mode 'dark)
                              (emacspire-config-get "theme.dark" 'ef-dark)
                            (emacspire-config-get "theme.light" 'ef-light)))))

(defun emacspire-theme-enable-auto ()
  "Switch themes by the clock now, and then every 30 minutes."
  (interactive)
  (emacspire-guard "theme-auto" (emacspire-theme-auto-tick))
  (unless emacspire-theme--timer
    (setq emacspire-theme--timer
          (run-with-timer 1800 1800
                          (lambda () (emacspire-guard "theme-auto" (emacspire-theme-auto-tick)))))))

(defun emacspire-theme-disable-auto ()
  "Stop switching themes by the clock."
  (interactive)
  (when emacspire-theme--timer
    (cancel-timer emacspire-theme--timer)
    (setq emacspire-theme--timer nil)))

(defun emacspire-theme-toggle ()
  "Switch between the configured dark and light themes."
  (interactive)
  (let* ((dark (emacspire-config-get "theme.dark" 'ef-dark))
         (light (emacspire-config-get "theme.light" 'ef-light))
         (next (if (eq (emacspire-theme-current) dark) light dark)))
    (emacspire-theme-load next)
    (message "emacspire: theme is now %s" next)))

(defun emacspire-theme-select ()
  "Choose any installed theme from a list, and apply it."
  (interactive)
  (emacspire-theme-load
   (intern (completing-read "Theme: "
                            (mapcar #'symbol-name (custom-available-themes))
                            nil t))))

(defun emacspire-theme-start ()
  "Install ef-themes and apply the configured theme.
Call this only when straight.el is ready; see `emacspire-bootstrap-ensure'."
  (straight-use-package 'ef-themes)
  (require 'ef-themes)
  (if (emacspire-config-get "theme.auto-switch" nil)
      (emacspire-theme-enable-auto)
    (emacspire-theme-load (emacspire-theme-configured))))

(defun emacspire-theme--on-reload ()
  "Apply configuration changes to the theme without restarting Emacs."
  (when (featurep 'ef-themes)
    (if (emacspire-config-get "theme.auto-switch" nil)
        (emacspire-theme-enable-auto)
      (emacspire-theme-disable-auto)
      (emacspire-theme-load (emacspire-theme-configured)))))

(add-hook 'emacspire-config-reload-hook #'emacspire-theme--on-reload)

(provide 'emacspire-theme)
;;; emacspire-theme.el ends here
