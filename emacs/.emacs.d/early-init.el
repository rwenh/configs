;;; early-init.el --- emacspire startup tuning -*- lexical-binding: t; -*-

;;; Commentary:

;; Runs before the first frame exists.  Keep it free of packages and of any
;; call that could fail on an unusual Emacs build.  Anything that needs the
;; config file waits for init.el, because config.yml is read after this file.

;;; Code:

(defvar native-comp-speed)
(defvar native-comp-async-report-warnings-errors)
(defvar native-comp-async-jobs-number)

;; Safe mode: kernel only, no packages.  Start with EMACSPIRE_SAFE=1 when a
;; configuration change leaves Emacs unusable.
(setq emacspire-safe-mode
      (let ((flag (getenv "EMACSPIRE_SAFE")))
        (and flag (not (member flag '("" "0"))) t)))

;; Keep the collector quiet while the configuration loads.  The kernel
;; restores a sensible threshold once startup has finished.
(setq gc-cons-threshold most-positive-fixnum
      gc-cons-percentage 1.0)

;; Name handlers (TRAMP, compressed files) are disabled during startup for
;; speed, and restored first thing once startup is complete.
(defvar emacspire--file-name-handler-alist file-name-handler-alist)
(setq file-name-handler-alist nil)
(defun emacspire--restore-file-handlers ()
  "Restore the file-name handlers saved before startup."
  (setq file-name-handler-alist emacspire--file-name-handler-alist))
(add-hook 'emacs-startup-hook #'emacspire--restore-file-handlers -100)

;; straight.el manages packages; package.el stays off.
(setq package-enable-at-startup nil
      inhibit-startup-screen t
      frame-inhibit-implied-resize t
      custom-file (expand-file-name "var/custom.el" user-emacs-directory))

(defvar emacspire-startup-background nil
  "Background colour for the first frame, for example \"#1e1e2e\", or nil.
Set this to your dark theme's background to avoid a flash of the wrong colour
while the theme loads.  nil leaves Emacs' default in place.")

(setq default-frame-alist
      (append '((menu-bar-lines . 0)
                (tool-bar-lines . 0)
                (vertical-scroll-bars . nil)
                (horizontal-scroll-bars . nil)
                (fullscreen . maximized)
                (internal-border-width . 2))
              (and emacspire-startup-background
                   (list (cons 'background-color emacspire-startup-background)))))

;; Native compilation, when this Emacs has it.  Compiled files go to var/.
(when (and (fboundp 'native-comp-available-p) (native-comp-available-p))
  (setq native-comp-speed 2
        native-comp-async-report-warnings-errors 'silent
        native-comp-async-jobs-number (max 1 (/ (num-processors) 2)))
  (when (fboundp 'startup-redirect-eln-cache)
    (startup-redirect-eln-cache
     (expand-file-name "var/eln-cache/" user-emacs-directory))))

;; Process output is read in larger chunks, which matters for LSP servers.
(setq read-process-output-max (* 4 1024 1024))

;;; early-init.el ends here
