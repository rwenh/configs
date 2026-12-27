;;; init.el --- emacspire boot sequence -*- lexical-binding: t; -*-

;;; Commentary:

;; Boot order, and why it is in this order:
;;
;;   1. kernel      primitives, config, security, recovery, health    (no packages)
;;   2. bootstrap   pinned straight.el                                 (skipped in safe mode)
;;   3. built-in    modules that need nothing beyond Emacs
;;   4. packages    modules that need straight.el (only when packages are ready)
;;   5. keys        last, so every command it binds already exists
;;
;; Every module loads through `emacspire-require', so one failure cannot stop the
;; rest.  Packages are lazy by default: each module states how each package starts.
;; Safe mode (EMACSPIRE_SAFE=1) skips packages; the built-in modules still load.

;;; Code:

(add-to-list 'load-path (expand-file-name "lisp/kernel" user-emacs-directory))
(require 'emacspire-kernel)
(emacspire-extend-load-path user-emacs-directory)

(dolist (dir '("backups/" "auto-save-list/" "eln-cache/" "recovery/"
               "transient/" "eshell/" "url/"))
  (make-directory (expand-file-name dir emacspire-var-directory) t))

;; Emacs keeps some state under user-emacs-directory, which is this folder, unless
;; told otherwise.  Point each one into var/ so the config folder holds only config.
;; This runs before any module loads.  A library's defvar keeps a value that is
;; already set, so the redirect holds when the library loads later.
(dolist (redirect '((save-place-file . "places")
                    (project-list-file . "projects")
                    (bookmark-default-file . "bookmarks")
                    (transient-history-file . "transient/history.el")
                    (transient-levels-file . "transient/levels.el")
                    (transient-values-file . "transient/values.el")
                    (eshell-directory-name . "eshell/")
                    (url-configuration-directory . "url/")
                    (tramp-persistency-file-name . "tramp")))
  (set (car redirect) (expand-file-name (cdr redirect) emacspire-var-directory)))

;;;; Kernel

(emacspire-require 'emacspire-config)
(when (featurep 'emacspire-config)
  (emacspire-config-load))

;; Extra folders for load-path, from advanced.custom-load-path.
(when (fboundp 'emacspire-config-get)
  (dolist (dir (emacspire-config-get "advanced.custom-load-path" nil))
    (add-to-list 'load-path dir)))

(emacspire-require 'emacspire-safety)
(emacspire-guard "safety" (emacspire-safety-apply))
(emacspire-require 'emacspire-health)
(emacspire-require 'emacspire-recovery)
(emacspire-guard "recovery" (emacspire-recovery-begin))
(emacspire-require 'emacspire-telemetry-record)

;;;; Packages

(defvar emacspire-packages-ready nil
  "Non-nil when straight.el is available and the package modules were loaded.")

(emacspire-require 'emacspire-bootstrap)
(setq emacspire-packages-ready
      (and (not emacspire-safe-mode)
           (emacspire-guard "bootstrap" (emacspire-bootstrap-ensure))
           t))

;;;; Built-in modules

(defconst emacspire-builtin-modules
  '(emacspire-project emacspire-text emacspire-windows emacspire-registers
    emacspire-pairs emacspire-search emacspire-spelling emacspire-look
    emacspire-font emacspire-theme emacspire-org emacspire-notes
    emacspire-menus
    emacspire-lang-core emacspire-lang-registry emacspire-lazy emacspire-repl
    emacspire-test-runner emacspire-debug emacspire-rest emacspire-database
    emacspire-devops emacspire-terminal)
  "Modules that need nothing beyond Emacs.  They load in every mode.
Languages are not here: emacspire-lazy loads each one when its files open.")

(dolist (feature emacspire-builtin-modules)
  (emacspire-require feature))

;;;; Package modules

(defconst emacspire-package-modules
  '(emacspire-editing emacspire-completion emacspire-snippets emacspire-lsp
    emacspire-git emacspire-format emacspire-look-packages emacspire-modeline-doom
    emacspire-dashboard emacspire-workspace)
  "Modules that need straight.el.  They are skipped in safe and degraded mode.")

(when emacspire-packages-ready
  (dolist (feature emacspire-package-modules)
    (emacspire-require feature))
  (emacspire-guard "theme" (emacspire-theme-start)))

;;;; Keys, always last

(emacspire-require 'emacspire-keys)

;;;; Runtime settings from config.yml and Emacs defaults

(setq make-backup-files t
      backup-by-copying t
      version-control t
      delete-old-versions t
      kept-new-versions 6
      kept-old-versions 2
      vc-make-backup-files t
      backup-directory-alist
      `(("." . ,(expand-file-name "backups/" emacspire-var-directory)))
      auto-save-default t
      auto-save-timeout 30
      auto-save-interval 300
      auto-save-list-file-prefix
      (expand-file-name "auto-save-list/.saves-" emacspire-var-directory))

(setq read-process-output-max
      (emacspire-config-get "performance.read-process-output-max" (* 4 1024 1024)))

(when (boundp 'native-comp-async-jobs-number)
  (setq native-comp-async-jobs-number
        (emacspire-config-get "performance.native-comp-jobs" 4)))

(when (file-exists-p custom-file)
  (load custom-file 'noerror 'nomessage))

(add-hook 'emacs-startup-hook #'emacspire-report-ready 95)

;;; init.el ends here
