;;; emacspire-look-packages.el --- Visual effects from packages -*- lexical-binding: t; -*-

;;; Commentary:

;; Each effect is switched by a features.* key.  Pulsar and beacon are global
;; modes, rainbow delimiters and indent guides start in programming buffers,
;; and which-key shows key hints after a prefix.  Changing a key and reloading
;; Pulsar, beacon and which-key follow a config.yml reload.  Rainbow delimiters
;; and indent guides are read at startup only.  The packages marked :demand here are
;; global modes or the mode line: they must be on before the first buffer is shown.
;;
;; The Doom mode line is a package too, so it lives here.  When features.modeline
;; is `simple', the Doom section does nothing.  Doom has its own segments, so the
;; health segment shows in the simple mode line only; `C-c i h' gives the full
;; report in either case.

;;; Code:

(require 'emacspire-config)

(defun emacspire-look--toggle (mode key)
  "Enable MODE when the features.* KEY is on, and disable it otherwise."
  (when (fboundp mode)
    (funcall mode (if (emacspire-config-get key t) 1 -1))))

(use-package pulsar
  :if (emacspire-config-get "features.pulsar" t)
  :demand t
  :config
  (pulsar-global-mode 1))

(use-package beacon
  :if (emacspire-config-get "features.beacon" t)
  :demand t
  :config
  (beacon-mode 1))

(use-package rainbow-delimiters
  :if (emacspire-config-get "features.rainbow-delimiters" t)
  :hook (prog-mode . rainbow-delimiters-mode))

(use-package highlight-indent-guides
  :if (emacspire-config-get "features.highlight-indent-guides" t)
  :hook (prog-mode . highlight-indent-guides-mode)
  :init
  (setq highlight-indent-guides-method 'character))

(use-package which-key
  :if (emacspire-config-get "features.which-key" t)
  :demand t
  :config
  (which-key-mode 1))

;; Popups: help, output and REPL windows stay out of the way and can be toggled.
(emacspire-config-watch-for-restart "ui.popups")
(use-package popper
  :if (emacspire-config-get "ui.popups" t)
  :demand t
  :commands (popper-toggle popper-cycle)
  :init
  (setq popper-reference-buffers
        '("\\*Messages\\*" "Output\\*$" "\\*Help\\*" "\\*helpful " "\\*compilation\\*"
          "\\*Warnings\\*" "\\*SQL" "\\*Python\\*" "\\*eshell\\*" "\\*vterm"))
  :config
  (popper-mode 1))

;; Breadcrumbs: the path to the symbol at point, in the header line.
(emacspire-config-watch-for-restart "ui.breadcrumbs")
(use-package breadcrumb
  :if (emacspire-config-get "ui.breadcrumbs" t)
  :demand t
  :config
  (breadcrumb-mode 1))

;; The project file tree, opened from the key registry (C-c T t) on first use.
(emacspire-config-watch-for-restart "ui.tree")
(use-package treemacs
  :if (emacspire-config-get "ui.tree" t)
  :commands (treemacs treemacs-select-window))

(defvar doom-modeline-height)
(defvar doom-modeline-buffer-file-name-style)
(declare-function doom-modeline-mode "doom-modeline")

(defun emacspire-look-packages--doom-apply ()
  "Set the doom-modeline options from config.yml.  Runs at load and on reload.
Choosing the modeline itself is decided at startup and needs a restart."
  (setq doom-modeline-height (emacspire-config-get "features.modeline-height" 32)
        doom-modeline-buffer-file-name-style 'truncate-upto-project))

(add-hook 'emacspire-config-reload-hook #'emacspire-look-packages--doom-apply)
(emacspire-config-watch-for-restart "features.modeline")

(when (eq (emacspire-config-get "features.modeline" 'doom-modeline) 'doom-modeline)
  (use-package nerd-icons
    :after doom-modeline)

  (use-package doom-modeline
    :demand t
    :init
    (emacspire-look-packages--doom-apply)
    :config
    (doom-modeline-mode 1)))

(defun emacspire-look-packages-sync ()
  "Apply the package-based features.* settings after a config reload."
  (emacspire-look--toggle 'pulsar-global-mode "features.pulsar")
  (emacspire-look--toggle 'beacon-mode "features.beacon")
  (emacspire-look--toggle 'which-key-mode "features.which-key"))

(add-hook 'emacspire-config-reload-hook #'emacspire-look-packages-sync)

(provide 'emacspire-look-packages)
;;; emacspire-look-packages.el ends here
