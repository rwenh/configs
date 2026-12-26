;;; emacspire-modeline-doom.el --- Doom modeline, when features.modeline asks for it -*- lexical-binding: t; -*-

;;; Commentary:

;; The Doom mode line is a package, so it lives apart from the built-in mode
;; line in emacspire-look.  When features.modeline is `simple', this file does
;; nothing.  Doom has its own segments, so the health segment shows in the
;; simple mode line only; `C-c i h' gives the full report in either case.

;;; Code:

(require 'emacspire-config)

(defun emacspire-modeline-doom--apply ()
  "Set the doom-modeline options from config.yml.  Runs at load and on reload.
Choosing the modeline itself is decided at startup and needs a restart."
  (setq doom-modeline-height (emacspire-config-get "features.modeline-height" 32)
        doom-modeline-buffer-file-name-style 'truncate-upto-project))

(add-hook 'emacspire-config-reload-hook #'emacspire-modeline-doom--apply)
(emacspire-config-watch-for-restart "features.modeline")

(when (eq (emacspire-config-get "features.modeline" 'doom-modeline) 'doom-modeline)
  (use-package nerd-icons
    :after doom-modeline)

  (use-package doom-modeline
    :demand t
    :init
    (emacspire-modeline-doom--apply)
    :config
    (doom-modeline-mode 1)))

(provide 'emacspire-modeline-doom)
;;; emacspire-modeline-doom.el ends here
