;;; emacspire-look-packages.el --- Visual effects from packages -*- lexical-binding: t; -*-

;;; Commentary:

;; Each effect is switched by a features.* key.  Pulsar and beacon are global
;; modes, rainbow delimiters and indent guides start in programming buffers,
;; and which-key shows key hints after a prefix.  Changing a key and reloading
;; Pulsar, beacon and which-key follow a config.yml reload.  Rainbow delimiters
;; and indent guides are read at startup only.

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

(defun emacspire-look-packages-sync ()
  "Apply the package-based features.* settings after a config reload."
  (emacspire-look--toggle 'pulsar-global-mode "features.pulsar")
  (emacspire-look--toggle 'beacon-mode "features.beacon")
  (emacspire-look--toggle 'which-key-mode "features.which-key"))

(add-hook 'emacspire-config-reload-hook #'emacspire-look-packages-sync)

(provide 'emacspire-look-packages)
;;; emacspire-look-packages.el ends here
