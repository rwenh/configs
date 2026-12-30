;;; emacspire-editing.el --- Editing packages: undo, pairs, expansion, movement -*- lexical-binding: t; -*-

;;; Commentary:

;; The editing packages.  Each starts lazily: undo-tree and smartparens when a
;; buffer of that kind opens, and the rest on first use of their command.  editorconfig
;; is the exception: it must see each file as it opens, so its mode starts at startup.  The
;; built-in editing defaults (indentation, trimming on save, electric pairs) live
;; in core/emacspire-defaults.el, so safe and degraded modes keep them.

;;; Code:

(require 'cl-lib)
(require 'emacspire-kernel)
(require 'emacspire-config)

(declare-function smartparens-mode "smartparens")

(defun emacspire-editing--apply-pairing ()
  "Hook smartparens into code and text buffers, as editing.smartparens says.
Runs at load and on reload.  smartparens is hooked only when its package is
installed, so a missing package never breaks a buffer.  Electric pairs are set
in core/emacspire-defaults.el."
  (let ((on (emacspire-config-get "editing.smartparens" t)))
    (dolist (hook '(prog-mode-hook text-mode-hook))
      (if (and on (locate-library "smartparens"))
          (add-hook hook #'smartparens-mode)
        (remove-hook hook #'smartparens-mode)))))

(use-package undo-tree
  :commands undo-tree-undo
  :hook ((prog-mode text-mode) . undo-tree-mode)
  :init
  (setq undo-tree-auto-save-history nil))

(use-package smartparens
  :commands (smartparens-mode))

(with-eval-after-load 'smartparens
  (require 'smartparens-config nil t))

(emacspire-editing--apply-pairing)
(add-hook 'emacspire-config-reload-hook #'emacspire-editing--apply-pairing)

(emacspire-config-watch-for-restart "editing.editorconfig")
(use-package editorconfig
  :if (emacspire-config-get "editing.editorconfig" t)
  :demand t
  :config
  (editorconfig-mode 1))

(use-package expand-region :commands er/expand-region)
(use-package avy :commands avy-goto-char-timer)
(use-package move-text :commands (move-text-up move-text-down))
(use-package multiple-cursors :commands mc/mark-next-like-this)

(emacspire-config-watch-for-restart "editing.surround")
(use-package surround
  :if (emacspire-config-get "editing.surround" t)
  :bind-keymap ("M-'" . surround-keymap))

(provide 'emacspire-editing)
;;; emacspire-editing.el ends here
