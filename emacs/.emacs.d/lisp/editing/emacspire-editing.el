;;; emacspire-editing.el --- Editing defaults and editing packages -*- lexical-binding: t; -*-

;;; Commentary:

;; Editing defaults, ported from the previous editing-core module, plus the
;; editing packages.  Packages start lazily: undo-tree and smartparens when a
;; buffer of that kind opens, and the rest on first use of their command.
;; Electric pairing is used only when smartparens is off, so the two never
;; fight over the same keystroke.

;;; Code:

(require 'cl-lib)
(require 'emacspire-kernel)
(require 'emacspire-config)
(require 'emacspire-text)

(defvar use-package-always-defer)
(declare-function use-package-autoload "use-package")

(setq-default indent-tabs-mode nil
              tab-width 4
              fill-column 80
              sentence-end-double-space nil)

(setq require-final-newline t
      kill-do-not-save-duplicates t
      mouse-yank-at-point t
      save-interprogram-paste-before-kill t
      recentf-max-saved-items 200
      recentf-save-file (expand-file-name "recentf" emacspire-var-directory))

(save-place-mode 1)
(recentf-mode 1)
(global-auto-revert-mode (if (emacspire-config-get "git.auto-revert" t) 1 -1))

(unless (emacspire-config-get "editing.smartparens" t)
  (electric-pair-mode 1))

(defun emacspire-editing--trim-on-save ()
  "Delete trailing whitespace before saving, when editing.trim-on-save is on.
Markdown, Org and diff files keep it, because there it is content.
A failure is recorded and never stops the save."
  (emacspire-guard "trim on save"
    (when (emacspire-config-get "editing.trim-on-save" t)
      (emacspire-text-trim-trailing-whitespace))))

(add-hook 'before-save-hook #'emacspire-editing--trim-on-save)

(use-package undo-tree
  :commands undo-tree-undo
  :hook ((prog-mode text-mode) . undo-tree-mode)
  :init
  (setq undo-tree-auto-save-history nil))

(use-package smartparens
  :if (emacspire-config-get "editing.smartparens" t)
  :hook ((prog-mode text-mode) . smartparens-mode)
  :config
  (require 'smartparens-config nil t))

(use-package expand-region :commands er/expand-region)
(use-package avy :commands avy-goto-char-timer)
(use-package move-text :commands (move-text-up move-text-down))
(use-package multiple-cursors :commands mc/mark-next-like-this)

(use-package surround
  :if (emacspire-config-get "editing.surround" t)
  :bind-keymap ("M-'" . surround-keymap))

(provide 'emacspire-editing)
;;; emacspire-editing.el ends here
