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
(declare-function auto-revert-mode "autorevert")

(defun emacspire-editing--git-file-p ()
  "Non-nil when the current buffer visits a file inside a Git work tree."
  (and buffer-file-name
       (locate-dominating-file (file-name-directory buffer-file-name) ".git")
       t))

(defun emacspire-editing--auto-revert ()
  "Refresh this buffer when Git changes its file, for files inside a work tree.
Other files are left alone, as the git.auto-revert setting says."
  (when (and (emacspire-config-get "git.auto-revert" t)
             (emacspire-editing--git-file-p))
    (auto-revert-mode 1)))

(add-hook 'find-file-hook #'emacspire-editing--auto-revert)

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

(declare-function smartparens-mode "smartparens")

(use-package smartparens
  :commands (smartparens-mode))

(with-eval-after-load 'smartparens
  (require 'smartparens-config nil t))

(defun emacspire-editing--apply-pairing ()
  "Use smartparens, or Emacs's electric pairs, as editing.smartparens says.
Runs at load and on reload.  smartparens is hooked only when its package is
installed, so a missing package never breaks a buffer."
  (let ((on (emacspire-config-get "editing.smartparens" t)))
    (electric-pair-mode (if on -1 1))
    (dolist (hook '(prog-mode-hook text-mode-hook))
      (if (and on (locate-library "smartparens"))
          (add-hook hook #'smartparens-mode)
        (remove-hook hook #'smartparens-mode)))))

(emacspire-editing--apply-pairing)
(add-hook 'emacspire-config-reload-hook #'emacspire-editing--apply-pairing)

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
