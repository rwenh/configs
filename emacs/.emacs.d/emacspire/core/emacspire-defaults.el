;;; emacspire-defaults.el --- Built-in editing defaults, with no packages -*- lexical-binding: t; -*-

;;; Commentary:

;; Editing defaults that need nothing beyond Emacs: indentation, final newlines,
;; save place, trimming trailing whitespace on save, reverting files that Git
;; changes, and electric pairs when smartparens is off.  They live in core/, so
;; safe and degraded modes keep them.  The packages that build on them (undo-tree,
;; smartparens and the rest) live in editing/emacspire-editing.el.

;;; Code:

(require 'cl-lib)
(require 'emacspire-kernel)
(require 'emacspire-config)
(require 'emacspire-text)

(declare-function auto-revert-mode "autorevert")
(declare-function hs-minor-mode "hideshow")

(setq-default indent-tabs-mode nil
              tab-width 4
              fill-column 80
              sentence-end-double-space nil)

;; require-final-newline is buffer-local, so it must be set as a default: a plain
;; setq would change only the buffer that is current when this file loads.
(setq-default require-final-newline t)
(setq kill-do-not-save-duplicates t
      mouse-yank-at-point t
      save-interprogram-paste-before-kill t)

(save-place-mode 1)

;; Folding: hide a block with C-c @ C-c in code (hideshow is built in).
(add-hook 'prog-mode-hook #'hs-minor-mode)

;; Dired: the extra commands of dired-x, and a listing that groups folders first on
;; GNU systems.
(with-eval-after-load 'dired
  (require 'dired-x)
  (setq dired-listing-switches
        (if (eq system-type 'gnu/linux) "-alh --group-directories-first" "-alh")))

(defun emacspire-defaults--git-file-p ()
  "Non-nil when the current buffer visits a file inside a Git work tree."
  (and buffer-file-name
       (locate-dominating-file (file-name-directory buffer-file-name) ".git")
       t))

(defun emacspire-defaults--auto-revert ()
  "Refresh this buffer when Git changes its file, for files inside a work tree.
Other files are left alone, as the git.auto-revert setting says."
  (when (and (emacspire-config-get "git.auto-revert" t)
             (emacspire-defaults--git-file-p))
    (auto-revert-mode 1)))

(add-hook 'find-file-hook #'emacspire-defaults--auto-revert)

(defun emacspire-defaults--trim-on-save ()
  "Delete trailing whitespace before saving, when editing.trim-on-save is on.
Markdown, Org and diff files keep it, because there it is content.
A failure is recorded and never stops the save."
  (emacspire-guard "trim on save"
    (when (emacspire-config-get "editing.trim-on-save" t)
      (emacspire-text-trim-trailing-whitespace))))

(add-hook 'before-save-hook #'emacspire-defaults--trim-on-save)

(defun emacspire-defaults--apply-pairing ()
  "Use Emacs's electric pairs when smartparens is off, and not otherwise.
Runs at load and on reload.  Hooking smartparens into buffers is done by
editing/, and only when its package is installed."
  (electric-pair-mode (if (emacspire-config-get "editing.smartparens" t) -1 1)))

(emacspire-defaults--apply-pairing)
(add-hook 'emacspire-config-reload-hook #'emacspire-defaults--apply-pairing)

(provide 'emacspire-defaults)
;;; emacspire-defaults.el ends here
