;;; emacspire-lsp.el --- Language intelligence: Eglot by default, lsp-mode on request -*- lexical-binding: t; -*-

;;; Commentary:

;; Eglot is built into Emacs 29 and light enough to start in every buffer.
;; lsp-mode offers more, at more cost, so it runs only when lsp.backend says so.
;; Both share the C-c e keys in the registry (rename, code actions, diagnostics),
;; so a key means the same thing whichever client is running.  A language
;; server starts only for a buffer below lsp.large-file-threshold.

;;; Code:

(require 'cl-lib)
(require 'emacspire-kernel)
(require 'emacspire-config)

(defvar lsp-keymap-prefix)
(defvar lsp-idle-delay)
(defvar lsp-file-watch-threshold)
(defvar lsp-inlay-hint-enable)
(defvar eglot-autoshutdown)
(defvar eglot-sync-connect)
(defvar eglot-events-buffer-size)
(defvar eglot-send-changes-idle-time)
(declare-function eglot-ensure "eglot")

(defun emacspire-lsp-backend ()
  "Return the active language client: `eglot' or `lsp-mode'."
  (emacspire-config-get "lsp.backend" 'eglot))

(defun emacspire-lsp-command (action)
  "Return the command for ACTION under the active client, or nil.
ACTION is one of `rename', `actions' or `diagnostics'."
  (let ((lsp (eq (emacspire-lsp-backend) 'lsp-mode)))
    (pcase action
      ('rename (if lsp 'lsp-rename 'eglot-rename))
      ('actions (if lsp 'lsp-execute-code-action 'eglot-code-actions))
      ('diagnostics (if lsp 'flycheck-list-errors 'flymake-show-buffer-diagnostics))
      (_ nil))))

(defun emacspire-lsp--worth-starting-p ()
  "Return non-nil when this buffer is small enough for a language server."
  (< (buffer-size) (emacspire-config-get "lsp.large-file-threshold" 100000)))

(defun emacspire-lsp--ensure-eglot ()
  "Start Eglot in this buffer.  A mode with no server is not an error."
  (condition-case err
      (eglot-ensure)
    (user-error nil)
    (error (emacspire--record-runtime-error "eglot" (error-message-string err)))))

(defun emacspire-lsp--start ()
  "Start the configured client in this buffer, when it is enabled and worthwhile.
A failure is recorded and never stops the buffer from opening."
  (emacspire-guard "language server start"
    (when (and (emacspire-config-get "lsp.enable" t)
               (emacspire-lsp--worth-starting-p))
      (pcase (emacspire-lsp-backend)
        ('eglot (emacspire-lsp--ensure-eglot))
        ('lsp-mode (when (fboundp 'lsp-deferred) (funcall 'lsp-deferred)))))))

(with-eval-after-load 'eglot
  (setq eglot-autoshutdown t
        eglot-sync-connect nil
        eglot-events-buffer-size 0
        eglot-send-changes-idle-time 0.5))

(add-hook 'prog-mode-hook #'emacspire-lsp--start)

(use-package dumb-jump
  :commands dumb-jump-xref-activate
  :init
  (add-hook 'xref-backend-functions #'dumb-jump-xref-activate t))

(when (eq (emacspire-lsp-backend) 'lsp-mode)
  (use-package lsp-mode
    :commands (lsp lsp-deferred lsp-rename lsp-execute-code-action)
    :init
    (setq lsp-keymap-prefix "C-c e"
          lsp-idle-delay (emacspire-config-get "lsp.idle-delay" 0.3)
          lsp-file-watch-threshold (emacspire-config-get "lsp.file-watch-threshold" 1000)
          lsp-inlay-hint-enable (emacspire-config-get "lsp.inlay-hints" t)))
  (use-package flycheck
    :if (eq (emacspire-config-get "lsp.diagnostics-provider" 'flycheck) 'flycheck)
    :commands (flycheck-mode flycheck-list-errors)
    :hook (lsp-mode . flycheck-mode)))

(provide 'emacspire-lsp)
;;; emacspire-lsp.el ends here
