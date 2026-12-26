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
(defvar eglot-server-programs)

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

(defun emacspire-lsp--mode-listed-p (modes)
  "Non-nil when the current major mode is one of MODES, a mode or a list of modes."
  (apply #'derived-mode-p (if (listp modes) modes (list modes))))

(defun emacspire-lsp--server-usable-p (server)
  "Non-nil when SERVER, an Eglot entry's value, can run here.
A list whose first element names a program needs that program installed.  Any
other form, such as a function, is left to Eglot, which reports its own failure."
  (if (and (consp server) (stringp (car server)))
      (executable-find (car server))
    t))

(defun emacspire-lsp--eglot-server-available-p ()
  "Non-nil when Eglot lists a server for the current mode that can run.
A mode Eglot has no server for, or whose listed program is not installed, has no
language server, which is not an error."
  (require 'eglot nil t)
  (and (boundp 'eglot-server-programs)
       (cl-some (lambda (entry)
                  (and (emacspire-lsp--mode-listed-p (car entry))
                       (emacspire-lsp--server-usable-p (cdr entry))))
                eglot-server-programs)))

(defun emacspire-lsp--ensure-eglot ()
  "Start Eglot in this buffer when a language server is available for its mode.
Nothing starts for a mode without a server.  Every other failure is left to
Eglot, which reports it, so nothing is swallowed here."
  (when (emacspire-lsp--eglot-server-available-p)
    (eglot-ensure)))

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

(defun emacspire-lsp--apply ()
  "Set the lsp-mode options from config.yml.  Runs at load and on reload.
These are variables lsp-mode reads as it runs.  Choosing the client, and turning
diagnostics on or off, is decided at startup and needs a restart."
  (setq lsp-keymap-prefix "C-c e"
        lsp-idle-delay (emacspire-config-get "lsp.idle-delay" 0.3)
        lsp-file-watch-threshold (emacspire-config-get "lsp.file-watch-threshold" 1000)
        lsp-inlay-hint-enable (emacspire-config-get "lsp.inlay-hints" t)))

(emacspire-lsp--apply)
(add-hook 'emacspire-config-reload-hook #'emacspire-lsp--apply)
(emacspire-config-watch-for-restart "lsp.backend")
(emacspire-config-watch-for-restart "lsp.diagnostics-provider")

(when (eq (emacspire-lsp-backend) 'lsp-mode)
  (use-package lsp-mode
    :commands (lsp lsp-deferred lsp-rename lsp-execute-code-action)
    :init
    (emacspire-lsp--apply))
  (use-package flycheck
    :if (eq (emacspire-config-get "lsp.diagnostics-provider" 'flycheck) 'flycheck)
    :commands (flycheck-mode flycheck-list-errors)
    :hook (lsp-mode . flycheck-mode)))

(provide 'emacspire-lsp)
;;; emacspire-lsp.el ends here
