;;; emacspire-lsp.el --- Language intelligence through Eglot -*- lexical-binding: t; -*-

;;; Commentary:

;; Eglot is built into Emacs 29, light enough to start in every buffer, and the one
;; language client emacspire supports.  A language server starts only for a buffer
;; below lsp.large-file-threshold, and only when its program is installed.  The
;; C-c e keys in the registry (rename, code actions, diagnostics) call the Eglot
;; commands named by `emacspire-lsp-command'.

;;; Code:

(require 'cl-lib)
(require 'emacspire-kernel)
(require 'emacspire-config)

(defvar eglot-autoshutdown)
(defvar eglot-sync-connect)
(defvar eglot-events-buffer-size)
(defvar eglot-send-changes-idle-time)
(defvar eglot-server-programs)
(declare-function eglot-ensure "eglot")

(defun emacspire-lsp-command (action)
  "Return the command for ACTION, or nil.
ACTION is one of `rename', `actions' or `diagnostics'."
  (pcase action
    ('rename 'eglot-rename)
    ('actions 'eglot-code-actions)
    ('diagnostics 'flymake-show-buffer-diagnostics)
    (_ nil)))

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
  "Start Eglot in this buffer when it is enabled and the buffer is worth it.
A failure is recorded and never stops the buffer from opening."
  (emacspire-guard "language server start"
    (when (and (emacspire-config-get "lsp.enable" t)
               (emacspire-lsp--worth-starting-p))
      (emacspire-lsp--ensure-eglot))))

(with-eval-after-load 'eglot
  (setq eglot-autoshutdown t
        eglot-sync-connect nil
        eglot-events-buffer-size 0))

(add-hook 'prog-mode-hook #'emacspire-lsp--start)

(use-package dumb-jump
  :commands dumb-jump-xref-activate
  :init
  (add-hook 'xref-backend-functions #'dumb-jump-xref-activate t))

(defun emacspire-lsp--apply ()
  "Set the Eglot change-delay from lsp.idle-delay.  Runs at load and on reload."
  (setq eglot-send-changes-idle-time (emacspire-config-get "lsp.idle-delay" 0.5)))

(emacspire-lsp--apply)
(add-hook 'emacspire-config-reload-hook #'emacspire-lsp--apply)

(defvar eglot-managed-mode-hook)
(declare-function eglot-inlay-hints-mode "eglot")

(defun emacspire-lsp--inlay-hints ()
  "Show the server's inlay hints in an Eglot buffer, when lsp.inlay-hints is on.
Emacs versions without Eglot inlay hints simply skip this."
  (when (and (emacspire-config-get "lsp.inlay-hints" t)
             (fboundp 'eglot-inlay-hints-mode))
    (eglot-inlay-hints-mode 1)))

(add-hook 'eglot-managed-mode-hook #'emacspire-lsp--inlay-hints)

(provide 'emacspire-lsp)
;;; emacspire-lsp.el ends here
