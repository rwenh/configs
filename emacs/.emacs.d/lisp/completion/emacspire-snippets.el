;;; emacspire-snippets.el --- Snippets with tempel -*- lexical-binding: t; -*-

;;; Commentary:

;; Tempel replaces yasnippet.  It is pure Elisp, and its templates are plain
;; text in templates/tempel.eld, which lives in git.  Tempel is offered as a
;; completion-at-point function, so it starts the first time a template is
;; expanded.  completion.snippets turns this off.

;;; Code:

(require 'emacspire-config)

(use-package tempel
  :commands (tempel-complete tempel-insert tempel-expand)
  :init
  (setq tempel-path (expand-file-name "templates/tempel.eld" user-emacs-directory)))

(defun emacspire-snippets--enable ()
  "Offer tempel templates in this buffer."
  (add-hook 'completion-at-point-functions #'tempel-expand nil t))

(defun emacspire-snippets--apply ()
  "Offer templates in code and text buffers, as completion.snippets says.
Runs at load and on reload, so turning snippets off takes effect at once."
  (dolist (hook '(prog-mode-hook text-mode-hook))
    (if (emacspire-config-get "completion.snippets" t)
        (add-hook hook #'emacspire-snippets--enable)
      (remove-hook hook #'emacspire-snippets--enable))))

(emacspire-snippets--apply)
(add-hook 'emacspire-config-reload-hook #'emacspire-snippets--apply)

(provide 'emacspire-snippets)
;;; emacspire-snippets.el ends here
