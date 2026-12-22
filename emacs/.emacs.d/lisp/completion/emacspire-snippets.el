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

(when (emacspire-config-get "completion.snippets" t)
  (add-hook 'prog-mode-hook #'emacspire-snippets--enable)
  (add-hook 'text-mode-hook #'emacspire-snippets--enable))

(provide 'emacspire-snippets)
;;; emacspire-snippets.el ends here
