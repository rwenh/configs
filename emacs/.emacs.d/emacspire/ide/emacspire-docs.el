;;; emacspire-docs.el --- Documentation: helpful, and offline docsets -*- lexical-binding: t; -*-

;;; Commentary:

;; helpful shows a function, variable or key with its source and its references.
;; Offline documentation (docs.offline) searches installed Dash docsets without a
;; network: `dash-docs-search' (C-c H s) looks through the docsets named in
;; docs.docsets.  A docset is installed once, with `dash-docs-install-docset'
;; (C-c H i), which downloads it into var/; that download needs the network, and
;; the docset providers host the archives, so the install is not part of the gate.

;;; Code:

(require 'cl-lib)
(require 'emacspire-kernel)
(require 'emacspire-config)

(defvar dash-docs-docsets nil
  "The docsets searched offline.  dash-docs owns the variable once it loads.")
(defvar dash-docs-docsets-path nil
  "Where docsets are kept.  dash-docs owns the variable once it loads.")

(emacspire-config-watch-for-restart "docs.offline")

(defun emacspire-docs--docset-list (&optional text)
  "Return the docset names in TEXT, a comma-separated list, or in docs.docsets."
  (split-string (or text (emacspire-config-get "docs.docsets" ""))
                "," t "[ \t]+"))

(defun emacspire-docs--apply ()
  "Set the docsets to search from docs.docsets.  Runs at load and on reload."
  (setq dash-docs-docsets (emacspire-docs--docset-list)))

(use-package helpful
  :commands (helpful-callable helpful-variable helpful-key helpful-symbol helpful-at-point))

(use-package dash-docs
  :if (emacspire-config-get "docs.offline" t)
  :commands (dash-docs-search dash-docs-install-docset)
  :init
  (setq dash-docs-docsets-path (expand-file-name "docsets" emacspire-var-directory))
  (emacspire-docs--apply))

(add-hook 'emacspire-config-reload-hook #'emacspire-docs--apply)

(provide 'emacspire-docs)
;;; emacspire-docs.el ends here
