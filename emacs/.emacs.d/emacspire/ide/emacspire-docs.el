;;; emacspire-docs.el --- Documentation lookup: helpful, loaded on demand -*- lexical-binding: t; -*-

;;; Commentary:

;; helpful shows a function, variable or key with its source and its references,
;; which is what the help commands need.  The package is installed the first time a
;; help command runs, and the keys to those commands are declared in keys/.
;; Without the package, the built-in help commands still work.

;;; Code:

(require 'emacspire-kernel)

(use-package helpful
  :commands (helpful-callable helpful-variable helpful-key helpful-symbol helpful-at-point))

(provide 'emacspire-docs)
;;; emacspire-docs.el ends here
