;;; emacspire-go.el --- Go: run, tests, debugging and gopls -*- lexical-binding: t; -*-

;;; Commentary:

;; Go uses go-mode, or go-ts-mode when its tree-sitter grammar is installed.
;; gopls serves the code.  Tests run per package, or across the module.

;;; Code:

(require 'emacspire-lang-registry)

(emacspire-lang-define "go"
  :files '("\\.go\\'")
  :markers '("go.mod")
  :modes '(go-mode go-ts-mode)
  :grammar 'go
  :packages '(go-mode)
  :servers '(("gopls"))
  :run "go run %f"
  :repl '("gore")
  :test '(:file "go test -v" :project "go test ./..." :point "go test -v -run %s")
  :debug '(:provider dap-go))

(provide 'emacspire-go)
;;; emacspire-go.el ends here
