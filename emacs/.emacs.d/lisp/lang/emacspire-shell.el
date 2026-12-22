;;; emacspire-shell.el --- Shell scripts: bash, bash-language-server and bats -*- lexical-binding: t; -*-

;;; Commentary:

;; Shell scripts are built into Emacs (sh-mode, and bash-ts-mode on
;; tree-sitter).  bash-language-server serves the code, and bats runs tests
;; written for it.

;;; Code:

(require 'emacspire-lang-registry)

(emacspire-lang-define "shell"
  :modes '(sh-mode bash-ts-mode)
  :grammar 'bash
  :servers '(("bash-language-server" "start"))
  :run "bash %f"
  :repl '("bash")
  :test '(:file "bats %f" :project "bats test/"))

(provide 'emacspire-shell)
;;; emacspire-shell.el ends here
