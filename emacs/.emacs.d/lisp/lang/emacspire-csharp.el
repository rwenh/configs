;;; emacspire-csharp.el --- C#: dotnet, csharp-ls and tests -*- lexical-binding: t; -*-

;;; Commentary:

;; C# is built into Emacs (csharp-ts-mode, when its grammar is installed).
;; csharp-ls serves the code.  The dotnet CLI runs, tests, and filters the tests
;; down to the one at point.

;;; Code:

(require 'emacspire-lang-registry)

(emacspire-lang-define "csharp"
  ;; csharp-mode is the classic fallback for a missing grammar.
  :modes '(csharp-mode csharp-ts-mode)
  :grammar 'c-sharp
  :packages '(csharp-mode)
  :servers '(("csharp-ls"))
  :run "dotnet run"
  :repl '("dotnet-script")
  :test '(:project "dotnet test" :point "dotnet test --filter %s"))

(provide 'emacspire-csharp)
;;; emacspire-csharp.el ends here
