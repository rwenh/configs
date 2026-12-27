;;; emacspire-apps.el --- C# and Dart: application languages -*- lexical-binding: t; -*-

;;; Commentary:

;; The application-development languages declared together: C# and Dart.  Each
;; declaration says which modes it owns, which package supplies them, its language
;; server, and how a file is run and tested.  Declarations load at startup; packages
;; install when the first file of that language opens.

;;; Code:

(require 'emacspire-lang-registry)

(emacspire-lang-define "csharp"
  :files '("\\.cs\\'")
  :markers '("*.sln" "*.csproj")
  ;; csharp-mode is the classic fallback for a missing grammar.
  :modes '(csharp-mode csharp-ts-mode)
  :grammar 'c-sharp
  :packages '(csharp-mode)
  :servers '(("csharp-ls"))
  :run "dotnet run"
  :repl '("dotnet-script")
  :test '(:project "dotnet test" :point "dotnet test --filter %s"))

(emacspire-lang-define "dart"
  :files '("\\.dart\\'")
  :markers '("pubspec.yaml")
  :modes '(dart-mode)
  :packages '(dart-mode)
  :servers '(("dart" "language-server" "--protocol=lsp"))
  :run "dart run %f"
  :test '(:project "dart test" :file "dart test %f"))

(provide 'emacspire-apps)
;;; emacspire-apps.el ends here
