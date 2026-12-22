;;; emacspire-data.el --- R and Julia -*- lexical-binding: t; -*-

;;; Commentary:

;; R, through ESS (installed when an R file opens), and Julia, through
;; julia-mode.  Each language server ships with its language.  Rscript and julia
;; run a file; the Julia test suite runs through its package manager.

;;; Code:

(require 'emacspire-lang-registry)

(emacspire-lang-define "r"
  :modes '(ess-r-mode)
  :packages '(ess)
  :servers '(("R" "--slave" "-e" "languageserver::run()"))
  :run "Rscript %f"
  :repl '("R"))

(emacspire-lang-define "julia"
  :modes '(julia-mode)
  :packages '(julia-mode)
  :servers '(("julia" "--startup-file=no" "-e" "using LanguageServer; runserver()"))
  :run "julia %f"
  :repl '("julia")
  :test '(:project "julia --project -e 'using Pkg; Pkg.test()'"))

(provide 'emacspire-data)
;;; emacspire-data.el ends here
