;;; emacspire-data.el --- R, Julia and SQL: data languages -*- lexical-binding: t; -*-

;;; Commentary:

;; SQL, through sql-mode and the database connections in tools/ (sqls is the server).
;; R, through ESS (installed when an R file opens), and Julia, through
;; julia-mode.  Each language server ships with its language.  Rscript and julia
;; run a file; the Julia test suite runs through its package manager.

;;; Code:

(require 'emacspire-lang-registry)

(emacspire-lang-define "r"
  :files '("\\.[Rr]\\'")
  :modes '(ess-r-mode)
  :packages '(ess)
  :servers '(("R" "--slave" "-e" "languageserver::run()"))
  :run "Rscript %f"
  :repl '("R"))

(emacspire-lang-define "julia"
  :files '("\\.jl\\'")
  :markers '("Project.toml")
  :modes '(julia-mode)
  :packages '(julia-mode)
  :servers '(("julia" "--startup-file=no" "-e" "using LanguageServer; runserver()"))
  :run "julia %f"
  :repl '("julia")
  :test '(:project "julia --project -e 'using Pkg; Pkg.test()'"))

(declare-function emacspire-database-repl "emacspire-database")

(emacspire-lang-define "sql"
  :files '("\\.sql\\'")
  :modes '(sql-mode)
  :servers '(("sqls"))
  :repl-function 'emacspire-database-repl
  :repl-buffer "*SQL*")

(provide 'emacspire-data)
;;; emacspire-data.el ends here
