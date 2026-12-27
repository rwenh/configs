;;; emacspire-functional.el --- Haskell, Clojure, Elixir, Erlang and OCaml -*- lexical-binding: t; -*-

;;; Commentary:

;; The functional languages.  Each comes from its own mode package, which
;; installs when a file of that language opens.  Each language's own build tool
;; runs the tests, and its own language server serves the code.

;;; Code:

(require 'emacspire-lang-registry)

(emacspire-lang-define "haskell"
  :files '("\\.hs\\'")
  :markers '("stack.yaml" "*.cabal")
  :modes '(haskell-mode)
  :packages '(haskell-mode)
  :servers '(("haskell-language-server-wrapper" "--lsp"))
  :run "runghc %f"
  :repl '("ghci")
  :test '(:project "cabal test"))

(emacspire-lang-define "clojure"
  :files '("\\.clj[sc]?\\'" "\\.edn\\'")
  :markers '("deps.edn" "project.clj")
  :modes '(clojure-mode)
  :packages '(clojure-mode)
  :servers '(("clojure-lsp"))
  :run "clojure %f"
  :repl '("clojure")
  :test '(:project "clojure -M:test"))

(emacspire-lang-define "elixir"
  :files '("\\.exs?\\'")
  :markers '("mix.exs")
  :modes '(elixir-mode)
  :packages '(elixir-mode)
  :servers '(("elixir-ls"))
  :run "elixir %f"
  :repl '("iex")
  :test '(:file "mix test %f" :project "mix test"))

(emacspire-lang-define "erlang"
  :files '("\\.erl\\'")
  :markers '("rebar.config")
  :modes '(erlang-mode)
  :packages '(erlang)
  :servers '(("erlang_ls"))
  :run "escript %f"
  :repl '("erl")
  :test '(:project "rebar3 eunit"))

(emacspire-lang-define "ocaml"
  :files '("\\.mli?\\'")
  :markers '("dune-project")
  :modes '(tuareg-mode)
  :packages '(tuareg)
  :servers '(("ocamllsp"))
  :run "ocaml %f"
  :repl '("utop" "ocaml")
  :test '(:project "dune test"))

(provide 'emacspire-functional)
;;; emacspire-functional.el ends here
