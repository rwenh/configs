;;; emacspire-rust.el --- Rust: cargo, rust-analyzer and tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Rust uses rust-mode, or rust-ts-mode when its grammar is installed.
;; rust-analyzer serves the code.  Cargo runs the program and the tests.

;;; Code:

(require 'emacspire-lang-registry)

(emacspire-lang-define "rust"
  :files '("\\.rs\\'")
  :markers '("Cargo.toml")
  :modes '(rust-mode rust-ts-mode)
  :grammar 'rust
  :packages '(rust-mode)
  :servers '(("rust-analyzer"))
  :run "cargo run"
  :repl '("evcxr")
  :test '(:file "cargo test" :project "cargo test" :point "cargo test %s"))

(provide 'emacspire-rust)
;;; emacspire-rust.el ends here
