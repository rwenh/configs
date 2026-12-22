;;; emacspire-prose.el --- Markdown, YAML, TOML, and Terraform -*- lexical-binding: t; -*-

;;; Commentary:

;; Prose and configuration.  Markdown comes from markdown-mode, installed when a
;; Markdown file opens.  YAML and TOML use their built-in tree-sitter modes where
;; available.  Terraform comes from terraform-mode, with terraform-ls serving the
;; code.  `terraform validate' checks a file's configuration.

;;; Code:

(require 'emacspire-lang-registry)

(emacspire-lang-define "prose"
  :modes '(markdown-mode yaml-ts-mode toml-ts-mode)
  :packages '(markdown-mode))

(emacspire-lang-define "terraform"
  :modes '(terraform-mode)
  :packages '(terraform-mode)
  :servers '(("terraform-ls" "serve"))
  :run "terraform validate")

(provide 'emacspire-prose)
;;; emacspire-prose.el ends here
