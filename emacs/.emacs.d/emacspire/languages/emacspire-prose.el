;;; emacspire-prose.el --- Markdown, YAML, and TOML -*- lexical-binding: t; -*-

;;; Commentary:

;; Prose and configuration.  Markdown comes from markdown-mode, installed when a
;; Markdown file opens.  YAML and TOML use their built-in tree-sitter modes where
;; available.

;;; Code:

(require 'emacspire-lang-registry)

(emacspire-lang-define "prose"
  :files '("\\.md\\'" "\\.markdown\\'" "\\.ya?ml\\'" "\\.toml\\'")
  :modes '(markdown-mode yaml-ts-mode toml-ts-mode)
  :packages '(markdown-mode))

(provide 'emacspire-prose)
;;; emacspire-prose.el ends here
