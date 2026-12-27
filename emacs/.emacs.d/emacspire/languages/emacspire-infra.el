;;; emacspire-infra.el --- Terraform: infrastructure as code: terraform-mode, terraform-ls and validate -*- lexical-binding: t; -*-

;;; Commentary:

;; Terraform comes from terraform-mode, with terraform-ls serving the code.
;; `terraform validate' checks a file's configuration.

;;; Code:

(require 'emacspire-lang-registry)

(emacspire-lang-define "terraform"
  :files '("\\.tf\\'")
  :markers '("main.tf")
  :modes '(terraform-mode)
  :packages '(terraform-mode)
  :servers '(("terraform-ls" "serve"))
  :run "terraform validate")

(provide 'emacspire-infra)
;;; emacspire-infra.el ends here
