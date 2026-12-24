;;; emacspire-terraform.el --- Terraform: terraform-mode, terraform-ls and validate -*- lexical-binding: t; -*-

;;; Commentary:

;; Terraform comes from terraform-mode, with terraform-ls serving the code.
;; `terraform validate' checks a file's configuration.

;;; Code:

(require 'emacspire-lang-registry)

(emacspire-lang-define "terraform"
  :modes '(terraform-mode)
  :packages '(terraform-mode)
  :servers '(("terraform-ls" "serve"))
  :run "terraform validate")

(provide 'emacspire-terraform)
;;; emacspire-terraform.el ends here
