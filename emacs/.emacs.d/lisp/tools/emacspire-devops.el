;;; emacspire-devops.el --- Docker, Kubernetes and Terraform from Emacs -*- lexical-binding: t; -*-

;;; Commentary:

;; Docker and Kubernetes come from their own packages, installed the first time
;; they are used.  Terraform runs through `compile', from the project root.
;; Anything that changes real infrastructure, or deletes Docker data, asks first.
;; Each feature is switched by a devops.* setting.

;;; Code:

(require 'emacspire-config)
(require 'emacspire-lang-registry)

(defvar emacspire-packages-ready)
(declare-function straight-use-package "straight")

(defun emacspire-devops--ensure (package)
  "Install PACKAGE, and load it, the first time it is needed."
  (unless (featurep package)
    (unless (and (boundp 'emacspire-packages-ready) emacspire-packages-ready)
      (user-error "Packages are not ready: see M-x emacspire-health-show"))
    (straight-use-package package)
    (require package)))

(defun emacspire-devops--require-setting (key)
  "Stop with a clear message unless the devops setting KEY is on."
  (unless (emacspire-config-get key t)
    (user-error "This feature is off (%s in config.yml)" key)))

(defun emacspire-devops-docker ()
  "Open the Docker interface."
  (interactive)
  (emacspire-devops--require-setting "devops.docker-enable")
  (emacspire-devops--ensure 'docker)
  (call-interactively 'docker))

(defun emacspire-devops-kubernetes ()
  "Open the Kubernetes interface, through kubel."
  (interactive)
  (emacspire-devops--require-setting "devops.kubernetes-enable")
  (emacspire-devops--ensure 'kubel)
  (call-interactively 'kubel))

(defun emacspire-devops-docker-prune ()
  "Remove stopped containers, unused networks and dangling images, after asking."
  (interactive)
  (emacspire-devops--require-setting "devops.docker-enable")
  (when (yes-or-no-p "Remove stopped containers, unused networks and images? ")
    (emacspire-lang-compile "docker system prune -f")))

(defun emacspire-devops--terraform (command)
  "Run the Terraform COMMAND from the project root."
  (emacspire-devops--require-setting "devops.terraform-enable")
  (emacspire-lang-compile command))

(defun emacspire-devops-terraform-plan ()
  "Show what Terraform would change.  Changes nothing."
  (interactive)
  (emacspire-devops--terraform "terraform plan"))

(defun emacspire-devops-terraform-validate ()
  "Check the Terraform configuration.  Changes nothing."
  (interactive)
  (emacspire-devops--terraform "terraform validate"))

(defun emacspire-devops-terraform-apply ()
  "Plan, then apply that exact plan, after asking.
Terraform's own apply waits for a typed \"yes\", and the compile buffer cannot
answer it, so the command hangs.  The plan is saved to a file and applied from
that file, which needs no answer.  A saved plan can hold secret values, so the
file is removed afterwards, whether or not the apply succeeded."
  (interactive)
  (when (yes-or-no-p "Apply the Terraform plan?  This changes real infrastructure. ")
    (emacspire-devops--terraform
     "terraform plan -input=false -out=emacspire.tfplan && terraform apply -input=false emacspire.tfplan; status=$?; rm -f emacspire.tfplan; exit $status")))

(provide 'emacspire-devops)
;;; emacspire-devops.el ends here
