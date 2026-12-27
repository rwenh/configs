;;; emacspire-devops.el --- Docker, Kubernetes and Terraform from Emacs -*- lexical-binding: t; -*-

;;; Commentary:

;; This module loads at startup on purpose, and is not autoloaded: its exit hook removes
;; a saved Terraform plan that was never applied, so that no secrets stay on disk.  The
;; hook must run in every session, including one that never uses devops.

;; Docker and Kubernetes come from their own packages, installed the first time
;; they are used.  Terraform runs through `compile', from the project root.
;; Anything that changes real infrastructure, or deletes Docker data, asks first.
;; Each feature is switched by a devops.* setting.

;;; Code:

(require 'subr-x)
(require 'emacspire-kernel)
(require 'emacspire-config)
(require 'emacspire-project)
(require 'emacspire-lang-core)

(defvar emacspire-packages-ready)
(defvar compilation-finish-functions)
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

(defconst emacspire-devops--plan-file "emacspire.tfplan"
  "Name of the saved Terraform plan, written in the project root.")

(defvar emacspire-devops--plan-path nil
  "Absolute path of the plan this module wrote and has not yet removed.")

(defvar emacspire-devops--steps nil
  "Alist of (BUFFER . STEP) for the Terraform commands this module started.
STEP is `plan' or `apply'.")

(defun emacspire-devops--start (step command)
  "Run COMMAND, the Terraform step STEP, in the project root.
Remember its buffer, so `emacspire-devops--on-finish' can tell the step."
  (push (cons (emacspire-lang-compile command) step) emacspire-devops--steps))

(defun emacspire-devops--discard-plan ()
  "Delete the plan file this module wrote, when it is still there."
  (when emacspire-devops--plan-path
    (when (file-exists-p emacspire-devops--plan-path)
      (delete-file emacspire-devops--plan-path))
    (setq emacspire-devops--plan-path nil)))

(defun emacspire-devops--confirm-apply ()
  "Ask whether to apply the plan that has just finished, and apply it when yes."
  (if (yes-or-no-p "Apply the plan shown in the plan buffer?  This changes real infrastructure. ")
      (emacspire-devops--start
       'apply (format "terraform apply -input=false %s"
                      (shell-quote-argument emacspire-devops--plan-file)))
    (emacspire-devops--discard-plan)
    (message "emacspire: apply cancelled; the plan was discarded")))

(defun emacspire-devops--on-finish (buffer status)
  "Carry on with a Terraform step this module started, once BUFFER has finished.
A finished plan asks before anything is applied.  A failed plan is discarded.
An apply always removes the plan file, whatever its outcome."
  (let ((step (cdr (assq buffer emacspire-devops--steps))))
    (when step
      (setq emacspire-devops--steps (assq-delete-all buffer emacspire-devops--steps))
      (pcase step
        ('plan (if (string-prefix-p "finished" status)
                   ;; Ask from a clean context, not from inside the process filter.
                   (run-at-time 0 nil #'emacspire-devops--confirm-apply)
                 (emacspire-devops--discard-plan)
                 (message "emacspire: the plan did not finish; nothing was applied")))
        ('apply (emacspire-devops--discard-plan)
                (message "emacspire: terraform apply %s" (string-trim status)))))))

(defun emacspire-devops--on-exit ()
  "Remove a saved plan that was never applied, so no secrets stay on disk."
  (emacspire-guard "terraform plan cleanup"
    (emacspire-devops--discard-plan)))

(add-hook 'compilation-finish-functions #'emacspire-devops--on-finish)
(add-hook 'kill-emacs-hook #'emacspire-devops--on-exit)

(defun emacspire-devops-terraform-apply ()
  "Plan into a file, show the plan, and apply that exact file on confirmation.
The plan itself changes nothing.  Nothing is applied until the plan has
finished and you answer the question in the minibuffer.  A plan that fails
or is refused leaves no file behind; the saved plan is removed once the
apply ends."
  (interactive)
  (emacspire-devops--require-setting "devops.terraform-enable")
  (setq emacspire-devops--plan-path
        (expand-file-name emacspire-devops--plan-file
                          (or (emacspire-project-root) default-directory)))
  (emacspire-devops--start
   'plan (format "terraform plan -input=false -out=%s"
                 (shell-quote-argument emacspire-devops--plan-file))))

(provide 'emacspire-devops)
;;; emacspire-devops.el ends here
