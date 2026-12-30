;;; emacspire-devops.el --- Docker, Kubernetes and Terraform from Emacs -*- lexical-binding: t; -*-

;;; Commentary:

;; This module loads at startup on purpose, and is not autoloaded: its exit hook removes
;; a saved Terraform plan that was never applied, so that no secrets stay on disk.  The
;; hook must run in every session, including one that never uses devops.

;; Docker and Kubernetes come from their own packages, installed the first time
;; they are used.  Terraform runs through `compile', from the project root.
;; Anything that changes real infrastructure, or deletes Docker data, asks first.
;; Each feature is switched by a devops.* setting.
;;
;; A saved plan can hold secret values, so it is written under var/devops/, never
;; into a project folder.  It is removed when the apply ends, when the apply is
;; declined or quit, at exit, and at the next start if a crash left one behind.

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

(defconst emacspire-devops--plan-name "pending.tfplan"
  "File name of the saved Terraform plan.")

(defun emacspire-devops--plan-directory ()
  "Return the folder under var/ that holds saved Terraform plans."
  (expand-file-name "devops/" emacspire-var-directory))

(defun emacspire-devops--new-plan-path ()
  "Return the absolute path of the plan the next plan step writes."
  (expand-file-name emacspire-devops--plan-name (emacspire-devops--plan-directory)))

(defun emacspire-devops--sweep-stale-plans ()
  "Delete plans left by an earlier session that did not finish cleanly.
A plan is normally removed at exit, when declined, and after an apply, so a
plan still here came from a crash.  A second Emacs that starts while one plan
is pending removes it too; its apply then fails safely, because Terraform
refuses a missing plan file.  Never signals."
  (emacspire-guard "terraform plan sweep"
    (let ((dir (emacspire-devops--plan-directory)))
      (when (file-directory-p dir)
        (dolist (file (directory-files dir t "\\.tfplan\\'" t))
          (emacspire-guard "terraform plan sweep"
            (delete-file file)))))))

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
  "Ask whether to apply the plan that has just finished, and apply it when yes.
Declining, or quitting at the question, discards the plan.  The plan is kept
only when the apply has started, because its step then removes the file."
  (let ((started nil))
    (unwind-protect
        (when (yes-or-no-p "Apply the plan shown in the plan buffer?  This changes real infrastructure. ")
          (emacspire-devops--start
           'apply (format "terraform apply -input=false %s"
                          (shell-quote-argument emacspire-devops--plan-path)))
          (setq started t))
      (unless started
        (emacspire-devops--discard-plan)
        (message "emacspire: apply cancelled; the plan was discarded")))))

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
(emacspire-devops--sweep-stale-plans)

(defun emacspire-devops-terraform-apply ()
  "Plan into a file, show the plan, and apply that exact file on confirmation.
The plan itself changes nothing.  Nothing is applied until the plan has
finished and you answer the question in the minibuffer.  A plan that fails
or is refused leaves no file behind; the saved plan is removed once the
apply ends."
  (interactive)
  (emacspire-devops--require-setting "devops.terraform-enable")
  (let ((path (emacspire-devops--new-plan-path)))
    (make-directory (file-name-directory path) t)
    (setq emacspire-devops--plan-path path)
    (emacspire-devops--start
     'plan (format "terraform plan -input=false -out=%s"
                   (shell-quote-argument path)))))

(provide 'emacspire-devops)
;;; emacspire-devops.el ends here
