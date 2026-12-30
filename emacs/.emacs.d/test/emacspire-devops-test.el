;;; emacspire-devops-test.el --- Terraform apply plans first and asks second -*- lexical-binding: t; -*-

;;; Code:

(require 'emacspire-test-helper)
(require 'emacspire-config)
(require 'emacspire-devops)

(defmacro emacspire-devops-test--sandbox (commands &rest body)
  "Run BODY with Terraform commands recorded into the variable COMMANDS, not run.
The state folder is a fresh temporary folder, so no plan touches the real var/.
Each recorded command gets a fresh buffer, and `run-at-time' calls its function
at once, so the whole flow runs synchronously."
  (declare (indent 1))
  `(let ((,commands nil)
         (emacspire-var-directory (file-name-as-directory (emacspire-test-temp-dir)))
         (emacspire-devops--steps nil)
         (emacspire-devops--plan-path nil))
     (cl-letf (((symbol-function 'emacspire-lang-compile)
                (lambda (command)
                  (setq ,commands (append ,commands (list command)))
                  (generate-new-buffer " *fake terraform*")))
               ((symbol-function 'run-at-time)
                (lambda (_secs _repeat function &rest args)
                  (apply function args))))
       ,@body)))

(defun emacspire-devops-test--dir ()
  "Return a fresh temporary project directory, with a trailing slash."
  (file-name-as-directory (emacspire-test-temp-dir)))

(defun emacspire-devops-test--current-buffer ()
  "Return the buffer of the Terraform step that is waiting to finish."
  (car (car emacspire-devops--steps)))

(ert-deftest emacspire-devops-apply-starts-with-a-plan-and-asks-nothing ()
  (let ((default-directory (emacspire-devops-test--dir)))
    (emacspire-devops-test--sandbox commands
      (cl-letf (((symbol-function 'yes-or-no-p)
                 (lambda (_prompt) (ert-fail "asked before the plan finished"))))
        (emacspire-devops-terraform-apply))
      (should (= 1 (length commands)))
      (should (string-prefix-p "terraform plan" (car commands)))
      (should (string-match-p "-out=" (car commands))))))

(ert-deftest emacspire-devops-plan-is-written-under-var-not-the-project ()
  (let ((default-directory (emacspire-devops-test--dir)))
    (emacspire-devops-test--sandbox commands
      (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_prompt) nil)))
        (emacspire-devops-terraform-apply))
      (should (string-prefix-p (expand-file-name "devops/" emacspire-var-directory)
                               emacspire-devops--plan-path))
      (should-not (string-prefix-p default-directory emacspire-devops--plan-path)))))

(ert-deftest emacspire-devops-apply-runs-only-after-a-confirmed-plan ()
  (let ((default-directory (emacspire-devops-test--dir))
        (asked 0))
    (emacspire-devops-test--sandbox commands
      (cl-letf (((symbol-function 'yes-or-no-p)
                 (lambda (_prompt) (cl-incf asked) t)))
        (emacspire-devops-terraform-apply)
        (let ((plan emacspire-devops--plan-path))
          (write-region "plan" nil plan)
          (emacspire-devops--on-finish (emacspire-devops-test--current-buffer) "finished\n")
          (should (= 1 asked))
          (should (= 2 (length commands)))
          (should (string-prefix-p "terraform apply -input=false " (cadr commands)))
          (should (string-match-p (regexp-quote plan) (cadr commands)))
          (should (file-exists-p plan))
          (emacspire-devops--on-finish (emacspire-devops-test--current-buffer) "finished\n")
          (should-not (file-exists-p plan)))))))

(ert-deftest emacspire-devops-declining-discards-the-plan-and-applies-nothing ()
  (let ((default-directory (emacspire-devops-test--dir)))
    (emacspire-devops-test--sandbox commands
      (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_prompt) nil)))
        (emacspire-devops-terraform-apply)
        (let ((plan emacspire-devops--plan-path))
          (write-region "plan" nil plan)
          (emacspire-devops--on-finish (emacspire-devops-test--current-buffer) "finished\n")
          (should (= 1 (length commands)))
          (should-not (file-exists-p plan))
          (should-not emacspire-devops--steps))))))

(ert-deftest emacspire-devops-quitting-at-the-question-discards-the-plan ()
  "A quit (C-g) at the apply question must not leave the plan on disk."
  (let ((default-directory (emacspire-devops-test--dir)))
    (emacspire-devops-test--sandbox commands
      (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_prompt) (signal 'quit nil))))
        (emacspire-devops-terraform-apply)
        (let ((plan emacspire-devops--plan-path))
          (write-region "plan" nil plan)
          (condition-case nil
              (emacspire-devops--on-finish (emacspire-devops-test--current-buffer)
                                           "finished\n")
            (quit nil))
          (should (= 1 (length commands)))
          (should-not (file-exists-p plan)))))))

(ert-deftest emacspire-devops-failed-plan-asks-nothing-and-leaves-no-file ()
  (let ((default-directory (emacspire-devops-test--dir)))
    (emacspire-devops-test--sandbox commands
      (cl-letf (((symbol-function 'yes-or-no-p)
                 (lambda (_prompt) (ert-fail "asked after a failed plan"))))
        (emacspire-devops-terraform-apply)
        (let ((plan emacspire-devops--plan-path))
          (write-region "plan" nil plan)
          (emacspire-devops--on-finish (emacspire-devops-test--current-buffer)
                                       "exited abnormally with code 1\n")
          (should (= 1 (length commands)))
          (should-not (file-exists-p plan)))))))

(ert-deftest emacspire-devops-apply-removes-the-plan-even-when-it-fails ()
  (let ((default-directory (emacspire-devops-test--dir)))
    (emacspire-devops-test--sandbox commands
      (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_prompt) t)))
        (emacspire-devops-terraform-apply)
        (let ((plan emacspire-devops--plan-path))
          (write-region "plan" nil plan)
          (emacspire-devops--on-finish (emacspire-devops-test--current-buffer) "finished\n")
          (emacspire-devops--on-finish (emacspire-devops-test--current-buffer)
                                       "exited abnormally with code 1\n")
          (should (= 2 (length commands)))
          (should-not (file-exists-p plan)))))))

(ert-deftest emacspire-devops-sweep-removes-leftover-plans-and-keeps-other-files ()
  (let* ((var (file-name-as-directory (emacspire-test-temp-dir)))
         (emacspire-var-directory var)
         (dir (expand-file-name "devops/" var)))
    (make-directory dir t)
    (write-region "old" nil (expand-file-name "pending.tfplan" dir))
    (write-region "keep" nil (expand-file-name "notes.txt" dir))
    (emacspire-devops--sweep-stale-plans)
    (should-not (file-exists-p (expand-file-name "pending.tfplan" dir)))
    (should (file-exists-p (expand-file-name "notes.txt" dir)))))

(ert-deftest emacspire-devops-sweep-does-nothing-without-a-plan-folder ()
  (let ((emacspire-var-directory (file-name-as-directory (emacspire-test-temp-dir))))
    (should-not (file-directory-p (expand-file-name "devops/" emacspire-var-directory)))
    (emacspire-devops--sweep-stale-plans)
    (should-not (file-directory-p (expand-file-name "devops/" emacspire-var-directory)))))

(ert-deftest emacspire-devops-apply-refuses-when-terraform-is-off ()
  (let* ((file (emacspire-test-write-file "devops:\n  terraform-enable: false\n"))
         (emacspire-config--current (emacspire-config-build file)))
    (unwind-protect
        (emacspire-devops-test--sandbox commands
          (should-error (emacspire-devops-terraform-apply) :type 'user-error)
          (should-not commands))
      (delete-file file))))

(ert-deftest emacspire-audit-terraform-apply-applies-a-saved-plan ()
  (require 'emacspire-devops)
  (let ((default-directory (emacspire-devops-test--dir))
        (commands nil))
    (let ((emacspire-var-directory (file-name-as-directory (emacspire-test-temp-dir))))
      (cl-letf (((symbol-function 'emacspire-lang-compile)
                 (lambda (command)
                   (push command commands)
                   (generate-new-buffer " *audit terraform*")))
                ((symbol-function 'yes-or-no-p) (lambda (_prompt) t))
                ((symbol-function 'run-at-time)
                 (lambda (_secs _repeat function &rest args) (apply function args))))
        (let ((emacspire-devops--steps nil)
              (emacspire-devops--plan-path nil))
          (emacspire-devops-terraform-apply)
          (emacspire-devops--on-finish (car (car emacspire-devops--steps)) "finished\n"))))
    (setq commands (reverse commands))
    (should (= 2 (length commands)))
    (should (string-match-p "terraform plan -input=false -out=" (nth 0 commands)))
    (should (string-prefix-p "terraform apply -input=false " (nth 1 commands)))))

(provide 'emacspire-devops-test)
;;; emacspire-devops-test.el ends here
