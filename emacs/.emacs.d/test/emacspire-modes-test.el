;;; emacspire-modes-test.el --- Start modes and crash recovery, in real child processes -*- lexical-binding: t; -*-

;;; Commentary:

;; Degraded mode, safe mode, a broken straight.el checkout, and crash recovery
;; are exercised by starting real Emacs processes on a copy of the tree.  A test
;; run never touches the repository's own var/ folder, because every child starts
;; with user-emacs-directory pointing at its copy.  Children that are meant to
;; run without the network set EMACSPIRE_SAFE, so a test can never clone.

;;; Code:

(require 'emacspire-test-helper)
(require 'emacspire-lang-registry)
(require 'emacspire-lang-registry)
(require 'emacspire-workspace)

;; A defvar without a value only applies inside its own file, so the variables
;; that the tests bind with let are declared here as special as well.
(defvar persp-state-default-file)
(defvar emacspire-packages-ready)

(defun emacspire-modes-test--copy-tree ()
  "Copy what a start needs into a fresh folder, and return its path."
  (let ((root (file-name-as-directory (emacspire-test-temp-dir))))
    (copy-directory (expand-file-name "emacspire" emacspire-test-root)
                    (expand-file-name "emacspire" root) t t t)
    (copy-directory (expand-file-name "templates" emacspire-test-root)
                    (expand-file-name "templates" root) t t t)
    (dolist (file '("init.el" "early-init.el" "config.yml"))
      (copy-file (expand-file-name file emacspire-test-root)
                 (expand-file-name file root) t))
    root))

(defun emacspire-modes-test--environment (safe)
  "Return the process environment for a child, with safe mode on when SAFE."
  (let ((rest (seq-remove (lambda (entry) (string-prefix-p "EMACSPIRE_SAFE=" entry))
                          process-environment)))
    (if safe (cons "EMACSPIRE_SAFE=1" rest) rest)))

(defconst emacspire-modes-test--modes-form
  "(message \"REPORT %S\" (list emacspire-bootstrap-state emacspire-packages-ready emacspire-safe-mode (featurep 'emacspire-theme) (featurep 'emacspire-org) (featurep 'emacspire-git) (mapcar #'car emacspire-module-errors) (mapcar #'car emacspire-runtime-errors)))"
  "Eval form that reports the start mode of a child process.")

(defconst emacspire-modes-test--crash-form
  "(message \"REPORT %S\" (list (emacspire-recovery-crash-count) (nth 1 (seq-find (lambda (row) (string-match-p \"recovery\" (format \"%s\" (car row)))) (emacspire-health-run)))))"
  "Eval form that reports the crash count and the recovery health status.")

(defun emacspire-modes-test--child (root safe form &rest args)
  "Start a child in ROOT with SAFE mode or not, run FORM after init, and return its report.
ARGS are extra command-line arguments placed before the init files."
  (let* ((default-directory root)
         (process-environment (emacspire-modes-test--environment safe))
         (output
          (with-temp-buffer
            (apply #'call-process "emacs" nil (list t t) nil
                   "-Q" "--batch"
                   "--eval" (format "(setq user-emacs-directory %S)" root)
                   (append args
                           (list "-l" "early-init.el" "-l" "init.el"
                                 "--eval" form)))
            (buffer-string))))
    (should (string-match "REPORT \\(.*\\)$" output))
    (read (match-string 1 output))))

(ert-deftest emacspire-modes-git-missing-starts-degraded ()
  (let* ((root (emacspire-modes-test--copy-tree))
         (report (emacspire-modes-test--child root nil emacspire-modes-test--modes-form
                                              "--eval" "(setq exec-path nil)")))
    ;; state, ready, safe, theme, org, git, module errors, runtime errors
    (should (eq 'degraded (nth 0 report)))
    (should-not (nth 1 report))
    (should-not (nth 2 report))
    (should (nth 3 report))
    (should (nth 4 report))
    (should-not (nth 5 report))
    (should-not (nth 6 report))
    (should-not (nth 7 report))))

(ert-deftest emacspire-modes-broken-checkout-starts-degraded ()
  (let* ((root (emacspire-modes-test--copy-tree))
         (checkout (expand-file-name "straight/repos/straight.el" root)))
    (make-directory checkout t)
    (let ((report (emacspire-modes-test--child root nil emacspire-modes-test--modes-form)))
      (should (eq 'degraded (nth 0 report)))
      (should-not (nth 1 report))
      (should-not (nth 5 report)))))

(ert-deftest emacspire-modes-safe-mode-loads-builtin-modules-only ()
  (let* ((root (emacspire-modes-test--copy-tree))
         (report (emacspire-modes-test--child root t emacspire-modes-test--modes-form)))
    (should-not (nth 0 report))
    (should (nth 2 report))
    (should (nth 3 report))
    (should (nth 4 report))
    (should-not (nth 5 report))
    (should-not (nth 6 report))))

(defun emacspire-modes-test--wait (predicate seconds)
  "Wait up to SECONDS for PREDICATE to return non-nil.  Return its value."
  (let ((deadline (+ (float-time) seconds)))
    (while (and (not (funcall predicate)) (< (float-time) deadline))
      (sleep-for 0.1))
    (funcall predicate)))

(defun emacspire-modes-test--start-child (root)
  "Start a safe-mode child that stays alive until it is killed, and return it."
  (let ((default-directory root)
        (process-environment (emacspire-modes-test--environment t)))
    (start-process "emacspire-crash-child" nil "emacs" "-Q" "--batch"
                   "--eval" (format "(setq user-emacs-directory %S)" root)
                   "-l" "early-init.el" "-l" "init.el"
                   "--eval" "(sleep-for 120)")))

(defun emacspire-modes-test--kill (process)
  "Kill PROCESS with SIGKILL, as a crash would, and wait until it has gone."
  (signal-process (process-id process) 'kill)
  (while (process-live-p process)
    (accept-process-output process 0.1)))

(defun emacspire-modes-test--read (file)
  "Return the text of FILE, or the empty string when it does not exist."
  (if (file-exists-p file)
      (with-temp-buffer (insert-file-contents file) (buffer-string))
    ""))

(defun emacspire-modes-test--crash-count (root)
  "Return the crash count recorded in ROOT's recovery folder."
  (let ((file (expand-file-name "var/recovery/crashes" root)))
    (if (file-exists-p file)
        (with-temp-buffer
          (insert-file-contents file)
          (string-to-number (string-trim (buffer-string))))
      0)))

(ert-deftest emacspire-modes-three-crashes-fail-health-and-a-clean-start-resets ()
  (let ((root (emacspire-modes-test--copy-tree)))
    ;; Start a child, let it record its marker, then kill it without a clean exit.
    (dotimes (_ 3)
      (let* ((child (emacspire-modes-test--start-child root))
             (marker (expand-file-name "var/recovery/running" root)))
        ;; Wait for this child's own marker: a marker left by the previous child
        ;; exists too, so a bare existence check would kill the child too soon.
        (should (emacspire-modes-test--wait
                 (lambda ()
                   (and (file-exists-p marker)
                        (equal (string-trim (emacspire-modes-test--read marker))
                               (number-to-string (process-id child)))))
                 20))
        (emacspire-modes-test--kill child)))
    ;; The next start notices the third death: three consecutive crashes.
    (let ((report (emacspire-modes-test--child root t emacspire-modes-test--crash-form)))
      (should (= 3 (nth 0 report)))
      (should (eq 'fail (nth 1 report))))
    (should (= 3 (emacspire-modes-test--crash-count root)))
    ;; A healthy start runs the startup hook, which resets the count.
    (let ((report (emacspire-modes-test--child
                   root t (format "(progn (run-hooks 'emacs-startup-hook) %s)"
                                  emacspire-modes-test--crash-form))))
      (should (= 0 (nth 0 report))))
    (should (= 0 (emacspire-modes-test--crash-count root)))))

(ert-deftest emacspire-modes-opening-a-file-in-a-fresh-process-selects-its-language ()
  "The language of a file opened at startup must be fully in effect.
This is the case that failed before: the mode was set before the language was
loaded, so its helpers were never switched on for that buffer."
  (let* ((root (emacspire-modes-test--copy-tree))
         (sample (expand-file-name "sample.c" root)))
    (with-temp-file sample (insert "int main(void) { return 0; }\n"))
    (let ((report (emacspire-modes-test--child
                   root t
                   (format "(progn (find-file %S) (message \"REPORT %%S\" (list major-mode (bound-and-true-p emacspire-lang-mode))))"
                           sample))))
      (should (equal '(c-mode t) report)))))

(ert-deftest emacspire-lang-remap-pairs-follow-grammar-availability ()
  (should (equal '((python-mode . python-ts-mode))
                 (emacspire-lang--remap-pairs '(python-mode python-ts-mode) t)))
  (should (equal '((python-ts-mode . python-mode))
                 (emacspire-lang--remap-pairs '(python-mode python-ts-mode) nil)))
  (should-not (emacspire-lang--remap-pairs '(typescript-ts-mode) t))
  (should-not (emacspire-lang--remap-pairs '(typescript-ts-mode) nil)))

(ert-deftest emacspire-lang-declaring-a-language-never-installs-packages ()
  (let ((emacspire-lang--table (copy-alist emacspire-lang--table))
        (emacspire-lang--status (copy-alist emacspire-lang--status))
        (emacspire-packages-ready t)
        (installed nil))
    (cl-letf (((symbol-function 'straight-use-package)
               (lambda (package) (push package installed))))
      (emacspire-lang-define "zz-declare" :modes '(zz-declare-mode) :packages '(zz-pkg))
      (should-not installed)
      (should (eq 'needs-packages (cdr (assoc "zz-declare" emacspire-lang--status))))
      (emacspire-lang-prepare "zz-declare")
      (should (equal '(zz-pkg) installed))
      (should (eq 'active (cdr (assoc "zz-declare" emacspire-lang--status)))))))

(ert-deftest emacspire-workspace-failed-restore-is-set-aside-and-defaults-are-created ()
  (let* ((dir (emacspire-test-temp-dir))
         (state (expand-file-name "persp-state" dir))
         (persp-state-default-file state))
    (with-temp-file state (insert "not a saved state"))
    (let ((emacspire-runtime-errors nil))
      (emacspire-workspace--start)
      (should-not (file-exists-p state))
      (should (file-exists-p (concat state ".broken")))
      (should (assoc "workspace-restore" emacspire-runtime-errors)))))

(ert-deftest emacspire-workspace-missing-state-setting-creates-defaults-without-error ()
  (let ((persp-state-default-file nil)
        (emacspire-runtime-errors nil))
    (emacspire-workspace--start)
    (should-not (assoc "workspace-restore" emacspire-runtime-errors))
    (should (assoc "workspace-defaults" emacspire-runtime-errors))))

(ert-deftest emacspire-modes-safe-mode-keeps-the-built-in-editing-defaults ()
  "Safe mode has no packages, but the built-in defaults must still be in effect."
  (let* ((root (emacspire-modes-test--copy-tree))
         (report (emacspire-modes-test--child
                  root t
                  "(message \"REPORT %S\" (list save-place-mode (and (memq 'emacspire-defaults--trim-on-save before-save-hook) t)))")))
    (should (equal '(t t) report))))

(provide 'emacspire-modes-test)
;;; emacspire-modes-test.el ends here
