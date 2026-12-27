;;; emacspire-state-test.el --- Emacs state files are kept under var/ -*- lexical-binding: t; -*-

;;; Commentary:

;; Stock Emacs keeps some state under user-emacs-directory, which is the config
;; folder itself.  init.el points each of those into var/.  This test starts a
;; real safe-mode Emacs on a copy of the tree, loads the libraries that own the
;; variables, and reports where each one points.  Loading the libraries after
;; init matters: it proves a library's own default cannot win over the redirect.
;; The child runs in a copy, so a test never touches the repository's var/.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'emacspire-test-helper)

(defconst emacspire-state-test--variables
  '(save-place-file project-list-file bookmark-default-file
    transient-history-file transient-levels-file transient-values-file
    eshell-directory-name url-configuration-directory
    tramp-persistency-file-name)
  "The variables that init.el redirects into var/.")

(defconst emacspire-state-test--form
  (format (concat "(progn (dolist (lib '(saveplace project bookmark transient "
                  "esh-mode url tramp)) (require lib nil t)) "
                  "(message \"REPORT %%S\" (mapcar (lambda (v) "
                  "(cons v (and (boundp v) (symbol-value v)))) '%S)))")
          emacspire-state-test--variables)
  "Eval form that loads each owning library, then reports every redirected value.")

(defun emacspire-state-test--copy-tree ()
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

(defun emacspire-state-test--report (root)
  "Start a safe-mode child on ROOT, and return the alist of redirected values."
  (let* ((default-directory root)
         (process-environment
          (cons "EMACSPIRE_SAFE=1"
                (seq-remove (lambda (entry) (string-prefix-p "EMACSPIRE_SAFE=" entry))
                            process-environment)))
         (output
          (with-temp-buffer
            (call-process "emacs" nil (list t t) nil
                          "-Q" "--batch"
                          "--eval" (format "(setq user-emacs-directory %S)" root)
                          "-l" "early-init.el" "-l" "init.el"
                          "--eval" emacspire-state-test--form)
            (buffer-string))))
    (should (string-match "REPORT \\(.*\\)$" output))
    (read (match-string 1 output))))

(ert-deftest emacspire-state-files-are-redirected-into-var ()
  "Each state file Emacs would keep in the config folder points into var/ instead."
  (let* ((root (emacspire-state-test--copy-tree))
         (var (expand-file-name "var/" root))
         (report (emacspire-state-test--report root)))
    (should (equal emacspire-state-test--variables (mapcar #'car report)))
    (dolist (entry report)
      (should (stringp (cdr entry)))
      (should (string-prefix-p var (expand-file-name (cdr entry)))))))

(ert-deftest emacspire-state-directories-exist-before-anything-writes ()
  "The folders that hold redirected state are created at start."
  (let ((root (emacspire-state-test--copy-tree)))
    (emacspire-state-test--report root)
    (dolist (dir '("transient/" "eshell/" "url/"))
      (should (file-directory-p (expand-file-name dir (expand-file-name "var/" root)))))))

(provide 'emacspire-state-test)
;;; emacspire-state-test.el ends here
