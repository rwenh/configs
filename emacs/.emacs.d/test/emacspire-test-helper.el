;;; emacspire-test-helper.el --- Shared setup for emacspire tests -*- lexical-binding: t; -*-

;;; Commentary:
;; Loaded first by every test file, and by scripts/check.sh.  It puts every
;; emacspire/ directory on `load-path' and provides helpers that keep tests from
;; touching the real configuration or the real environment.

;;; Code:

(require 'ert)
(require 'cl-lib)

(defconst emacspire-test-root
  (file-name-directory
   (directory-file-name
    (file-name-directory (or load-file-name buffer-file-name))))
  "Absolute path of the emacspire repository root.")

(dolist (sub '("kernel" "core" "ui" "editing" "completion" "ide" "tools" "workflows"
               "languages" "keys" "inspect"))
  (add-to-list 'load-path (expand-file-name (concat "emacspire/" sub) emacspire-test-root) t))

(load (expand-file-name "test/emacspire-test-stubs.el" emacspire-test-root) nil t)

(defmacro emacspire-test-with-environment (env &rest body)
  "Run BODY with EMACSPIRE_ENV set to ENV, or to nothing when ENV is nil.
The host's own environment variables are cleared as well, so the result
does not depend on the machine running the tests."
  (declare (indent 1))
  `(let ((process-environment
          (cons (concat "EMACSPIRE_ENV=" (or ,env ""))
                (cons "EMACS_ENVIRONMENT=" process-environment))))
     ,@body))

(defun emacspire-test-write-file (text)
  "Write TEXT to a fresh temporary file and return its path."
  (make-temp-file "emacspire-test" nil ".yml" text))

(defun emacspire-test-temp-dir ()
  "Create a fresh temporary directory and return its path."
  (make-temp-file "emacspire-test-dir" t))

(defun emacspire-test-load-languages ()
  "Load every language declaration, so the routing table holds all of them.
The registry itself is skipped: it is loaded by each language file."
  (dolist (file (directory-files (expand-file-name "emacspire/languages" emacspire-test-root)
                                 t "\\`emacspire-.*\\.el\\'"))
    (unless (string-match-p "registry" file)
      (load file nil t))))

(provide 'emacspire-test-helper)
;;; emacspire-test-helper.el ends here
