;;; emacspire-spelling-real-test.el --- Flyspell against a real hunspell -*- lexical-binding: t; -*-

;;; Commentary:

;; These tests run a real spell checker, so they depend on what is installed.
;; They are opt-in: without EMACSPIRE_REAL_TOOL_TESTS they are skipped, and the
;; normal suite never starts a checker.  With it set, they run and fail, rather
;; than skip, when hunspell or its en_US dictionary is missing, so a job that
;; asks for them cannot pass silently.
;;
;;   EMACSPIRE_REAL_TOOL_TESTS=1 ./scripts/check.sh
;;
;; The main test reproduces the unset-LANG failure: hunspell with no LANG names
;; no dictionary, so Flyspell cannot start.  The module sets a locale only while
;; Flyspell starts, and that is what the test checks.

;;; Code:

(require 'emacspire-test-helper)
(require 'emacspire-spelling)

;; Loading ispell defines these variables as special, so the let-bindings
;; below are dynamic.  A bare (defvar x) at top level would not do: it lasts
;; only for its own form, so the binding would stay lexical and Flyspell would
;; never see it.
(require 'ispell)

(defun emacspire-spelling-real--opted-in-p ()
  "Non-nil when the real-tool tests were requested."
  (and (getenv "EMACSPIRE_REAL_TOOL_TESTS") t))

(defun emacspire-spelling-real--without-lang ()
  "Return `process-environment' with every LANG entry removed."
  (cl-remove-if (lambda (s) (string-prefix-p "LANG=" s)) process-environment))

(defun emacspire-spelling-real--stop-checker ()
  "Stop any Ispell process a test left running."
  (when-let ((proc (get-process "ispell")))
    (delete-process proc)))

(ert-deftest emacspire-spelling-real-hunspell-lists-en-us ()
  (skip-unless (emacspire-spelling-real--opted-in-p))
  (let ((program (executable-find "hunspell")))
    (should program)
    (should (emacspire-spelling--dictionary-installed-p program "en_US"))))

(ert-deftest emacspire-spelling-real-flyspell-starts-hunspell-with-lang-unset ()
  (skip-unless (emacspire-spelling-real--opted-in-p))
  (let* ((program (executable-find "hunspell"))
         (ispell-program-name program)
         (ispell-dictionary "en_US")
         (process-environment (emacspire-spelling-real--without-lang))
         (text-mode-hook nil)
         (prog-mode-hook nil)
         (buffer (generate-new-buffer "emacspire-spelling-real")))
    (should program)
    (should-not (getenv "LANG"))
    (unwind-protect
        (let ((env-before process-environment))
          (with-current-buffer buffer
            (text-mode)
            (insert "This is a mispeling test.")
            ;; The module's own path: its locale is given only while Flyspell starts.
            (emacspire-spelling--text-on)
            (flyspell-buffer)
            (should (cl-some (lambda (o) (overlay-get o 'flyspell-overlay))
                             (overlays-in (point-min) (point-max)))))
          ;; The locale did not leak: the environment is exactly as it was.
          (should (equal env-before process-environment)))
      (kill-buffer buffer)
      (emacspire-spelling-real--stop-checker))))

(provide 'emacspire-spelling-real-test)
;;; emacspire-spelling-real-test.el ends here
