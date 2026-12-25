;;; emacspire-rules-test.el --- Project rules the code must keep -*- lexical-binding: t; -*-

;;; Commentary:

;; Rules that can be checked mechanically are checked on every run here, so a
;; change that breaks one fails the gate rather than waiting for a review.

;;; Code:

(require 'emacspire-test-helper)
(require 'emacspire-config)
(require 'cl-lib)

(defconst emacspire-rules-test--triggers
  '(:demand :hook :commands :bind :bind-keymap :after)
  "Keywords that tell use-package how a package is started.")

(defvar emacspire-rules-test--missing nil
  "The use-package forms found without a trigger, as FILE:PACKAGE strings.")

(defun emacspire-rules-test--scan (form file)
  "Record in `emacspire-rules-test--missing' the use-package forms inside FORM."
  (when (consp form)
    (when (and (eq (car form) 'use-package)
               (cadr form)
               (not (cl-some (lambda (key) (memq key (cddr form)))
                             emacspire-rules-test--triggers)))
      (push (format "%s:%s" (file-name-nondirectory file) (cadr form))
            emacspire-rules-test--missing))
    (let ((tail form))
      (while (consp tail)
        (emacspire-rules-test--scan (car tail) file)
        (setq tail (cdr tail))))))

(ert-deftest emacspire-rules-every-use-package-names-how-it-starts ()
  (let ((emacspire-rules-test--missing nil))
    (dolist (file (directory-files-recursively
                   (expand-file-name "lisp" emacspire-test-root) "\\.el\\'"))
      (with-temp-buffer
        (insert-file-contents file)
        (goto-char (point-min))
        (condition-case nil
            (while t
              (emacspire-rules-test--scan (read (current-buffer)) file))
          (end-of-file nil))))
    (should-not emacspire-rules-test--missing)))

(defun emacspire-rules-test--lisp-files ()
  "Return every Emacs Lisp file under lisp/."
  (directory-files-recursively (expand-file-name "lisp" emacspire-test-root) "\\.el\\'"))

(defun emacspire-rules-test--matches (regexp)
  "Return FILE:LINE for each line of the sources that matches REGEXP."
  (let (hits)
    (dolist (file (emacspire-rules-test--lisp-files))
      (with-temp-buffer
        (insert-file-contents file)
        (goto-char (point-min))
        (while (re-search-forward regexp nil t)
          (push (format "%s:%d" (file-name-nondirectory file) (line-number-at-pos))
                hits))))
    (nreverse hits)))

(ert-deftest emacspire-rules-no-error-is-silently-swallowed ()
  (should-not (emacspire-rules-test--matches
               "ignore-errors\\|(error nil)\\|(user-error nil)\\|condition-case [a-z-]* nil$")))

(ert-deftest emacspire-rules-settings-live-in-config-yml ()
  "Only the location of config.yml is set outside it."
  (let (defined)
    (dolist (file (emacspire-rules-test--lisp-files))
      (with-temp-buffer
        (insert-file-contents file)
        (goto-char (point-min))
        (while (re-search-forward "^(defcustom \\([^ \n]+\\)" nil t)
          (push (format "%s:%s" (file-name-nondirectory file) (match-string 1))
                defined))))
    (should (equal '("emacspire-config.el:emacspire-config-file") defined))))

(ert-deftest emacspire-rules-every-environment-override-is-declared ()
  (let (keys)
    (dolist (file (emacspire-rules-test--lisp-files))
      (with-temp-buffer
        (insert-file-contents file)
        (goto-char (point-min))
        (while (re-search-forward "emacspire-config-env-get \"\\([^\"]+\\)\"" nil t)
          (push (match-string 1) keys))))
    (should-not (cl-remove-if (lambda (key) (assoc key emacspire-config-environment-keys))
                              (delete-dups keys)))))

(defconst emacspire-rules-test--load-time-debt
  '("emacspire-completion.el" "emacspire-snippets.el" "emacspire-editing.el"
    "emacspire-format.el" "emacspire-lsp.el" "emacspire-terminal.el"
    "emacspire-dashboard.el" "emacspire-modeline-doom.el" "emacspire-workspace.el")
  "Modules that read a setting when they load and have no reload handler yet.
Each must register a reload handler and leave this list.  The test fails when a
module on this list is already fixed, so the list only shrinks.")

(defun emacspire-rules-test--reads-setting-p (form)
  "Non-nil when FORM reads a setting outside any function."
  (cond ((not (consp form)) nil)
        ((memq (car form) '(lambda closure defun defmacro defsubst)) nil)
        ((memq (car form) '(emacspire-config-get emacspire-config-env-get
                            emacspire-config-children))
         t)
        (t (or (emacspire-rules-test--reads-setting-p (car form))
               (emacspire-rules-test--reads-setting-p (cdr form))))))

(defun emacspire-rules-test--reads-at-load-p (file)
  "Non-nil when FILE reads a setting at load time, outside any function."
  (catch 'found
    (with-temp-buffer
      (insert-file-contents file)
      (goto-char (point-min))
      (condition-case nil
          (while t
            (let ((form (read (current-buffer))))
              (when (and (not (memq (car-safe form) '(defun defmacro defsubst)))
                         (emacspire-rules-test--reads-setting-p form))
                (throw 'found t))))
        (end-of-file nil)))
    nil))

(ert-deftest emacspire-rules-load-time-readers-have-a-reload-handler ()
  (let (missing)
    (dolist (file (emacspire-rules-test--lisp-files))
      (when (and (emacspire-rules-test--reads-at-load-p file)
                 (not (with-temp-buffer
                        (insert-file-contents file)
                        (search-forward "emacspire-config-reload-hook" nil t))))
        (push (file-name-nondirectory file) missing)))
    (should (equal (sort missing #'string<)
                   (sort (copy-sequence emacspire-rules-test--load-time-debt) #'string<)))))

(provide 'emacspire-rules-test)
;;; emacspire-rules-test.el ends here
