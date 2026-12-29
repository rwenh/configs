;;; lock-check.el --- Check emacspire.lock.el before it is committed -*- lexical-binding: t; -*-

;;; Commentary:

;; Run from the configuration folder, after `bin/emacspire lock':
;;
;;   emacs -Q --batch -l scripts/lock-check.el
;;
;; Exits non-zero, with one line per problem, when the lock is not safe to commit:
;;
;; - it must read as a list of (NAME . COMMIT) pairs followed by :epsilon, which
;;   is the form straight.el writes;
;; - every COMMIT must be a full 40-character lowercase hash, and no NAME may repeat;
;; - the text must hold no credential-like string (the text is never printed);
;; - it must list exactly the packages in straight/repos, with straight.el left
;;   out of both sides.

;;; Code:

(require 'cl-lib)

(defconst lock-check-file "emacspire.lock.el")
(defconst lock-check-repos "straight/repos")
(defconst lock-check-own-repo "straight.el")
(defconst lock-check-secret-regexp
  "token\\|passw\\|secret\\|api[-_]?key\\|private[-_]?key\\|BEGIN [A-Z ]*KEY\\|gh[pousr]_\\|github_pat_"
  "Text that looks like a credential.  Matched without case, and never printed.")

(defvar lock-check--problems nil
  "Problems found so far, most recent first.")

(defun lock-check--problem (format-string &rest args)
  "Record a problem described by FORMAT-STRING and ARGS."
  (push (apply #'format format-string args) lock-check--problems))

(defun lock-check--forms (text)
  "Return the forms read from TEXT.  A text that does not read is a problem."
  (condition-case err
      (with-temp-buffer
        (insert text)
        (goto-char (point-min))
        (let (forms)
          (condition-case nil
              (while t (push (read (current-buffer)) forms))
            (end-of-file nil))
          (nreverse forms)))
    (error
     (lock-check--problem "does not read as Lisp: %s" (error-message-string err))
     nil)))

(defun lock-check--check-entries (entries)
  "Check ENTRIES, the pairs in the lock, and return their package names."
  (let (names)
    (dolist (entry entries)
      (cond
       ((not (and (consp entry) (stringp (car entry)) (stringp (cdr entry))))
        (lock-check--problem "not a (NAME . COMMIT) pair: %S" entry))
       (t
        (unless (string-match-p "\\`[0-9a-f]\\{40\\}\\'" (cdr entry))
          (lock-check--problem "%s: the commit is not a full 40-character hash" (car entry)))
        (push (car entry) names))))
    (setq names (nreverse names))
    (let (seen)
      (dolist (name names)
        (when (member name seen)
          (lock-check--problem "%s is listed twice" name))
        (push name seen)))
    names))

(defun lock-check--check-coverage (names)
  "Check that NAMES are exactly the packages installed in straight/repos."
  (let ((dir (expand-file-name lock-check-repos)))
    (if (not (file-directory-p dir))
        (lock-check--problem "%s does not exist: nothing was installed" dir)
      (let* ((installed
              (cl-loop for name in (directory-files dir)
                       when (and (not (string-prefix-p "." name))
                                 (file-directory-p (expand-file-name name dir)))
                       collect name))
             (installed (remove lock-check-own-repo installed))
             (locked (remove lock-check-own-repo names)))
        (dolist (name (cl-set-difference installed locked :test #'string=))
          (lock-check--problem "%s is installed but not in the lock" name))
        (dolist (name (cl-set-difference locked installed :test #'string=))
          (lock-check--problem "%s is in the lock but not installed" name))))))

(defun lock-check--check-secrets (text)
  "Record a problem for each credential-like string in TEXT, without echoing it."
  (let ((case-fold-search t)
        (start 0)
        lines)
    (while (string-match lock-check-secret-regexp text start)
      (push (1+ (cl-count ?\n text :end (match-beginning 0))) lines)
      (setq start (match-end 0)))
    (dolist (line (delete-dups (nreverse lines)))
      (lock-check--problem "line %d holds a credential-like string" line))))

(defun lock-check-run ()
  "Check the lock, then exit: 0 when it is safe to commit, 1 otherwise."
  (setq lock-check--problems nil)
  (if (not (file-readable-p lock-check-file))
      (lock-check--problem "%s does not exist: run bin/emacspire lock first" lock-check-file)
    (let* ((text (with-temp-buffer
                   (insert-file-contents lock-check-file)
                   (buffer-string)))
           (forms (lock-check--forms text)))
      (lock-check--check-secrets text)
      (if (and (= (length forms) 2) (listp (car forms)) (eq (cadr forms) :epsilon))
          (lock-check--check-coverage (lock-check--check-entries (car forms)))
        (lock-check--problem "expected a list of pairs followed by :epsilon"))))
  (if lock-check--problems
      (progn
        (dolist (problem (reverse lock-check--problems))
          (message "lock-check: %s" problem))
        (kill-emacs 1))
    (message "lock-check: %s is safe to commit" lock-check-file)
    (kill-emacs 0)))

(when noninteractive
  (lock-check-run))

;;; lock-check.el ends here
