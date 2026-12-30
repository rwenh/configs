;;; emacspire-bootstrap.el --- Pinned straight.el bootstrap -*- lexical-binding: t; -*-

;;; Commentary:

;; emacspire does not evaluate a script downloaded at startup.  It clones
;; straight.el at a commit it has reviewed, verifies that the checkout really
;; is that commit, and only then loads it.  Git content-addresses every object,
;; so the commit hash pins the whole repository: any change produces a
;; different hash.  Moving the pin is a deliberate act, and
;; `emacspire-bootstrap-check-upstream' shows what has changed upstream.
;;
;; If git is missing or the clone fails, emacspire still starts, in degraded
;; mode, with every package-dependent module skipped.

;;; Code:

(require 'subr-x)
(require 'emacspire-kernel)

(defvar straight-check-for-modifications)
(defvar straight-repository-branch)
(defvar straight-use-package-by-default)
(defvar use-package-always-defer)
(defvar use-package-expand-minimally)
(defvar use-package-verbose)
(declare-function straight-use-package "straight")
(declare-function straight-freeze-versions "straight")
(declare-function straight-thaw-versions "straight")

(defconst emacspire-bootstrap-repository
  "https://github.com/radian-software/straight.el.git"
  "Where straight.el is cloned from.")

(defconst emacspire-bootstrap-branch "main"
  "The straight.el branch the pinned commit belongs to.
straight.el registers itself from this branch, so the pin and branch must agree.")

(defconst emacspire-bootstrap-commit "3f727df3870d99e2a383a50393a3b1f9a76e86bc"
  "The straight.el commit emacspire trusts: the tip of `main' on 2026-12-09.
To move it, run `emacspire-bootstrap-check-upstream', read the commits in
between, and change this value in the same commit as any dependent change.")

(defvar emacspire-bootstrap-state nil
  "Outcome of `emacspire-bootstrap-ensure': nil (not run), `ready' or `degraded'.")

(defconst emacspire-lock-file
  (expand-file-name "emacspire.lock.el" user-emacs-directory)
  "Record of every package commit in use.  Commit this file.")

(defun emacspire-bootstrap--directory ()
  "Return the directory where straight.el is checked out."
  (expand-file-name "straight/repos/straight.el/" user-emacs-directory))

(defun emacspire-bootstrap--git (dir &rest args)
  "Run git with ARGS inside DIR.  Return (EXIT-CODE . OUTPUT)."
  (with-temp-buffer
    (let ((code (apply #'call-process "git" nil t nil "-C" dir args)))
      (cons code (string-trim (buffer-string))))))

(defun emacspire-bootstrap--head (dir)
  "Return the commit checked out in DIR, or nil when DIR is not a repository."
  (let ((result (emacspire-bootstrap--git dir "rev-parse" "HEAD")))
    (and (zerop (car result)) (cdr result))))

(defun emacspire-bootstrap--clone (dir)
  "Clone straight.el into DIR.  Return non-nil on success."
  (make-directory (file-name-directory (directory-file-name dir)) t)
  (with-temp-buffer
    (zerop (call-process "git" nil t nil "clone" "--quiet"
                         "--branch" emacspire-bootstrap-branch
                         emacspire-bootstrap-repository
                         (directory-file-name dir)))))

(defun emacspire-bootstrap--pin (dir)
  "Check out `emacspire-bootstrap-commit' in DIR.
Return non-nil only when DIR ends up exactly at that commit."
  (unless (equal (emacspire-bootstrap--head dir) emacspire-bootstrap-commit)
    (unless (zerop (car (emacspire-bootstrap--git
                         dir "checkout" "--quiet" "--detach" emacspire-bootstrap-commit)))
      ;; The pinned commit may be newer than our clone: fetch, then retry.
      (emacspire-bootstrap--git dir "fetch" "--quiet" "origin")
      (emacspire-bootstrap--git dir "checkout" "--quiet" "--detach"
                                emacspire-bootstrap-commit)))
  (equal (emacspire-bootstrap--head dir) emacspire-bootstrap-commit))

(defun emacspire-bootstrap--load (dir)
  "Load straight.el from DIR and make `use-package' available.
Return non-nil on success.  Never signals."
  (setq straight-check-for-modifications '(check-on-save find-when-checking)
        straight-repository-branch emacspire-bootstrap-branch
        straight-use-package-by-default t)
  (condition-case err
      (progn
        (load (expand-file-name "bootstrap.el" dir) nil 'nomessage)
        (straight-use-package 'use-package)
        (require 'use-package)
        ;; Packages are lazy by default.  A module that needs a package at
        ;; startup says so with :demand t, or it starts on first use.
        (setq use-package-always-defer t
              use-package-expand-minimally t
              use-package-verbose nil)
        t)
    (error
     (message "emacspire: straight.el failed to load: %s" (error-message-string err))
     nil)))

(defun emacspire-bootstrap-ensure ()
  "Make straight.el available at the pinned commit.  Return non-nil when ready.
Never signals.  On failure the state becomes `degraded' and the rest of
emacspire still starts, without packages."
  (let ((dir (emacspire-bootstrap--directory)))
    (setq emacspire-bootstrap-state
          (cond
           ((not (executable-find "git"))
            (message "emacspire: git not found; packages are unavailable")
            'degraded)
           ((and (not (file-directory-p dir))
                 (not (emacspire-bootstrap--clone dir)))
            (message "emacspire: could not clone straight.el from %s"
                     emacspire-bootstrap-repository)
            'degraded)
           ((not (emacspire-bootstrap--pin dir))
            (message "emacspire: straight.el is not at the pinned commit %s"
                     emacspire-bootstrap-commit)
            'degraded)
           ((not (emacspire-bootstrap--load dir)) 'degraded)
           (t 'ready)))
    (eq emacspire-bootstrap-state 'ready)))

(defun emacspire-bootstrap-check-upstream ()
  "Report the current tip of straight.el's branch next to the pinned commit."
  (interactive)
  (let* ((output (with-temp-buffer
                   (call-process "git" nil t nil "ls-remote" emacspire-bootstrap-repository
                                 (concat "refs/heads/" emacspire-bootstrap-branch))
                   (string-trim (buffer-string))))
         (tip (car (split-string output))))
    (message "straight.el %s is at %s; emacspire is pinned to %s%s"
             emacspire-bootstrap-branch (or tip "unknown") emacspire-bootstrap-commit
             (if (equal tip emacspire-bootstrap-commit) " (up to date)" ""))))

(defconst emacspire-bootstrap-on-demand-packages
  '(dap-mode restclient vterm org-roam docker kubel)
  "Packages that a tool installs the first time it is used.
`emacspire lock' installs them too, so the lock covers every package the
configuration can use.  test/emacspire-lock-test.el checks this list against
the tools' sources.")

(defun emacspire-bootstrap-install-on-demand ()
  "Install the packages in `emacspire-bootstrap-on-demand-packages'.
Return the ones that could not be installed.  A failure is returned, never
raised, so the caller can report every one of them.  Never signals."
  (let (failed)
    (dolist (package emacspire-bootstrap-on-demand-packages)
      (condition-case err
          (straight-use-package package)
        (error
         ;; The reason is kept in the message, so a failed install is not silent.
         (message "emacspire: could not install %s: %s"
                  package (error-message-string err))
         (push package failed))))
    (nreverse failed)))

(defun emacspire-lock-freeze ()
  "Record the commit of every installed package in `emacspire-lock-file'."
  (interactive)
  (unless (fboundp 'straight-freeze-versions)
    (user-error "straight.el is not loaded"))
  (straight-freeze-versions)
  (copy-file (expand-file-name "straight/versions/default.el" user-emacs-directory)
             emacspire-lock-file t)
  (message "emacspire: lock written to %s; commit it" emacspire-lock-file))

(defun emacspire-lock-thaw ()
  "Install exactly the package commits recorded in `emacspire-lock-file'."
  (interactive)
  (unless (fboundp 'straight-thaw-versions)
    (user-error "straight.el is not loaded"))
  (let ((target (expand-file-name "straight/versions/default.el" user-emacs-directory)))
    (make-directory (file-name-directory target) t)
    (copy-file emacspire-lock-file target t)
    (straight-thaw-versions)))

(provide 'emacspire-bootstrap)
;;; emacspire-bootstrap.el ends here
