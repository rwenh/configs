;;; emacspire-spot-check.el --- Check that the running Emacs matches its declarations -*- lexical-binding: t; -*-

;;; Commentary:

;; Every key emacspire declares is checked against what Emacs actually binds, so
;; a package that quietly takes a key over is found, and so is a command that
;; never loaded.  The checks come from the key registry and from the module
;; lists, so they cannot drift from the code they check.

;;; Code:

(require 'cl-lib)
(require 'emacspire-kernel)
(require 'emacspire-config)
(require 'emacspire-keys)

(defvar emacspire-builtin-modules)
(defvar emacspire-package-modules)
(defvar emacspire-packages-ready)

(defun emacspire-spot-check--binding (binding)
  "Check one registry BINDING, a list of (KEY COMMAND LABEL MAP).
Return (STATUS . MESSAGE): ok when Emacs binds the key to the command, fail
when something else holds it, and warn when the command or map is not loaded."
  (let ((key (nth 0 binding))
        (command (nth 1 binding))
        (map (nth 3 binding)))
    (cond
     ((not (and command (fboundp command)))
      (cons 'warn (format "%s: %s is not loaded" key command)))
     ((and map (not (boundp map)))
      (cons 'warn (format "%s: %s is not loaded" key map)))
     (t
      (let ((actual (lookup-key (if map (symbol-value map) global-map) (kbd
      key))))
        (if (eq actual command)
            (cons 'ok (format "%s -> %s" key command))
          (cons 'fail (format "%s is bound to %s, not %s" key actual
          command))))))))

(defun emacspire-spot-check--keys ()
  "Return the check results for every declared key."
  (mapcar (lambda (binding)
            (let ((result (emacspire-spot-check--binding binding)))
              (list (car result) "key" (cdr result))))
          (emacspire-keys-table)))

(defun emacspire-spot-check--conflicts ()
  "Return a warning for each key declared twice with different commands."
  (mapcar (lambda (conflict)
            (list 'warn "key" (format "%s was declared for %s and then %s"
                                      (nth 0 conflict) (nth 1 conflict) (nth
                                      2 conflict))))
          emacspire-keys--conflicts))

(defun emacspire-spot-check--features ()
  "Return a result for each module in the boot lists."
  (let ((packages (and (boundp 'emacspire-packages-ready)
  emacspire-packages-ready))
        results)
    (dolist (feature (and (boundp 'emacspire-builtin-modules)
    emacspire-builtin-modules))
      (push (if (featurep feature)
                (list 'ok "module" (format "%s loaded" feature))
              (list 'fail "module" (format "%s is not loaded" feature)))
            results))
    (dolist (feature (and (boundp 'emacspire-package-modules)
    emacspire-package-modules))
      (push (cond ((featurep feature) (list 'ok "module" (format "%s loaded"
      feature)))
                  (packages (list 'fail "module" (format "%s is not loaded"
                  feature)))
                  (t (list 'warn "module" (format "%s skipped: packages not
                  ready"
                                                  feature))))
            results))
    (nreverse results)))

(defun emacspire-spot-check--load-path ()
  "Return a result for each lisp/ folder that is missing from `load-path'."
  (mapcar (lambda (sub)
            (let ((dir (expand-file-name (concat "lisp/" sub)
            user-emacs-directory)))
              (if (member dir load-path)
                  (list 'ok "load-path" (format "lisp/%s" sub))
                (list 'fail "load-path" (format "lisp/%s is missing from
                load-path" sub)))))
          emacspire-lisp-subdirs))

(defun emacspire-spot-check--config ()
  "Return a result for each configuration problem."
  (or (mapcar (lambda (problem) (list 'warn "config" problem))
              (emacspire-config-problems))
      (list (list 'ok "config" "config.yml is valid"))))

(defun emacspire-spot-check--docs ()
  "Return a result saying whether docs/KEYS.md matches the key registry."
  (let ((file (expand-file-name "docs/KEYS.md" user-emacs-directory)))
    (cond
     ((not (file-exists-p file))
      (list (list 'warn "docs" "docs/KEYS.md is missing")))
     ((string-match-p (regexp-quote (emacspire-keys-markdown))
                      (with-temp-buffer
                        (insert-file-contents file)
                        (buffer-string)))
      (list (list 'ok "docs" "docs/KEYS.md matches the key registry")))
     (t (list (list 'warn "docs" "docs/KEYS.md is out of date: run
     scripts/gen-keys.sh"))))))

(defun emacspire-spot-check-run ()
  "Run every check.  Return a list of (STATUS CATEGORY MESSAGE)."
  (append (emacspire-spot-check--keys)
          (emacspire-spot-check--conflicts)
          (emacspire-spot-check--features)
          (emacspire-spot-check--load-path)
          (emacspire-spot-check--config)
          (emacspire-spot-check--docs)))

(defun emacspire-spot-check ()
  "Show the spot-check results in a buffer, with a count for each status."
  (interactive)
  (let* ((results (emacspire-spot-check-run))
         (count (lambda (status) (cl-count status results :key #'car))))
    (with-current-buffer (get-buffer-create "*emacspire spot check*")
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (format "%d ok, %d warning(s), %d failing\n\n"
                        (funcall count 'ok) (funcall count 'warn) (funcall
                        count 'fail)))
        (dolist (result results)
          (unless (eq (car result) 'ok)
            (insert (format "  [%-4s] %-9s %s\n"
                            (upcase (symbol-name (car result)))
                            (nth 1 result) (nth 2 result)))))
        (insert (format "\n%d checks passed.\n" (funcall count 'ok)))
        (special-mode))
      (pop-to-buffer (current-buffer)))))

(provide 'emacspire-spot-check)
;;; emacspire-spot-check.el ends here
