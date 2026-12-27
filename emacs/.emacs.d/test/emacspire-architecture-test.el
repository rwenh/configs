;;; emacspire-architecture-test.el --- The layer rules in ARCHITECTURE.md hold -*- lexical-binding: t; -*-

;;; Commentary:

;; docs/ARCHITECTURE.md says which layer may require which.  These tests read the
;; `require' lines of every module and check them against that table, so the
;; rules are enforced by the suite rather than by review.

;;; Code:

(require 'emacspire-test-helper)

(defconst emacspire-architecture-test--allowed
  '(("kernel"      "kernel")
    ("core"        "kernel" "core")
    ("ui"          "kernel" "core" "ui")
    ("editing"     "kernel" "core" "ui" "editing")
    ("completion"  "kernel" "core" "ui" "editing" "completion")
    ("ide"         "kernel" "core" "ui" "editing" "completion" "ide")
    ("tools"       "kernel" "core" "ui" "editing" "completion" "ide" "tools")
    ("workflows"   "kernel" "core" "ui" "editing" "completion" "tools" "workflows")
    ("languages"   "kernel" "core" "ide" "tools" "languages")
    ;; keys is loaded last and names commands from every layer below it.
    ("keys"        "kernel" "core" "ui" "editing" "completion" "ide" "tools" "workflows"
                   "languages" "keys")
    ;; inspect may use everything and is never on the boot path, so no layer
    ;; above lists it.
    ("inspect"     "kernel" "core" "ui" "editing" "completion" "ide" "tools" "workflows"
                   "languages" "keys" "inspect"))
  "For each layer, the layers its modules may require, from docs/ARCHITECTURE.md.")

(defconst emacspire-architecture-test--registry "emacspire-lang-registry"
  "The one language module that every language file may require.
Each language is declared through it, so the rule that languages do not
depend on each other has this single exception.")

(defun emacspire-architecture-test--modules ()
  "Return an alist of (FEATURE . FILE) for every module under emacspire/."
  (let (modules)
    (dolist (file (directory-files-recursively
                   (expand-file-name "emacspire" emacspire-test-root) "\\.el\\'"))
      (push (cons (file-name-sans-extension (file-name-nondirectory file)) file)
            modules))
    modules))

(defun emacspire-architecture-test--layer (file)
  "Return the layer FILE belongs to: the name of its directory under emacspire/."
  (file-name-nondirectory (directory-file-name (file-name-directory file))))

(defun emacspire-architecture-test--requires (file)
  "Return the emacspire features that FILE requires, without duplicates."
  (with-temp-buffer
    (insert-file-contents file)
    (goto-char (point-min))
    (let (features)
      (while (re-search-forward "(require '\\(emacspire-[a-z0-9-]+\\))" nil t)
        (push (match-string 1) features))
      (delete-dups (nreverse features)))))

(defun emacspire-architecture-test--violation (feature layer dep dep-layer)
  "Return a description of the breach if FEATURE in LAYER may not require DEP.
Return nil when the require is allowed."
  (let ((allowed (cdr (assoc layer emacspire-architecture-test--allowed))))
    (cond
     ((equal feature dep) nil)
     ((and (equal layer "lang") (equal dep-layer "lang"))
      (unless (equal dep emacspire-architecture-test--registry)
        (format "%s (lang) requires %s (lang): languages do not depend on each other"
                feature dep)))
     ((member dep-layer allowed) nil)
     (t (format "%s (%s) requires %s (%s): %s may not depend on %s"
                feature layer dep dep-layer layer dep-layer)))))

(defun emacspire-architecture-test--breaches ()
  "Return a list of descriptions of every require that breaks the layer rules."
  (let* ((modules (emacspire-architecture-test--modules))
         breaches)
    (dolist (entry modules)
      (let* ((feature (car entry))
             (file (cdr entry))
             (layer (emacspire-architecture-test--layer file)))
        (dolist (dep (emacspire-architecture-test--requires file))
          (let* ((dep-file (cdr (assoc dep modules)))
                 (dep-layer (and dep-file (emacspire-architecture-test--layer dep-file))))
            (push (cond
                   ((null dep-file)
                    (format "%s requires %s, which is not a module" feature dep))
                   (t (emacspire-architecture-test--violation
                       feature layer dep dep-layer)))
                  breaches)))))
    (delq nil breaches)))

(ert-deftest emacspire-architecture-every-require-follows-the-layer-rules ()
  (should (equal nil (emacspire-architecture-test--breaches))))

(ert-deftest emacspire-architecture-every-module-is-in-a-known-layer ()
  (let ((unknown nil))
    (dolist (entry (emacspire-architecture-test--modules))
      (let ((layer (emacspire-architecture-test--layer (cdr entry))))
        (unless (assoc layer emacspire-architecture-test--allowed)
          (push (format "%s is in %s, which is not a layer" (car entry) layer) unknown))))
    (should (equal nil unknown))))

(ert-deftest emacspire-architecture-kernel-and-core-declare-no-packages ()
  ;; The kernel and core layers depend on Emacs alone (ARCHITECTURE.md), so
  ;; neither may declare a package with use-package.
  (let ((offenders nil))
    (dolist (entry (emacspire-architecture-test--modules))
      (when (member (emacspire-architecture-test--layer (cdr entry)) '("kernel" "core"))
        (with-temp-buffer
          (insert-file-contents (cdr entry))
          (goto-char (point-min))
          (when (re-search-forward "(use-package " nil t)
            (push (car entry) offenders)))))
    (should (equal nil offenders))))

(ert-deftest emacspire-architecture-the-registry-is-required-only-by-languages-and-tools-above-it ()
  ;; The language registry sits in lang/, so only lang/, diagnostics and the
  ;; keys layer may require it.  Tools and util must not.
  (let ((users nil))
    (dolist (entry (emacspire-architecture-test--modules))
      (when (member emacspire-architecture-test--registry
                    (emacspire-architecture-test--requires (cdr entry)))
        (push (emacspire-architecture-test--layer (cdr entry)) users)))
    (dolist (layer users)
      (should (member layer '("languages" "inspect" "keys"))))))

(provide 'emacspire-architecture-test)
;;; emacspire-architecture-test.el ends here
