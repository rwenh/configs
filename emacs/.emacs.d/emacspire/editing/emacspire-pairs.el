;;; emacspire-pairs.el --- Wrap the region in delimiters, or insert one -*- lexical-binding: t; -*-

;;; Commentary:

;; Typing a delimiter with an active region wraps the region in it on both
;; sides.  Without a region it inserts the delimiter.  Ported from the previous
;; ide-pair library.  Markdown and Org get these bindings in their own mode maps,
;; because the keys belong to those modes, not to the whole editor.

;;; Code:

(require 'cl-lib)

(defvar markdown-mode-map)
(defvar org-mode-map)

(defun emacspire-pairs-insert-or-wrap (delimiter)
  "Insert DELIMITER, or wrap the active region in DELIMITER on both sides."
  (if (use-region-p)
      (let ((beginning (region-beginning))
            (end (region-end)))
        (save-excursion
          (goto-char end)
          (insert delimiter)
          (goto-char beginning)
          (insert delimiter))
        (deactivate-mark))
    (insert delimiter)))

(defmacro emacspire-pairs-define-wrapper (name delimiter)
  "Define the command NAME, which wraps the region in DELIMITER or inserts it."
  (declare (indent 1))
  `(defun ,name ()
     ,(format "Insert %s, or wrap the active region in %s on both sides." delimiter delimiter)
     (interactive)
     (emacspire-pairs-insert-or-wrap ,delimiter)))

(emacspire-pairs-define-wrapper emacspire-pairs-wrap-star "*")
(emacspire-pairs-define-wrapper emacspire-pairs-wrap-underscore "_")
(emacspire-pairs-define-wrapper emacspire-pairs-wrap-backtick "`")
(emacspire-pairs-define-wrapper emacspire-pairs-wrap-equals "=")
(emacspire-pairs-define-wrapper emacspire-pairs-wrap-tilde "~")

(with-eval-after-load 'markdown-mode
  (dolist (pair '(("*" . emacspire-pairs-wrap-star)
                  ("_" . emacspire-pairs-wrap-underscore)
                  ("`" . emacspire-pairs-wrap-backtick)))
    (define-key markdown-mode-map (kbd (car pair)) (cdr pair))))

(with-eval-after-load 'org
  ;; = and ~ stay with smartparens in Org, where they are verbatim and code markers.
  (dolist (pair '(("*" . emacspire-pairs-wrap-star)
                  ("_" . emacspire-pairs-wrap-underscore)))
    (define-key org-mode-map (kbd (car pair)) (cdr pair))))

(provide 'emacspire-pairs)
;;; emacspire-pairs.el ends here
