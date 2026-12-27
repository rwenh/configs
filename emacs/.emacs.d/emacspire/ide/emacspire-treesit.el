;;; emacspire-treesit.el --- Tree-sitter grammars and the classic-mode fallback -*- lexical-binding: t; -*-

;;; Commentary:

;; A tree-sitter mode is used only when its grammar is installed.  Otherwise the
;; classic mode of the same language is used, so a missing grammar never leaves a
;; buffer without highlighting.  This file answers whether a grammar is ready and
;; builds the major-mode remaps that the language registry applies.  It needs no
;; package and depends only on Emacs, so it sits in ide/ and the registry may use it.

;;; Code:

(require 'cl-lib)

(defvar major-mode-remap-alist)

(defun emacspire-lang-grammar-ready-p (grammar)
  "Return non-nil when the tree-sitter GRAMMAR is installed."
  (and grammar (fboundp 'treesit-language-available-p)
       ;; With its quiet flag the function returns a list whose first element
       ;; says whether the grammar exists, so a missing grammar would look ready.
       (treesit-language-available-p grammar)))

(defun emacspire-lang--remap-pairs (modes grammar-ready)
  "Return the major-mode remaps for MODES.
When GRAMMAR-READY, each tree-sitter mode is replaced by its classic twin
(classic . tree-sitter).  Otherwise each tree-sitter mode whose grammar is
missing is replaced by its classic twin, when that twin is installed
(tree-sitter . classic).  A tree-sitter mode with no classic twin is left alone."
  (delq nil
        (mapcar (lambda (mode)
                  (let ((name (symbol-name mode)))
                    (when (string-suffix-p "-ts-mode" name)
                      (let ((classic (intern (concat (substring name 0 -8) "-mode"))))
                        (cond
                         ((not (memq classic modes)) nil)
                         (grammar-ready (cons classic mode))
                         ((fboundp classic) (cons mode classic))
                         (t nil))))))
                modes)))

(defun emacspire-lang--apply-remaps (modes grammar)
  "Make the major-mode remaps for MODES take effect, given the GRAMMAR."
  (dolist (pair (emacspire-lang--remap-pairs
                 modes (emacspire-lang-grammar-ready-p grammar)))
    (add-to-list 'major-mode-remap-alist pair)))

(provide 'emacspire-treesit)
;;; emacspire-treesit.el ends here
