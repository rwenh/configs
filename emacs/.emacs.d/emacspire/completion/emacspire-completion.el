;;; emacspire-completion.el --- Minibuffer and in-buffer completion -*- lexical-binding: t; -*-

;;; Commentary:

;; Vertico, Orderless, Marginalia and Consult for the minibuffer; Corfu and Cape
;; for in-buffer completion; Embark for acting on candidates.  Vertico and Corfu
;; packages marked :demand start at startup, so completion is ready on the first
;; keystroke.  The rest start on first use.  Fuzzy matching follows completion.fuzzy-matching.

;;; Code:

(require 'cl-lib)
(require 'emacspire-kernel)
(require 'emacspire-config)

(defvar savehist-file)
(defvar vertico-count)
(defvar corfu-auto)
(defvar corfu-auto-delay)
(defvar corfu-auto-prefix)
(defvar corfu-count)
(defvar corfu-preview-current)
(defvar corfu-cycle)
(defvar embark-file-map)
(defvar embark-identifier-map)

(defun emacspire-completion-styles (fuzzy)
  "Return `completion-styles' for FUZZY matching: Orderless with basic, or plain."
  (if fuzzy '(orderless basic) '(basic partial-completion)))

(defun emacspire-completion--apply ()
  "Set the completion options from config.yml.  Runs at load and on reload.
These are read as completion runs, so a change takes effect at once."
  (let ((fuzzy (emacspire-config-get "completion.fuzzy-matching" t))
        (height (emacspire-config-get "completion.popup-height" 16)))
    (setq vertico-count height
          vertico-cycle t
          completion-styles (emacspire-completion-styles fuzzy)
          completion-category-defaults nil
          completion-category-overrides '((file (styles partial-completion)))
          corfu-auto t
          corfu-auto-delay (emacspire-config-get "completion.delay" 0.15)
          corfu-auto-prefix (emacspire-config-get "completion.auto-prefix" 1)
          corfu-count height
          corfu-preview-current (emacspire-config-get "completion.preview" t)
          corfu-cycle t)))

(savehist-mode 1)
(setq savehist-file (expand-file-name "history" emacspire-var-directory))

(use-package vertico
  :demand t
  :config
  (vertico-mode 1))

(use-package vertico-directory
  :straight nil
  :after vertico
  :hook (rfn-eshadow-update-overlay . vertico-directory-tidy))

(use-package orderless
  :demand t)

(use-package marginalia
  :demand t
  :config
  (marginalia-mode 1))

(use-package consult
  :commands (consult-buffer consult-project-buffer consult-yank-pop consult-goto-line
             consult-imenu consult-line consult-ripgrep)
  :init
  (setq xref-show-xrefs-function #'consult-xref
        xref-show-definitions-function #'consult-xref))

(use-package embark
  :commands (embark-act embark-prefix-help-command)
  :init
  (setq prefix-help-command #'embark-prefix-help-command)
  :config
  (define-key embark-file-map (kbd "g") #'magit-status)
  (define-key embark-identifier-map (kbd "d") #'xref-find-definitions)
  (define-key embark-identifier-map (kbd "r") #'xref-find-references))

(use-package embark-consult
  :after (embark consult)
  :hook (embark-collect-mode . consult-preview-at-point-mode))

(use-package corfu
  :demand t
  :config
  (global-corfu-mode 1))

(emacspire-completion--apply)
(add-hook 'emacspire-config-reload-hook #'emacspire-completion--apply)

(use-package cape
  :demand t
  :config
  (add-hook 'completion-at-point-functions #'cape-file)
  (add-hook 'completion-at-point-functions #'cape-dabbrev))

;; Snippets with tempel, merged in from the former snippets module.  Templates are
;; plain text in templates/tempel.eld, which lives in git.

(require 'emacspire-config)

(use-package tempel
  :commands (tempel-complete tempel-insert tempel-expand)
  :init
  (setq tempel-path (expand-file-name "templates/tempel.eld" user-emacs-directory)))

(defun emacspire-snippets--enable ()
  "Offer tempel templates in this buffer."
  (add-hook 'completion-at-point-functions #'tempel-expand nil t))

(defun emacspire-snippets--apply ()
  "Offer templates in code and text buffers, as completion.snippets says.
Runs at load and on reload, so turning snippets off takes effect at once."
  (dolist (hook '(prog-mode-hook text-mode-hook))
    (if (emacspire-config-get "completion.snippets" t)
        (add-hook hook #'emacspire-snippets--enable)
      (remove-hook hook #'emacspire-snippets--enable))))

(emacspire-snippets--apply)
(add-hook 'emacspire-config-reload-hook #'emacspire-snippets--apply)

(provide 'emacspire-completion)
;;; emacspire-completion.el ends here
