;;; emacspire-font.el --- Font selection with graceful fallback -*- lexical-binding: t; -*-

;;; Commentary:

;; The configured font is used when it is installed.  Otherwise the first
;; installed fallback is used, and that choice is reported by `emacspire-font-apply'.
;; Nothing is applied when Emacs is not running on a graphical display.

;;; Code:

(require 'cl-lib)
(require 'emacspire-kernel)
(require 'emacspire-config)

(defconst emacspire-font--default-fallbacks
  '("Cascadia Code" "Fira Code" "Iosevka" "Source Code Pro" "DejaVu Sans Mono" "Monospace")
  "The schema's default for font.fallbacks.  A test keeps the two equal.")

(defun emacspire-font--fallbacks ()
  "Return the monospace families to try after the configured one."
  (emacspire-config-get "font.fallbacks" emacspire-font--default-fallbacks))

(defun emacspire-font--variable-family ()
  "Return the variable-pitch family from font.variable-family, or nil when empty."
  (let ((family (emacspire-config-get "font.variable-family" "Inter")))
    (unless (string-empty-p family)
      family)))

(defun emacspire-font-choose (preferred available &optional fallbacks)
  "Return the first of PREFERRED, then FALLBACKS, that is listed in AVAILABLE.
FALLBACKS defaults to font.fallbacks.  Return nil when none match."
  (cl-find-if (lambda (family) (member family available))
              (cons preferred (or fallbacks (emacspire-font--fallbacks)))))

(defun emacspire-font-apply ()
  "Set the default face from config.yml.  Return the family used, or nil."
  (when (display-graphic-p)
    (let* ((families (font-family-list))
           (family (emacspire-font-choose (emacspire-config-get "general.font") families))
           (size (emacspire-config-get "general.font-size" 11)))
      (when family
        (set-face-attribute 'default nil :family family :height (* 10 size)))
      (let ((variable (emacspire-font--variable-family)))
        (when (and variable (member variable families))
          (set-face-attribute 'variable-pitch nil :family variable)))
      family)))

(defun emacspire-font--on-startup ()
  "Apply the font once startup has finished."
  (emacspire-guard "font" (emacspire-font-apply)))

(defun emacspire-font--on-new-frame (_frame)
  "Apply the font to a frame created later, for example by a daemon client."
  (emacspire-guard "font" (emacspire-font-apply)))

(add-hook 'emacs-startup-hook #'emacspire-font--on-startup)
(add-hook 'after-make-frame-functions #'emacspire-font--on-new-frame)
(add-hook 'emacspire-config-reload-hook #'emacspire-font--on-startup)

(provide 'emacspire-font)
;;; emacspire-font.el ends here
