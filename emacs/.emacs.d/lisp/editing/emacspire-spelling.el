;;; emacspire-spelling.el --- Spell checking with Ispell and Flyspell -*- lexical-binding: t; -*-

;;; Commentary:

;; Flyspell and Ispell ship with Emacs, so this module needs no package.  The
;; checker is chosen from what is installed (aspell first, then hunspell), and
;; the dictionary comes from spelling.language.  Without a checker, the health
;; report says exactly what to install.

;;; Code:

(require 'cl-lib)
(require 'emacspire-config)
(require 'emacspire-health)

;; Flyspell's commands are autoloaded here, so their keys can be bound without
;; loading Flyspell (which errors when no checker is installed).
(autoload 'flyspell-buffer "flyspell" "Spell-check the whole buffer." t)
(autoload 'flyspell-auto-correct-word "flyspell" "Correct the word before point." t)

(defvar ispell-program-name)
(defvar ispell-dictionary)

(defun emacspire-spelling-program ()
  "Return the spell checker to use, preferring aspell.
Return nil when neither aspell nor hunspell is installed."
  (cl-find-if #'executable-find '("aspell" "hunspell")))

(defun emacspire-spelling--configure ()
  "Point Ispell at the chosen checker and the configured dictionary."
  (let ((program (emacspire-spelling-program)))
    (when program
      (setq ispell-program-name program))
    (setq ispell-dictionary (emacspire-config-get "spelling.language" "en_US"))))

(when (and (emacspire-config-get "spelling.enable" t)
           (emacspire-spelling-program))
  ;; Flyspell errors when no checker is installed, so it stays off without one.
  ;; The health report says what to install.
  (emacspire-spelling--configure)
  (add-hook 'text-mode-hook #'flyspell-mode)
  (add-hook 'prog-mode-hook #'flyspell-prog-mode))

(emacspire-health-register
 "spelling"
 (lambda ()
   (cond ((not (emacspire-config-get "spelling.enable" t))
          (cons 'ok "spell checking is turned off"))
         ((emacspire-spelling-program)
          (cons 'ok (format "checker: %s" (emacspire-spelling-program))))
         (t (cons 'warn "no spell checker found; install aspell or hunspell")))))

(provide 'emacspire-spelling)
;;; emacspire-spelling.el ends here
