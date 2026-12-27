;;; emacspire-look.el --- Built-in appearance: line numbers, columns, status -*- lexical-binding: t; -*-

;;; Commentary:

;; Appearance that needs nothing beyond Emacs: line numbers, column numbers and
;; the health segment in the mode line.  Effects that need packages (pulsar,
;; beacon, rainbow delimiters, indent guides, which-key) live in
;; emacspire-look-packages, so degraded mode keeps this file's features.

;;; Code:

(require 'cl-lib)
(require 'emacspire-config)
(require 'emacspire-health)

(defvar display-line-numbers-type)

(defvar emacspire-look--segment-cache nil
  "Cons of (TIME . TEXT) for the mode-line health segment.")

(defconst emacspire-look--segment-seconds 60
  "How long a health result stays on the mode line before it is recomputed.")

(defun emacspire-look-health-glyph (results)
  "Return a one-character status for RESULTS, a list of (NAME STATUS MESSAGE).
A failing check gives a cross, a warning gives a bang, and anything else a tick."
  (cond ((cl-some (lambda (r) (eq (nth 1 r) 'fail)) results) "✗")
        ((cl-some (lambda (r) (eq (nth 1 r) 'warn)) results) "!")
        (t "✓")))

(defun emacspire-look--health-segment ()
  "Return the mode-line text for health, recomputed at most once a minute."
  (let ((now (float-time)))
    (unless (and emacspire-look--segment-cache
                 (< (- now (car emacspire-look--segment-cache))
                    emacspire-look--segment-seconds))
      (setq emacspire-look--segment-cache
            (cons now (format " emacspire%s "
                              (emacspire-look-health-glyph (emacspire-health-run))))))
    (cdr emacspire-look--segment-cache)))

(defun emacspire-look--install-segment ()
  "Show the health segment in the mode line, once."
  (unless (member '(:eval (emacspire-look--health-segment)) global-mode-string)
    (setq global-mode-string
          (append global-mode-string '((:eval (emacspire-look--health-segment)))))))

(defun emacspire-look-apply ()
  "Apply the built-in appearance settings from config.yml.  Safe to repeat."
  (column-number-mode 1)
  (setq display-line-numbers-type
        (if (emacspire-config-get "features.relative-line-numbers" nil) 'relative t))
  (global-display-line-numbers-mode
   (if (emacspire-config-get "features.line-numbers" t) 1 -1)))

(emacspire-look-apply)
(emacspire-look--install-segment)
(add-hook 'emacspire-config-reload-hook #'emacspire-look-apply)

(provide 'emacspire-look)
;;; emacspire-look.el ends here
