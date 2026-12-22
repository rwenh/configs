;;; emacspire-repl.el --- Language REPLs in a side window -*- lexical-binding: t; -*-

;;; Commentary:

;; The REPL for the current language, shown in a side window placed by
;; repl.side and repl.window-height.  The launcher comes from the language
;; declaration: a REPL function when the language has one, otherwise the first
;; installed program of its :repl list, run through comint.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'comint)
(require 'emacspire-config)
(require 'emacspire-lang-registry)

(defun emacspire-repl-pick (candidates)
  "Return the first program in CANDIDATES that is installed, or nil."
  (cl-find-if #'executable-find candidates))

(defun emacspire-repl--buffer-name (spec)
  "Return the name of the REPL buffer for the language declaration SPEC."
  (or (plist-get spec :repl-buffer)
      (format "*%s-repl*" (plist-get spec :name))))

(defun emacspire-repl--display (buffer)
  "Show BUFFER in the side window that config.yml describes."
  (let ((window
         (display-buffer
          buffer
          `((display-buffer-in-side-window)
            (side . ,(emacspire-config-get "repl.side" 'bottom))
            (window-height
             . ,(emacspire-config-get "repl.window-height" 0.35))))))
    (when (and window (emacspire-config-get "repl.auto-focus" t))
      (select-window window))))

(defun emacspire-repl--comint (language candidates)
  "Start the first installed program of CANDIDATES in a comint buffer.
LANGUAGE names the buffer.  Return that buffer."
  (let ((program (emacspire-repl-pick candidates)))
    (unless program
      (user-error "Install one of: %s" (string-join candidates ", ")))
    (process-buffer (make-comint (format "%s-repl" language) program))))

(defun emacspire-repl-start ()
  "Start the REPL of the current language, or show it when it is running."
  (interactive)
  (let ((spec (emacspire-lang-spec-for-mode)))
    (unless spec
      (user-error "No language REPL for %s" major-mode))
    (let* ((function (plist-get spec :repl-function))
           (buffer
            (cond
             ((and function (fboundp function)) (funcall function))
             ((plist-get spec :repl)
              (emacspire-repl--comint (plist-get spec :name)
                                      (plist-get spec :repl)))
             (t (user-error "No REPL is set for %s" major-mode)))))
      (emacspire-repl--display
       (if (bufferp buffer)
           buffer
         (get-buffer (emacspire-repl--buffer-name spec)))))))

(defun emacspire-repl-send-region (beginning end)
  "Send the region from BEGINNING to END to the REPL of the current language."
  (interactive "r")
  (let ((spec (emacspire-lang-spec-for-mode)))
    (unless spec
      (user-error "No language REPL for %s" major-mode))
    (let* ((buffer (get-buffer (emacspire-repl--buffer-name spec)))
           (process (and buffer (get-buffer-process buffer))))
      (unless process
        (user-error "Start the REPL first (C-c x r)"))
      (comint-send-region process beginning end)
      (comint-send-string process "\n")
      (message "Sent %d line(s) to the REPL"
               (count-lines beginning end)))))

(provide 'emacspire-repl)
;;; emacspire-repl.el ends here
