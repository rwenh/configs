;;; emacspire-writing.el --- Writing: wrapped prose, a word count -*- lexical-binding: t; -*-

;;; Commentary:

;; For prose: `emacspire-writing-toggle' wraps lines at the width writing.width sets
;; and turns on spell checking when it is available.  Turning it off restores the
;; buffer's own settings.  `emacspire-writing-count' shows words and characters for
;; the region, or for the whole buffer when there is no region.  Built in: no package.

;;; Code:

(require 'emacspire-config)

(defvar-local emacspire-writing--saved nil
  "The settings the buffer had before writing mode.  Turning the mode off
restores them.")

;;;###autoload
(defun emacspire-writing-toggle ()
  "Turn writing mode on or off for this buffer."
  (interactive)
  (if emacspire-writing--saved
      (progn
        (visual-line-mode (if (alist-get 'visual-line emacspire-writing--saved) 1 -1))
        (setq fill-column (alist-get 'fill-column emacspire-writing--saved))
        (when (fboundp 'flyspell-mode)
          (flyspell-mode (if (alist-get 'flyspell emacspire-writing--saved) 1 -1)))
        (setq emacspire-writing--saved nil)
        (message "Writing mode off"))
    (setq emacspire-writing--saved
          (list (cons 'visual-line (bound-and-true-p visual-line-mode))
                (cons 'fill-column fill-column)
                (cons 'flyspell (bound-and-true-p flyspell-mode))))
    (setq fill-column (emacspire-config-get "writing.width" 72))
    (visual-line-mode 1)
    (when (fboundp 'flyspell-mode)
      (flyspell-mode 1))
    (message "Writing mode on: lines wrap at %d" fill-column)))

;;;###autoload
(defun emacspire-writing-count ()
  "Show the words and characters of the region, or of the whole buffer."
  (interactive)
  (let ((start (if (use-region-p) (region-beginning) (point-min)))
        (end (if (use-region-p) (region-end) (point-max))))
    (message "%s: %d words, %d characters"
             (if (use-region-p) "Region" "Buffer")
             (count-words start end)
             (- end start))))

(provide 'emacspire-writing)
;;; emacspire-writing.el ends here
