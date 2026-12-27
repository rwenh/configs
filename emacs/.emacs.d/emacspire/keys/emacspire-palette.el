;;; emacspire-palette.el --- A command palette built from the key registry -*- lexical-binding: t; -*-

;;; Commentary:

;; One list of every command emacspire binds, with its key and description.  Choosing
;; a line runs the command.  The list is read from the registry, so it cannot drift
;; from the bindings.  It uses only completing-read, so it works with or without a
;; completion package; Vertico styles it when that is installed.

;;; Code:

(require 'cl-lib)
(require 'emacspire-keys)

(defun emacspire-palette-entries ()
  "Return (LABEL . COMMAND) for every declared key whose command is loaded.
LABEL shows the key, the command and the description on one line."
  (let (entries)
    (dolist (binding (reverse emacspire-keys--bindings))
      (let ((key (nth 0 binding))
            (command (nth 1 binding))
            (label (nth 2 binding)))
        (when (and (symbolp command) (fboundp command))
          (push (cons (format "%-14s %-44s %s" key command (or label ""))
                      command)
                entries))))
    (nreverse entries)))

(defun emacspire-palette ()
  "Choose a command from the emacspire command list, and run it."
  (interactive)
  (let* ((entries (emacspire-palette-entries))
         (choice (completing-read "emacspire command: " (mapcar #'car entries) nil t))
         (command (cdr (assoc choice entries))))
    (call-interactively command)))

(provide 'emacspire-palette)
;;; emacspire-palette.el ends here
