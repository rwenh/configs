;;; emacspire-menus.el --- Menus for the most used commands -*- lexical-binding: t; -*-

;;; Commentary:

;; A menu stays open while its keys are pressed, so several commands can run in
;; a row.  The menus use transient, which is part of Emacs 29, so they need no
;; package and generate nothing per key.  Three menus cover windows, text size,
;; and the emacspire inspection commands.  The keys that open them are declared
;; in the key registry.

;;; Code:

(require 'transient)

(defun emacspire-menu-text-scale-reset ()
  "Return the text size to its default."
  (interactive)
  (text-scale-set 0))

(transient-define-prefix emacspire-menu-window ()
  "Window commands.  Press a key; the menu stays open for the next one."
  [["Split"
    ("s" "sensibly" emacspire-windows-split-sensibly :transient t)
    ("t" "toggle direction" emacspire-windows-toggle-split-direction :transient t)]
   ["Move"
    ("o" "other window" other-window :transient t)
    ("w" "swap with next" emacspire-windows-swap-buffers :transient t)
    ("f" "new frame" emacspire-windows-new-frame-with-buffer)]
   ["Close"
    ("k" "side windows" emacspire-windows-kill-side-windows :transient t)
    ("q" "quit" transient-quit-one)]])

(transient-define-prefix emacspire-menu-text-scale ()
  "Text size.  Press + or -; the menu stays open."
  [["Size"
    ("+" "bigger" text-scale-increase :transient t)
    ("-" "smaller" text-scale-decrease :transient t)
    ("0" "reset" emacspire-menu-text-scale-reset :transient t)]
   ["Close"
    ("q" "quit" transient-quit-one)]])

(transient-define-prefix emacspire-menu-inspect ()
  "emacspire: inspect the health, configuration, start, and keys."
  [["Inspect"
    ("h" "health" emacspire-health-show)
    ("c" "configuration" emacspire-config-show)
    ("t" "start timeline" emacspire-timeline)
    ("s" "security audit" emacspire-safety-show)
    ("k" "key map" emacspire-keys-show)
    ("m" "toggle theme" emacspire-theme-toggle)]])

(provide 'emacspire-menus)
;;; emacspire-menus.el ends here
