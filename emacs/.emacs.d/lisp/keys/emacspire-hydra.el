;;; emacspire-hydra.el --- Menus for the most used commands -*- lexical-binding: t; -*-

;;; Commentary:

;; A hydra is a menu that stays open: press a letter, the command runs, and the
;; menu waits for the next one.  Three menus cover windows, text size and the
;; emacspire inspection commands.  Their keys are declared in the key registry.

;;; Code:

(use-package hydra
  :demand t)

(defhydra emacspire-hydra-window (:hint nil :color pink)
  "
Windows: _s_ split sensibly  _t_ toggle split  _w_ swap  _f_ new frame
         _o_ other window    _k_ close side windows     _q_ quit
"
  ("s" emacspire-windows-split-sensibly)
  ("t" emacspire-windows-toggle-split-direction)
  ("w" emacspire-windows-swap-buffers)
  ("f" emacspire-windows-new-frame-with-buffer)
  ("o" other-window)
  ("k" emacspire-windows-kill-side-windows)
  ("q" nil "quit" :color blue))

(defhydra emacspire-hydra-text-scale (:hint nil)
  "Text size: _+_ bigger  _-_ smaller  _0_ reset  _q_ quit"
  ("+" text-scale-increase)
  ("-" text-scale-decrease)
  ("0" (lambda () (interactive) (text-scale-set 0)))
  ("q" nil "quit" :color blue))

(defhydra emacspire-hydra-inspect (:hint nil :color blue)
  "
emacspire: _h_ health  _c_ config  _t_ timeline  _s_ security
           _k_ keys    _m_ theme   _q_ quit
"
  ("h" emacspire-health-show)
  ("c" emacspire-config-show)
  ("t" emacspire-timeline)
  ("s" emacspire-safety-show)
  ("k" emacspire-keys-show)
  ("m" emacspire-theme-toggle)
  ("q" nil "quit"))

(provide 'emacspire-hydra)
;;; emacspire-hydra.el ends here
