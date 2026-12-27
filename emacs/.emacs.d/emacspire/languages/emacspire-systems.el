;;; emacspire-systems.el --- Zig, Nix and D -*- lexical-binding: t; -*-

;;; Commentary:

;; The systems languages.  Each comes from its own mode package, installed when
;; a file of that language opens.  zls serves Zig, and nil serves Nix.  The
;; language's own tools run and test the code.

;;; Code:

(require 'emacspire-lang-registry)

(emacspire-lang-define "zig"
  :files '("\\.zig\\'")
  :markers '("build.zig")
  :modes '(zig-mode)
  :packages '(zig-mode)
  :servers '(("zls"))
  :run "zig run %f"
  :test '(:file "zig test %f" :project "zig build test"))

(emacspire-lang-define "nix"
  :files '("\\.nix\\'")
  :markers '("flake.nix")
  :modes '(nix-mode)
  :packages '(nix-mode)
  :servers '(("nil")))

(emacspire-lang-define "d"
  :files '("\\.d\\'")
  :markers '("dub.json")
  :modes '(d-mode)
  :packages '(d-mode)
  :run "rdmd %f"
  :test '(:project "dub test"))

(provide 'emacspire-systems)
;;; emacspire-systems.el ends here
