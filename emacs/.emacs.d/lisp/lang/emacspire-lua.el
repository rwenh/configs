;;; emacspire-lua.el --- Lua: lua-mode, lua-language-server and busted -*- lexical-binding: t; -*-

;;; Commentary:

;; Lua comes from lua-mode, installed when a Lua file opens.  lua-language-server
;; serves the code, and busted runs the tests.

;;; Code:

(require 'emacspire-lang-registry)

(emacspire-lang-define "lua"
  :modes '(lua-mode)
  :packages '(lua-mode)
  :servers '(("lua-language-server"))
  :run "lua %f"
  :repl '("lua")
  :test '(:file "busted %f" :project "busted"))

(provide 'emacspire-lua)
;;; emacspire-lua.el ends here
