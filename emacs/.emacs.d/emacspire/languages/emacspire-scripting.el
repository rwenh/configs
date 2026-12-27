;;; emacspire-scripting.el --- Ruby, Lua, PHP and shell: scripting languages -*- lexical-binding: t; -*-

;;; Commentary:

;; The scripting languages declared together: Ruby, Lua, PHP and shell.  Each
;; declaration says which modes it owns, which package supplies them, its language
;; server, and how a file is run and tested.  Declarations load at startup; packages
;; install when the first file of that language opens.

;;; Code:

(require 'emacspire-lang-registry)

(emacspire-lang-define "ruby"
  :files '("\\.rb\\'" "\\.rake\\'" "Gemfile\\'" "Rakefile\\'")
  :markers '("Gemfile")
  :modes '(ruby-mode ruby-ts-mode)
  :grammar 'ruby
  :servers '(("solargraph" "stdio"))
  :run "ruby %f"
  :repl '("irb")
  :test '(:file "bundle exec rspec %f"
          :project "bundle exec rspec"
          :point "bundle exec rspec %f -e %s"))

(emacspire-lang-define "lua"
  :files '("\\.lua\\'")
  :modes '(lua-mode)
  :packages '(lua-mode)
  :servers '(("lua-language-server"))
  :run "lua %f"
  :repl '("lua")
  :test '(:file "busted %f" :project "busted"))

(emacspire-lang-define "php"
  :files '("\\.php\\'")
  :markers '("composer.json")
  :modes '(php-mode)
  :packages '(php-mode)
  :servers '(("intelephense" "--stdio"))
  :run "php %f"
  :repl '("psysh")
  :test '(:file "vendor/bin/phpunit %f" :project "vendor/bin/phpunit"))

(emacspire-lang-define "shell"
  :files '("\\.sh\\'" "\\.bash\\'" "\\.zsh\\'")
  :modes '(sh-mode bash-ts-mode)
  :grammar 'bash
  :servers '(("bash-language-server" "start"))
  :run "bash %f"
  :repl '("bash")
  :test '(:file "bats %f" :project "bats test/"))

(provide 'emacspire-scripting)
;;; emacspire-scripting.el ends here
