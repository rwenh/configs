;;; emacspire-ruby.el --- Ruby: run, RSpec and solargraph -*- lexical-binding: t; -*-

;;; Commentary:

;; Ruby is built into Emacs (ruby-mode, and ruby-ts-mode on tree-sitter).
;; solargraph serves the code, irb runs the REPL, and RSpec runs the tests
;; through Bundler.

;;; Code:

(require 'emacspire-lang-registry)

(emacspire-lang-define "ruby"
  :modes '(ruby-mode ruby-ts-mode)
  :grammar 'ruby
  :servers '(("solargraph" "stdio"))
  :run "ruby %f"
  :repl '("irb")
  :test '(:file "bundle exec rspec %f"
          :project "bundle exec rspec"
          :point "bundle exec rspec %f -e %s"))

(provide 'emacspire-ruby)
;;; emacspire-ruby.el ends here
