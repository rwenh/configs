;;; emacspire-php.el --- PHP: php-mode, intelephense and PHPUnit -*- lexical-binding: t; -*-

;;; Commentary:

;; PHP comes from php-mode, installed when a PHP file opens.  intelephense
;; serves the code, psysh runs the REPL, and PHPUnit runs the tests from the
;; project's vendor directory.

;;; Code:

(require 'emacspire-lang-registry)

(emacspire-lang-define "php"
  :modes '(php-mode)
  :packages '(php-mode)
  :servers '(("intelephense" "--stdio"))
  :run "php %f"
  :repl '("psysh")
  :test '(:file "vendor/bin/phpunit %f" :project "vendor/bin/phpunit"))

(provide 'emacspire-php)
;;; emacspire-php.el ends here
