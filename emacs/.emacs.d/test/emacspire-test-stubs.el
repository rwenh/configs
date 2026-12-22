;;; emacspire-test-stubs.el --- Ignore use-package while testing -*- lexical-binding: t; -*-

;;; Commentary:
;; Tests run without packages.  Package modules can still be loaded, so their
;; pure functions can be tested, if their use-package forms are ignored.  This
;; stub does exactly that.  The compile check uses test/compile-stubs.el instead,
;; which keeps :init and :config bodies so they get compiled.

;;; Code:

(defmacro use-package (&rest _args)
  "Ignore the form: packages are not installed while testing."
  nil)

(provide 'emacspire-test-stubs)
;;; emacspire-test-stubs.el ends here
