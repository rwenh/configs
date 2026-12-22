;;; emacspire-dart.el --- Dart: dart-mode, the Dart language server and tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Dart comes from dart-mode, installed when a Dart file opens.  The Dart
;; language server is built into the Dart SDK.  `dart test' runs the tests.

;;; Code:

(require 'emacspire-lang-registry)

(emacspire-lang-define "dart"
  :modes '(dart-mode)
  :packages '(dart-mode)
  :servers '(("dart" "language-server" "--protocol=lsp"))
  :run "dart run %f"
  :test '(:project "dart test" :file "dart test %f"))

(provide 'emacspire-dart)
;;; emacspire-dart.el ends here
