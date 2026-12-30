;;; emacspire-database-test.el --- Connection settings and dotted names -*- lexical-binding: t; -*-

;;; Code:

(require 'emacspire-test-helper)
(require 'emacspire-database)

(ert-deftest emacspire-database-dotted-connection-names-keep-their-settings ()
  "A dot inside a connection name must not move its settings to another name."
  (let ((groups (emacspire-database--group
                 '(("prod.db.host" . "db.example")
                   ("prod.db.user" . "reader")
                   ("scratch.product" . "sqlite")))))
    (should (equal "db.example" (cdr (assq 'host (cdr (assoc "prod.db" groups))))))
    (should (equal "reader" (cdr (assq 'user (cdr (assoc "prod.db" groups))))))
    (should (equal "sqlite" (cdr (assq 'product (cdr (assoc "scratch" groups))))))
    (should-not (assoc "prod" groups))))

(ert-deftest emacspire-database-a-key-without-a-dot-is-ignored ()
  (should-not (emacspire-database--group '(("nodot" . "x")))))

(provide 'emacspire-database-test)
;;; emacspire-database-test.el ends here
