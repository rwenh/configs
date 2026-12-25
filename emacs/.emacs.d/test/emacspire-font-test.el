;;; emacspire-font-test.el --- Font families come from config.yml -*- lexical-binding: t; -*-

;;; Code:

(require 'emacspire-test-helper)
(require 'emacspire-config)
(require 'emacspire-font)

(defmacro emacspire-font-test--with-config (text &rest body)
  "Run BODY with TEXT as the active configuration."
  (declare (indent 1))
  `(let* ((file (emacspire-test-write-file ,text))
          (emacspire-config--current
           (unwind-protect (emacspire-config-build file)
             (delete-file file))))
     ,@body))

(ert-deftest emacspire-font-variable-family-is-read-from-config ()
  (emacspire-font-test--with-config "font:\n  variable-family: Iosevka\n"
    (should (equal "Iosevka" (emacspire-font--variable-family)))))

(ert-deftest emacspire-font-an-empty-variable-family-leaves-that-face-alone ()
  (emacspire-font-test--with-config "font:\n  variable-family: \"\"\n"
    (should-not (emacspire-font--variable-family))))

(ert-deftest emacspire-font-fallbacks-are-read-from-config ()
  (emacspire-font-test--with-config "font:\n  fallbacks: [Hack, Monospace]\n"
    (should (equal "Hack" (emacspire-font-choose "Missing" '("Hack") (emacspire-font--fallbacks))))))

(ert-deftest emacspire-font-default-fallbacks-match-the-schema ()
  (should (equal emacspire-font--default-fallbacks
                 (nth 2 (assoc "font.fallbacks" emacspire-config-schema)))))

(provide 'emacspire-font-test)
;;; emacspire-font-test.el ends here
