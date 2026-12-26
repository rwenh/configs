;;; emacspire-spelling-test.el --- Flyspell turns on only when its dictionary exists -*- lexical-binding: t; -*-

;;; Code:

(require 'emacspire-test-helper)
(require 'emacspire-config)
(require 'emacspire-spelling)

(defmacro emacspire-spelling-test--with-language (language &rest body)
  "Run BODY with spelling.language set to LANGUAGE, read from a temporary file."
  (declare (indent 1))
  `(let* ((file (emacspire-test-write-file
                 (format "spelling:\n  enable: true\n  language: %s\n" ,language)))
          (emacspire-config--current
           (unwind-protect (emacspire-config-build file)
             (delete-file file))))
     ,@body))

(ert-deftest emacspire-spelling-hunspell-listing-gives-the-dictionary-names ()
  (should (equal '("en_US")
                 (emacspire-spelling--parse-dictionaries
                  "/usr/bin/hunspell"
                  (concat "SEARCH PATH:\n.::/usr/share/hunspell\n"
                          "AVAILABLE DICTIONARIES (path is not mandatory for -d option):\n"
                          "/usr/share/hunspell/en_US\n")))))

(ert-deftest emacspire-spelling-aspell-listing-gives-the-dictionary-names ()
  (let ((names (emacspire-spelling--parse-dictionaries "/usr/bin/aspell" "en_US\nen_GB\n")))
    (should (member "en_US" names))
    (should-not (member "fr" names))))

(ert-deftest emacspire-spelling-a-missing-dictionary-turns-flyspell-off ()
  (emacspire-spelling-test--with-language "xx_XX"
    (let ((emacspire-runtime-errors nil)
          (text-mode-hook nil)
          (prog-mode-hook nil))
      (cl-letf (((symbol-function 'emacspire-spelling-program)
                 (lambda () "/usr/bin/hunspell"))
                ((symbol-function 'emacspire-spelling--installed-dictionaries)
                 (lambda (_program) '("en_US"))))
        (should-not (emacspire-spelling-setup)))
      (should-not text-mode-hook)
      (should-not prog-mode-hook)
      (should (member "spelling" (mapcar #'car emacspire-runtime-errors))))))

(ert-deftest emacspire-spelling-an-installed-dictionary-turns-flyspell-on ()
  (emacspire-spelling-test--with-language "en_US"
    (let ((emacspire-runtime-errors nil)
          (text-mode-hook nil)
          (prog-mode-hook nil)
          (ispell-program-name "hunspell")
          (ispell-dictionary "en_US"))
      (cl-letf (((symbol-function 'emacspire-spelling-program)
                 (lambda () "/usr/bin/hunspell"))
                ((symbol-function 'emacspire-spelling--installed-dictionaries)
                 (lambda (_program) '("en_US"))))
        (should (emacspire-spelling-setup)))
      (should (memq #'emacspire-spelling--text-on text-mode-hook))
      (should (memq #'emacspire-spelling--prog-on prog-mode-hook))
      (should-not emacspire-runtime-errors))))

(ert-deftest emacspire-spelling-health-warns-about-a-missing-dictionary ()
  (emacspire-spelling-test--with-language "xx_XX"
    (cl-letf (((symbol-function 'emacspire-spelling-program)
               (lambda () "/usr/bin/hunspell"))
              ((symbol-function 'emacspire-spelling--installed-dictionaries)
               (lambda (_program) '("en_US"))))
      (let ((result (funcall (cdr (assoc "spelling" emacspire-health--checks)))))
        (should (eq 'warn (car result)))
        (should (string-match-p "xx_XX" (cdr result)))))))

(ert-deftest emacspire-spelling-turning-it-off-removes-the-hooks ()
  (let* ((file (emacspire-test-write-file "spelling:\n  enable: false\n"))
         (emacspire-config--current (unwind-protect (emacspire-config-build file)
                                      (delete-file file)))
         (emacspire-runtime-errors nil)
         (text-mode-hook (list #'emacspire-spelling--text-on))
         (prog-mode-hook (list #'emacspire-spelling--prog-on)))
    (should-not (emacspire-spelling-setup))
    (should-not (memq #'emacspire-spelling--text-on text-mode-hook))
    (should-not (memq #'emacspire-spelling--prog-on prog-mode-hook))))

(ert-deftest emacspire-spelling-flyspell-gets-a-locale-for-hunspell-when-lang-is-unset ()
  (let ((process-environment (cl-remove-if (lambda (s) (string-prefix-p "LANG=" s))
                                           process-environment))
        (ispell-dictionary "en_US")
        (seen nil))
    (emacspire-spelling--with-locale
     (lambda () (setq seen (getenv "LANG"))))
    (should (equal "en_US.UTF-8" seen))
    (should-not (getenv "LANG"))))

(ert-deftest emacspire-spelling-flyspell-keeps-the-session-locale-when-lang-is-set ()
  (let ((process-environment (cons "LANG=de_DE.UTF-8"
                                   (cl-remove-if (lambda (s) (string-prefix-p "LANG=" s))
                                                 process-environment)))
        (ispell-dictionary "en_US")
        (seen nil))
    (emacspire-spelling--with-locale
     (lambda () (setq seen (getenv "LANG"))))
    (should (equal "de_DE.UTF-8" seen))))

(provide 'emacspire-spelling-test)
;;; emacspire-spelling-test.el ends here

