;;; emacspire-spelling-test.el --- Flyspell turns on only when its dictionary exists -*- lexical-binding: t; -*-

;;; Code:

(require 'emacspire-test-helper)
(require 'emacspire-config)
(require 'emacspire-spelling)
;; Makes the ispell-* let-bindings below dynamic, so they are restored after each test.
(require 'ispell)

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

(ert-deftest emacspire-spelling-hunspell-search-path-lines-are-not-dictionaries ()
  ;; A search-path line that begins with "/" must not be read as a dictionary.
  (should (equal '("en_US")
                 (emacspire-spelling--parse-dictionaries
                  "/usr/bin/hunspell"
                  (concat "SEARCH PATH:\n/usr/share/hunspell\n"
                          "AVAILABLE DICTIONARIES (path is not mandatory for -d option):\n"
                          "/usr/share/hunspell/en_US\n"
                          "Can't open affix or dictionary files for dictionary named \"default\".\n")))))

(ert-deftest emacspire-spelling-hunspell-listing-with-only-a-search-path-gives-nothing ()
  (should-not (emacspire-spelling--parse-dictionaries
               "/usr/bin/hunspell"
               (concat "SEARCH PATH:\n.::/usr/share/hunspell\n"))))

(ert-deftest emacspire-spelling-hunspell-listing-reads-several-dictionaries-in-order ()
  (should (equal '("en_US" "en_GB")
                 (emacspire-spelling--parse-dictionaries
                  "/usr/bin/hunspell"
                  (concat "SEARCH PATH:\n.::/usr/share/hunspell:/usr/share/myspell\n"
                          "AVAILABLE DICTIONARIES (path is not mandatory for -d option):\n"
                          "/usr/share/hunspell/en_US\n"
                          "/usr/share/hunspell/en_GB\n")))))

(ert-deftest emacspire-spelling-hunspell-listing-reads-the-shape-of-real-output ()
  ;; Shape of hunspell -D output on Ubuntu 24.04: one long search path line,
  ;; a dictionary section, then an error line for the default dictionary.
  (should (equal '("en_US")
                 (emacspire-spelling--parse-dictionaries
                  "/usr/bin/hunspell"
                  (concat "SEARCH PATH:\n"
                          ".::/usr/share/hunspell:/usr/share/myspell:/usr/share/myspell/dicts:"
                          "/Library/Spelling:/root/Library/Spelling\n"
                          "AVAILABLE DICTIONARIES (path is not mandatory for -d option):\n"
                          "/usr/share/hunspell/en_US\n"
                          "Can't open affix or dictionary files for dictionary named \"default\".\n")))))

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

;;;; Checker choice and the no-checker path

(ert-deftest emacspire-spelling-program-prefers-aspell-then-hunspell ()
  (cl-letf (((symbol-function 'executable-find)
             (lambda (name) (and (member name '("aspell" "hunspell"))
                                 (concat "/usr/bin/" name)))))
    (should (equal "aspell" (emacspire-spelling-program))))
  (cl-letf (((symbol-function 'executable-find)
             (lambda (name) (and (equal name "hunspell") "/usr/bin/hunspell"))))
    (should (equal "hunspell" (emacspire-spelling-program))))
  (cl-letf (((symbol-function 'executable-find) (lambda (_name) nil)))
    (should-not (emacspire-spelling-program))))

(ert-deftest emacspire-spelling-without-a-checker-setup-is-off-and-unhooked ()
  (let ((emacspire-runtime-errors nil)
        (text-mode-hook (list #'emacspire-spelling--text-on))
        (prog-mode-hook (list #'emacspire-spelling--prog-on)))
    (emacspire-spelling-test--with-fake-flyspell
      (let ((emacspire-config--current
             (emacspire-spelling-test--build emacspire-spelling-test--on)))
        (cl-letf (((symbol-function 'emacspire-spelling-program) (lambda () nil)))
          (should-not (emacspire-spelling-setup)))))
    (should-not (memq #'emacspire-spelling--text-on text-mode-hook))
    (should-not (memq #'emacspire-spelling--prog-on prog-mode-hook))
    ;; The missing checker is a health warning, not a runtime error.
    (should-not emacspire-runtime-errors)))

(ert-deftest emacspire-spelling-health-warns-when-no-checker-is-installed ()
  (let ((emacspire-config--current
         (emacspire-spelling-test--build emacspire-spelling-test--on)))
    (cl-letf (((symbol-function 'emacspire-spelling-program) (lambda () nil)))
      (let ((result (funcall (cdr (assoc "spelling" emacspire-health--checks)))))
        (should (eq 'warn (car result)))
        (should (string-match-p "aspell or hunspell" (cdr result)))))))

(ert-deftest emacspire-spelling-health-is-ok-when-spelling-is-off-even-without-a-checker ()
  (let ((emacspire-config--current
         (emacspire-spelling-test--build emacspire-spelling-test--off)))
    (cl-letf (((symbol-function 'emacspire-spelling-program) (lambda () nil)))
      (let ((result (funcall (cdr (assoc "spelling" emacspire-health--checks)))))
        (should (eq 'ok (car result)))))))

;;;; Reload updates the buffers that are already open

(defun emacspire-spelling-test--build (text)
  "Return the config built from TEXT, written to a temporary file."
  (let ((file (emacspire-test-write-file text)))
    (unwind-protect (emacspire-config-build file)
      (delete-file file))))

(defun emacspire-spelling-test--mode-state (arg current)
  "Return the state a minor mode takes when called with ARG, from CURRENT.
As in Emacs: no argument toggles, 1 turns on, -1 turns off."
  (cond ((eq arg -1) nil)
        ((null arg) (not current))
        (t t)))

(defmacro emacspire-spelling-test--with-fake-flyspell (&rest body)
  "Run BODY with the two Flyspell modes replaced by flags on each buffer.
The fakes record only whether a mode is on, so these tests need no checker.
A checker and dictionary are reported as installed."
  (declare (indent 0))
  `(cl-letf (((symbol-function 'flyspell-mode)
              (lambda (&optional arg)
                (setq-local flyspell-mode (emacspire-spelling-test--mode-state
                                           arg (bound-and-true-p flyspell-mode)))))
             ((symbol-function 'flyspell-prog-mode)
              (lambda (&optional arg)
                (setq-local flyspell-prog-mode (emacspire-spelling-test--mode-state
                                                arg (bound-and-true-p flyspell-prog-mode)))))
             ((symbol-function 'emacspire-spelling-program)
              (lambda () "/usr/bin/hunspell"))
             ((symbol-function 'emacspire-spelling--installed-dictionaries)
              (lambda (_program) '("en_US"))))
     ,@body))

(defconst emacspire-spelling-test--on
  "spelling:\n  enable: true\n  language: en_US\n")

(defconst emacspire-spelling-test--off
  "spelling:\n  enable: false\n")

(ert-deftest emacspire-spelling-reload-registers-the-buffer-aware-entry-point ()
  (should (memq #'emacspire-spelling-reload emacspire-config-reload-hook))
  (should-not (memq #'emacspire-spelling-setup emacspire-config-reload-hook)))

(ert-deftest emacspire-spelling-reload-off-turns-flyspell-off-in-open-buffers ()
  (let ((emacspire-runtime-errors nil)
        (text-mode-hook nil)
        (prog-mode-hook nil)
        (ispell-program-name "hunspell")
        (ispell-dictionary "en_US"))
    (emacspire-spelling-test--with-fake-flyspell
      (let ((text (generate-new-buffer "text"))
            (prog (generate-new-buffer "prog")))
        (unwind-protect
            (progn
              (with-current-buffer text (text-mode) (emacspire-spelling--text-on))
              (with-current-buffer prog (prog-mode) (emacspire-spelling--prog-on))
              (should (buffer-local-value 'flyspell-mode text))
              (should (buffer-local-value 'flyspell-prog-mode prog))
              (let ((emacspire-config--current (emacspire-spelling-test--build
                                                emacspire-spelling-test--off)))
                (emacspire-spelling-reload))
              (should-not (with-current-buffer text (bound-and-true-p flyspell-mode)))
              (should-not (with-current-buffer prog (bound-and-true-p flyspell-prog-mode))))
          (mapc #'kill-buffer (list text prog)))))))

(ert-deftest emacspire-spelling-reload-on-starts-flyspell-where-it-applies-only ()
  (let ((emacspire-runtime-errors nil)
        (text-mode-hook nil)
        (prog-mode-hook nil)
        (ispell-program-name "hunspell")
        (ispell-dictionary "en_US"))
    (emacspire-spelling-test--with-fake-flyspell
      (let ((emacspire-config--current (emacspire-spelling-test--build
                                        emacspire-spelling-test--off)))
        (should-not (emacspire-spelling-setup)))
      (let ((text (generate-new-buffer "text"))
            (prog (generate-new-buffer "prog"))
            (plain (generate-new-buffer "plain")))
        (unwind-protect
            (progn
              (with-current-buffer text (text-mode))
              (with-current-buffer prog (prog-mode))
              (with-current-buffer plain (fundamental-mode))
              (let ((emacspire-config--current (emacspire-spelling-test--build
                                                emacspire-spelling-test--on)))
                (emacspire-spelling-reload))
              (should (with-current-buffer text (bound-and-true-p flyspell-mode)))
              (should (with-current-buffer prog (bound-and-true-p flyspell-prog-mode)))
              (should-not (with-current-buffer prog (bound-and-true-p flyspell-mode)))
              (should-not (with-current-buffer plain (bound-and-true-p flyspell-mode)))
              (should-not (with-current-buffer plain (bound-and-true-p flyspell-prog-mode))))
          (mapc #'kill-buffer (list text prog plain)))))))

(ert-deftest emacspire-spelling-reload-on-twice-keeps-flyspell-on ()
  (let ((emacspire-runtime-errors nil)
        (text-mode-hook nil)
        (prog-mode-hook nil)
        (ispell-program-name "hunspell")
        (ispell-dictionary "en_US"))
    (emacspire-spelling-test--with-fake-flyspell
      (let ((text (generate-new-buffer "text")))
        (unwind-protect
            (progn
              (with-current-buffer text (text-mode) (emacspire-spelling--text-on))
              (let ((emacspire-config--current (emacspire-spelling-test--build
                                                emacspire-spelling-test--on)))
                ;; Check after each reload: two toggles would cancel out at the end.
                (emacspire-spelling-reload)
                (should (buffer-local-value 'flyspell-mode text))
                (emacspire-spelling-reload)
                (should (buffer-local-value 'flyspell-mode text))))
          (kill-buffer text))))))

(provide 'emacspire-spelling-test)
;;; emacspire-spelling-test.el ends here

