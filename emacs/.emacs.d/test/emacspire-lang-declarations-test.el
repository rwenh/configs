;;; emacspire-lang-declarations-test.el --- Every declared language is well formed -*- lexical-binding: t; -*-

;;; Code:

(require 'emacspire-test-helper)
(require 'emacspire-lang-registry)

(ert-deftest emacspire-lang-every-declaration-is-well-formed ()
  (emacspire-test-load-languages)
  (should emacspire-lang--table)
  (dolist (entry emacspire-lang--table)
    (let ((name (car entry)) (plist (cdr entry)))
      (should (stringp name))
      (should (plist-get plist :modes))
      (should (or (plist-get plist :files) (plist-get plist :markers)))
      (dolist (pattern (plist-get plist :files))
        (should (stringp pattern))
        (should-not (condition-case nil (progn (string-match-p pattern "") nil)
                      (error t))))
      (dolist (marker (plist-get plist :markers))
        (should (stringp marker)))
      (dolist (server (plist-get plist :servers))
        (should (and (consp server) (stringp (car server))))))))

(ert-deftest emacspire-lang-each-language-file-declares-what-it-names ()
  "Every language file declares at least one language, and each name it declares
is in the routing table, so a file that failed to load cannot go unnoticed."
  (emacspire-test-load-languages)
  (dolist (file (directory-files (expand-file-name "emacspire/languages" emacspire-test-root)
                                 t "\\`emacspire-.*\\.el\\'"))
    (unless (string-match-p "registry" file)
      (with-temp-buffer
        (insert-file-contents file)
        (goto-char (point-min))
        (let (names)
          (while (re-search-forward "(emacspire-lang-define \"\\([^\"]+\\)\"" nil t)
            (push (match-string 1) names))
          (should names)
          (dolist (name names)
            (should (assoc name emacspire-lang--table))))))))

(ert-deftest emacspire-lang-redefining-a-language-does-not-grow-the-eglot-table ()
  "Evaluating a declaration again must replace its server entry, not add another."
  (require 'eglot)
  (let ((eglot-server-programs nil))
    (emacspire-lang-define "zz-redefine" :modes '(zz-redefine-mode)
                           :servers '(("sh")))
    (emacspire-lang-define "zz-redefine" :modes '(zz-redefine-mode)
                           :servers '(("sh")))
    (should (= 1 (cl-count-if (lambda (entry) (equal (car entry) '(zz-redefine-mode)))
                              eglot-server-programs)))))

(ert-deftest emacspire-lang-grammar-question-waits-until-the-file-is-open ()
  "The grammar prompt is scheduled, so it cannot hold up find-file."
  (let ((asked nil) (scheduled nil))
    (cl-letf (((symbol-function 'emacspire-lang-entry-for-file)
               (lambda (_file) '(:name "zz" :modes (text-mode))))
              ((symbol-function 'emacspire-lang-prepare) #'ignore)
              ((symbol-function 'emacspire-lang-enable-here) #'ignore)
              ((symbol-function 'emacspire-lang--offer-grammar) (lambda (_spec) (setq asked t)))
              ((symbol-function 'run-at-time) (lambda (&rest args) (push args scheduled))))
      (with-temp-buffer
        (setq buffer-file-name "/tmp/emacspire-zz-file.zz")
        (emacspire-lang--on-find-file)
        (setq buffer-file-name nil)))
    (should-not asked)
    (should (= 1 (length scheduled)))
    (should (eq 'emacspire-lang--offer-grammar (nth 2 (car scheduled))))))

(provide 'emacspire-lang-declarations-test)
;;; emacspire-lang-declarations-test.el ends here
