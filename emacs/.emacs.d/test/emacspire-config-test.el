;;; emacspire-config-test.el --- Tests for the typed config loader -*- lexical-binding: t; -*-

;;; Code:

(require 'emacspire-test-helper)
(require 'emacspire-config)

(defun emacspire-config-test--build (text &optional env)
  "Build a configuration from TEXT, optionally forcing environment ENV."
  (let ((file (emacspire-test-write-file text)))
    (unwind-protect
        (emacspire-test-with-environment env
          (emacspire-config-build file))
      (delete-file file))))

(ert-deftest emacspire-config-parses-maps-block-lists-and-flow-lists ()
  (let* ((lexed (emacspire-config--tokenize
                 "a:\n  b: 1\n  c:\n    - x\n    - \"y z\"\nd: [p, \"q r\"]  # tail\n"))
         (parsed (emacspire-config--parse-tokens (car lexed))))
    (should (null (cdr lexed)))
    (should (null (cdr parsed)))
    (should (equal (car parsed)
                   '((a (b . "1") (c "x" "y z")) (d "p" "q r"))))))

(ert-deftest emacspire-config-reports-syntax-errors-with-line-numbers ()
  (let* ((lexed (emacspire-config--tokenize "a:\n  b: 1\nnot a key\n"))
         (errors (cdr (emacspire-config--parse-tokens (car lexed)))))
    (should (= 3 (car (car errors))))
    (should (string-match-p "expected 'key: value'" (cdr (car errors))))))

(ert-deftest emacspire-config-rejects-tab-indentation ()
  (should (equal (cdr (emacspire-config--tokenize "a:\n\tb: 1\n"))
                 '((2 . "tabs are not allowed for indentation; use spaces")))))

(ert-deftest emacspire-config-strips-comments-but-not-hashes-inside-quotes ()
  (should (equal (emacspire-config--strip-comment "value # note") "value"))
  (should (equal (emacspire-config--strip-comment "\"a #b\" # c") "\"a #b\""))
  (should (equal (emacspire-config--strip-comment "a#b") "a#b"))
  (should (equal (emacspire-config--strip-comment "don't stop # here") "don't stop")))

(ert-deftest emacspire-config-null-and-empty-are-absent ()
  (should (null (emacspire-config--unscalar "~")))
  (should (null (emacspire-config--unscalar "null")))
  (should (null (emacspire-config--unscalar "")))
  (should (equal (emacspire-config--unscalar "'x y'") "x y")))

(ert-deftest emacspire-config-keeps-false-as-text-for-the-schema-to-decide ()
  (let* ((lexed (emacspire-config--tokenize "features:\n  beacon: false\n"))
         (tree (car (emacspire-config--parse-tokens (car lexed)))))
    (should (equal (alist-get 'beacon (alist-get 'features tree)) "false"))))

(ert-deftest emacspire-config-booleans-keep-false-distinct-from-missing ()
  (let* ((values (plist-get (emacspire-config-test--build
                             "features:\n  beacon: false\n  pulsar: true\n")
                            :values)))
    ;; A stored nil is still present: gethash returns nil, not the default.
    (should (null (gethash "features.beacon" values 'missing)))
    (should (eq t (gethash "features.pulsar" values)))))

(ert-deftest emacspire-config-coerces-symbols-paths-and-lists ()
  (let* ((values (plist-get (emacspire-config-test--build
                             (concat "general:\n  theme: ef-light\n"
                                     "workspace:\n  state-file: var/x\n"
                                     "project:\n  ignored-directories:\n    - build\n"))
                            :values)))
    (should (eq 'ef-light (gethash "general.theme" values)))
    (should (equal (expand-file-name "var/x" user-emacs-directory)
                   (gethash "workspace.state-file" values)))
    (should (equal '("build") (gethash "project.ignored-directories" values)))
    (should (stringp (gethash "general.font" values)))))

(ert-deftest emacspire-config-invalid-values-fall-back-to-defaults-and-report ()
  (let* ((built (emacspire-config-test--build
                 "general:\n  font-size: big\nrepl:\n  side: middle\n"))
         (values (plist-get built :values))
         (problems (plist-get built :problems)))
    (should (= 11 (gethash "general.font-size" values)))
    (should (eq 'bottom (gethash "repl.side" values)))
    (should (cl-some (lambda (p) (string-match-p "font-size" p)) problems))
    (should (cl-some (lambda (p) (string-match-p "middle" p)) problems))))

(ert-deftest emacspire-config-reports-unknown-keys ()
  (let ((problems (plist-get (emacspire-config-test--build "bogus: 1\n") :problems)))
    (should (cl-some (lambda (p) (string-match-p "unknown key 'bogus'" p)) problems))))

(ert-deftest emacspire-config-shipped-file-is-valid ()
  (should (null (emacspire-config-validate
                 (expand-file-name "config.yml" emacspire-test-root)))))

(ert-deftest emacspire-config-environment-forced-by-variable-wins ()
  (should (equal "work"
                 (plist-get (emacspire-config-test--build "environment: home\n" "work")
                            :environment))))

(ert-deftest emacspire-config-environment-from-config-key ()
  (should (equal "home"
                 (plist-get (emacspire-config-test--build "environment: home\n")
                            :environment))))

(ert-deftest emacspire-config-environment-matches-whole-words-in-host-name ()
  (dolist (case '(("pc-work-01"      . "work")
                  ("corp-node"       . "work")
                  ("my.personal.box" . "home")
                  ("network-laptop"  . "default")
                  ("framework-desk"  . "default")
                  ("homelab"         . "default")))
    (cl-letf (((symbol-function 'system-name) (lambda () (car case))))
      (should (equal (cdr case)
                     (plist-get (emacspire-config-test--build "") :environment))))))

(ert-deftest emacspire-config-environment-overrides-are-typed ()
  (let ((file (emacspire-test-write-file
               (concat "environment: work\nenvironments:\n  work:\n"
                       "    org-directory: ~/work/org\n    theme: ef-light\n"))))
    (unwind-protect
        (emacspire-test-with-environment nil
          (emacspire-config-load file)
          (should (equal (expand-file-name "~/work/org")
                         (emacspire-config-env-get "org-directory" 'path nil)))
          (should (eq 'ef-light (emacspire-config-env-get "theme" 'symbol nil)))
          (should (null (emacspire-config-env-get "nonexistent" 'path nil))))
      (delete-file file))))

(ert-deftest emacspire-config-missing-file-uses-defaults-without-problems ()
  (let ((built (emacspire-config-load
                (expand-file-name "no-such-file.yml" (temporary-file-directory)))))
    (should (eq 'ef-dark (gethash "general.theme" (plist-get built :values))))
    (should (null (plist-get built :problems)))))

(ert-deftest emacspire-config-children-lists-a-prefix ()
  (let ((file (emacspire-test-write-file "registers:\n  init: /tmp/a.el\n  todo: /tmp/t.org\n")))
    (unwind-protect
        (progn
          (emacspire-test-with-environment nil (emacspire-config-load file))
          (should (equal '("init" "todo")
                         (mapcar #'car (emacspire-config-children "registers")))))
      (delete-file file))))

(ert-deftest emacspire-audit-shipped-config-has-no-placeholder-identity ()
  (with-temp-buffer
    (insert-file-contents (expand-file-name "config.yml" emacspire-test-root))
    (should-not (re-search-forward "Your Name\\|you@company\\|you@personal" nil t))))

(defun emacspire-config-project-test--tree (yaml)
  "Make a temporary project with a .emacspire.yml holding YAML; return its folder."
  (let ((dir (make-temp-file "emacspire-project" t)))
    (with-temp-file (expand-file-name ".emacspire.yml" dir) (insert yaml))
    (with-temp-file (expand-file-name "notes.txt" dir) (insert "x\n"))
    dir))

(ert-deftest emacspire-config-project-file-overrides-an-allowed-setting-in-its-buffer ()
  (let* ((dir (emacspire-config-project-test--tree "editing:\n  trim-on-save: false\n"))
         (file (expand-file-name "notes.txt" dir)))
    (unwind-protect
        (progn
          (with-temp-buffer
            (setq buffer-file-name file)
            (emacspire-config--project-on-find-file)
            (should-not (emacspire-config-get "editing.trim-on-save" t)))
          (with-temp-buffer
            (should (emacspire-config-get "editing.trim-on-save" t))))
      (delete-directory dir t))))

(ert-deftest emacspire-config-project-file-refuses-a-startup-setting ()
  (let* ((dir (emacspire-config-project-test--tree "lsp:\n  enable: false\n"))
         (problems (cdr (emacspire-config-project-settings
                         (expand-file-name ".emacspire.yml" dir)))))
    (unwind-protect
        (should (cl-some (lambda (p) (string-match-p "lsp.enable: not a project setting" p))
                         problems))
      (delete-directory dir t))))

(provide 'emacspire-config-test)
;;; emacspire-config-test.el ends here
