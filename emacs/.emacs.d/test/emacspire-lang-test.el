;;; emacspire-lang-test.el --- Tests for the language layer and phase 3 tools -*- lexical-binding: t; -*-

;;; Code:

(require 'emacspire-test-helper)
(require 'emacspire-config)
(require 'emacspire-lang-registry)
(require 'emacspire-lazy)
(require 'emacspire-repl)
(require 'emacspire-test-runner)
(require 'emacspire-debug)
(require 'emacspire-database)
(require 'emacspire-devops)
(require 'emacspire-terminal)
(require 'emacspire-notes)
(require 'emacspire-org)
(require 'emacspire-keys)

(defun emacspire-lang-test--config (text &optional env)
  "Load config TEXT as a temporary file, forcing ENV when given."
  (let ((file (emacspire-test-write-file text)))
    (unwind-protect
        (emacspire-test-with-environment env
          (emacspire-config-load file))
      (delete-file file))))

;;;; Index and language files agree

(ert-deftest emacspire-lang-every-index-entry-defines-its-language ()
  (dolist (entry emacspire-lazy-index)
    (require (nth 1 entry))
    (should (assoc (nth 0 entry) emacspire-lang--table))))

(ert-deftest emacspire-lang-every-index-feature-has-a-file ()
  (dolist (entry emacspire-lazy-index)
    (should (locate-library (symbol-name (nth 1 entry))))))

;;;; Routing

(ert-deftest emacspire-lazy-routes-files-by-extension ()
  (emacspire-lang-test--config "")
  (should (equal "rust" (nth 0 (emacspire-lazy-entry-for-file "/tmp/x.rs"))))
  (should (equal "c" (nth 0 (emacspire-lazy-entry-for-file "/tmp/x.c"))))
  (should (equal "cpp" (nth 0 (emacspire-lazy-entry-for-file "/tmp/x.cpp"))))
  (should (equal "emacspire-c" (symbol-name (nth 1 (emacspire-lazy-entry-for-file "/tmp/x.h")))))
  (should-not (emacspire-lazy-entry-for-file "/tmp/no-extension-here-xyz")))

(ert-deftest emacspire-lazy-skips-a-language-turned-off-in-config ()
  (emacspire-lang-test--config "languages:\n  ruby: false\n")
  (should-not (emacspire-lazy-entry-for-file "/tmp/x.rb"))
  (emacspire-lang-test--config ""))

;;;; Templates and quoting

(ert-deftest emacspire-lang-expand-quotes-the-file-name ()
  (should (equal (concat "pytest -v " (shell-quote-argument "/tmp/my dir/a.py"))
                 (emacspire-lang-expand "pytest -v %f" "/tmp/my dir/a.py"))))

(ert-deftest emacspire-lang-expand-provides-the-base-name-and-function ()
  (should (equal "cc /x/main.c -o main"
                 (emacspire-lang-expand "cc %f -o %b" "/x/main.c")))
  (should (equal "pytest -k test_it" (emacspire-lang-expand "pytest -k %s" nil "test_it"))))

(ert-deftest emacspire-lang-missing-tool-finds-an-absent-program ()
  (should (equal "no-such-tool-xyz" (emacspire-lang-missing-tool "no-such-tool-xyz --flag")))
  (should-not (emacspire-lang-missing-tool "./local-script"))
  (should-not (emacspire-lang-missing-tool "/bin/sh -c true")))

;;;; Tree-sitter pairs

(ert-deftest emacspire-lang-missing-grammar-is-not-ready ()
  (should-not (emacspire-lang-grammar-ready-p 'no-such-grammar-xyz))
  (should-not (emacspire-lang-grammar-ready-p nil)))

(ert-deftest emacspire-lang-ts-pairs-pair-classic-and-tree-sitter-modes ()
  (should (equal '((python-mode . python-ts-mode))
                 (emacspire-lang--ts-pairs '(python-mode python-ts-mode))))
  (should (member '(c++-mode . c++-ts-mode)
                  (emacspire-lang--ts-pairs '(c-mode c++-mode c-ts-mode c++-ts-mode))))
  (should-not (emacspire-lang--ts-pairs '(typescript-ts-mode))))

;;;; Packages install on first use, not at declaration

(ert-deftest emacspire-lang-declaring-a-language-installs_nothing ()
  (let ((emacspire-lang--table (copy-alist emacspire-lang--table))
        (emacspire-lang--status (copy-alist emacspire-lang--status)))
    (emacspire-lang-define "zz-test" :modes '(zz-test-mode) :packages '(zz-test-pkg))
    (should (eq 'needs-packages (cdr (assoc "zz-test" emacspire-lang--status))))
    (should (eq 'needs-packages (emacspire-lang-prepare "zz-test")))))

(ert-deftest emacspire-lang-prepare-leaves-a-language-alone-when-packages-are-not-ready ()
  (let ((emacspire-lang--table (copy-alist emacspire-lang--table))
        (emacspire-lang--status (copy-alist emacspire-lang--status))
        (emacspire-packages-ready nil))
    (emacspire-lang-define "zz-test-2" :modes '(zz-test-2-mode) :packages '(zz-pkg))
    (should (eq 'needs-packages (emacspire-lang-prepare "zz-test-2")))))

(ert-deftest emacspire-lang-status-counts-are-three-integers ()
  (let ((counts (emacspire-lang-status-counts)))
    (should (= 3 (length counts)))
    (should (cl-every #'integerp counts))))

;;;; REPL and test selection

(ert-deftest emacspire-repl-pick-returns-the-first-installed-program ()
  (cl-letf (((symbol-function 'executable-find)
             (lambda (name) (and (equal name "python3") "/usr/bin/python3"))))
    (should (equal "python3" (emacspire-repl-pick '("ipython" "python3" "python")))))
  (cl-letf (((symbol-function 'executable-find) (lambda (_name) nil)))
    (should-not (emacspire-repl-pick '("ipython")))))

(ert-deftest emacspire-test-commands-stop-when_the_language_has_no_template ()
  (with-temp-buffer
    (should-error (emacspire-test-file) :type 'user-error)
    (should-error (emacspire-test-project) :type 'user-error)))

;;;; Language keys live in their mode map

(ert-deftest emacspire-lang-keys-are-bound-in-the-language-map ()
  ;; A real boot declares the keys last, once every module is loaded.  Other
  ;; test files load the key registry earlier, so declare them again here.
  (emacspire-keys-declare-defaults)
  (should (eq 'emacspire-lang-run (lookup-key emacspire-lang-mode-map (kbd "C-c x c"))))
  (should (eq 'emacspire-debug-start (lookup-key emacspire-lang-mode-map (kbd "C-c x d"))))
  ;; lookup-key returns a number, not nil, for a sequence that runs past a
  ;; binding, so the check is that the global map does not bind the command.
  (should-not (eq (lookup-key global-map (kbd "C-c x c")) (quote emacspire-lang-run))))

;;;; Database connections

(ert-deftest emacspire-database-groups-settings-by-connection ()
  (let* ((groups (emacspire-database--group
                  '(("prod.host" . "db1") ("prod.user" . "app")
                    ("dev.host" . "localhost"))))
         (prod (cdr (assoc "prod" groups))))
    (should (equal '("prod" "dev") (mapcar #'car groups)))
    (should (equal "db1" (cdr (assq 'host prod))))
    (should (equal "app" (cdr (assq 'user prod))))))

(ert-deftest emacspire-database-entry-names-the-product-and-keeps-the-password_out_of_config ()
  (let ((entry (emacspire-database--entry
                "prod" '((product . "postgres") (host . "db1")) "secret")))
    (should (equal "prod" (car entry)))
    (should (equal '(sql-product (quote postgres)) (assq 'sql-product (cdr entry))))
    (should (equal '(sql-password "secret") (assq 'sql-password (cdr entry))))))

(ert-deftest emacspire-database-connections-come-from-config ()
  (emacspire-lang-test--config
   "database:\n  connections:\n    scratch:\n      product: sqlite\n      database: /tmp/s.db\n")
  (should (equal "sqlite"
                 (cdr (assq 'product (cdr (assoc "scratch" (emacspire-database-connections)))))))
  (emacspire-lang-test--config ""))

;;;; Guards and notes

(ert-deftest emacspire-debug-stops-when-debugging-is-off ()
  (emacspire-lang-test--config "debug:\n  enable: false\n")
  (with-temp-buffer
    (should-error (emacspire-debug-start) :type 'user-error))
  (emacspire-lang-test--config ""))

(ert-deftest emacspire-devops-stops-when-its-feature-is-off ()
  (emacspire-lang-test--config "devops:\n  docker-enable: false\n")
  (should-error (emacspire-devops-docker) :type 'user-error)
  (emacspire-lang-test--config ""))

(ert-deftest emacspire-terminal-stops-when-terminals-are-off ()
  (emacspire-lang-test--config "terminal:\n  enable: false\n")
  (should-error (emacspire-terminal-eshell) :type 'user-error)
  (emacspire-lang-test--config ""))

(ert-deftest emacspire-notes-live-inside-the-active-org-root ()
  (emacspire-lang-test--config "org:\n  directory: /tmp/emacspire-org-root\n")
  (should (equal (file-name-as-directory "/tmp/emacspire-org-root/roam")
                 (emacspire-notes-directory)))
  (emacspire-lang-test--config ""))

(ert-deftest emacspire-health-reports-languages-and-notes ()
  (let ((names (mapcar #'car (emacspire-health-run))))
    (should (member "languages" names))
    (should (member "notes" names))))

(ert-deftest emacspire-lang-spec-for-mode-finds-only-an-active-language ()
  (let ((emacspire-lang--table nil)
        (emacspire-lang--status nil)
        (text-mode-hook nil)
        (prog-mode-hook nil))
    (setf (alist-get "demo" emacspire-lang--table nil nil #'equal)
          '(:name "demo" :modes (text-mode) :run "demo %f"))
    (setf (alist-get "demo" emacspire-lang--status nil nil #'equal) 'active)
    (with-temp-buffer
      (text-mode)
      (should (equal "demo %f" (plist-get (emacspire-lang-spec-for-mode) :run)))
      (setf (alist-get "demo" emacspire-lang--status nil nil #'equal) 'disabled)
      (should-not (emacspire-lang-spec-for-mode)))
    (setf (alist-get "demo" emacspire-lang--status nil nil #'equal) 'active)
    (with-temp-buffer
      (fundamental-mode)
      (should-not (emacspire-lang-spec-for-mode)))))

(provide 'emacspire-lang-test)
;;; emacspire-lang-test.el ends here
