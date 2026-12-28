;;; emacspire-lang-test.el --- Tests for the language layer and phase 3 tools -*- lexical-binding: t; -*-

;;; Code:

(require 'emacspire-test-helper)
(require 'emacspire-config)
(require 'emacspire-lang-registry)
(require 'emacspire-repl)
(require 'emacspire-test-runner)
(require 'emacspire-debug)
(require 'emacspire-database)
(require 'emacspire-devops)
(require 'emacspire-terminal)
(require 'emacspire-research)
(require 'emacspire-org)
(require 'emacspire-keys)

(defvar sql-buffer)

(defun emacspire-lang-test--config (text &optional env)
  "Load config TEXT as a temporary file, forcing ENV when given."
  (let ((file (emacspire-test-write-file text)))
    (unwind-protect
        (emacspire-test-with-environment env
          (emacspire-config-load file))
      (delete-file file))))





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

(ert-deftest emacspire-lang-remap-pairs-pair-classic-and-tree-sitter-modes ()
  (should (equal '((python-mode . python-ts-mode))
                 (emacspire-lang--remap-pairs '(python-mode python-ts-mode) t)))
  (should (member '(c++-mode . c++-ts-mode)
                  (emacspire-lang--remap-pairs '(c-mode c++-mode c-ts-mode c++-ts-mode) t)))
  (should-not (emacspire-lang--remap-pairs '(typescript-ts-mode) t)))

;;;; Packages install on first use, not at declaration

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

(ert-deftest emacspire-test-commands-stop-when-the-language-has-no-template ()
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

(ert-deftest emacspire-database-entry-names-the-product-and-keeps-the-password-out-of-config ()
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

;;;; Routing: each declaration owns its file names, and one name has one owner

(ert-deftest emacspire-lang-routes-files-by-pattern-and-marker ()
  (emacspire-lang-test--config "")
  (emacspire-test-load-languages)
  (should (equal "rust" (plist-get (emacspire-lang-entry-for-file "/tmp/x.rs") :name)))
  (should (equal "c" (plist-get (emacspire-lang-entry-for-file "/tmp/x.c") :name)))
  (should (equal "cpp" (plist-get (emacspire-lang-entry-for-file "/tmp/x.cpp") :name)))
  (should (equal "c" (plist-get (emacspire-lang-entry-for-file "/tmp/x.h") :name)))
  (should-not (emacspire-lang-entry-for-file "/tmp/no-extension-here-xyz")))

(ert-deftest emacspire-lang-routing-skips-a-language-turned-off-in-config ()
  (emacspire-test-load-languages)
  (emacspire-lang-test--config "languages:\n  ruby: false\n")
  (should-not (emacspire-lang-entry-for-file "/tmp/x.rb"))
  (emacspire-lang-test--config ""))

(ert-deftest emacspire-lang-no-file-pattern-belongs-to_two-languages ()
  (emacspire-test-load-languages)
  (let ((owners (make-hash-table :test 'equal)) (clashes nil))
    (dolist (entry emacspire-lang--table)
      (dolist (pattern (plist-get (cdr entry) :files))
        (let ((other (gethash pattern owners)))
          (if (and other (not (equal other (car entry))))
              (push (list pattern other (car entry)) clashes)
            (puthash pattern (car entry) owners)))))
    (should (equal nil clashes))))

(defun emacspire-audit-test--fallback (language feature classic)
  "Check that LANGUAGE declares CLASSIC as the fallback when its grammar is missing."
  (require feature)
  (let* ((plist (cdr (assoc language emacspire-lang--table)))
         (modes (plist-get plist :modes)))
    (should (memq classic modes))
    (should (member classic (plist-get plist :packages)))
    (cl-letf (((symbol-function classic) #'ignore))
      (should (equal (list (cons (intern (replace-regexp-in-string
                                          "-mode\\'" "-ts-mode" (symbol-name classic)))
                                 classic))
                     (emacspire-lang--remap-pairs modes nil))))))

(defun emacspire-audit-test--commands (plist)
  "Return the command templates in the language declaration PLIST."
  (let ((tests (plist-get plist :test)))
    (delq nil (list (plist-get plist :run)
                    (plist-get tests :file)
                    (plist-get tests :project)
                    (plist-get tests :point)))))

(ert-deftest emacspire-audit-typescript-declares-a-classic-fallback ()
  (emacspire-audit-test--fallback "typescript" 'emacspire-web 'typescript-mode))

(ert-deftest emacspire-audit-csharp-declares-a-classic-fallback ()
  (emacspire-audit-test--fallback "csharp" 'emacspire-apps 'csharp-mode))

(ert-deftest emacspire-audit-no-declared-command-uses-npx ()
  "npx downloads and runs the latest npm package when none is installed locally."
  (require 'emacspire-web)
  (require 'emacspire-format)
  (dolist (entry emacspire-lang--table)
    (dolist (command (emacspire-audit-test--commands (cdr entry)))
      (should-not (string-match-p "\\_<npx\\_>" command))))
  (dolist (formatter emacspire-format-formatters)
    (should-not (member "npx" (cdr formatter)))))

(ert-deftest emacspire-audit-unknown-language-names-are-reported ()
  (require 'emacspire-config)
  (let ((file (make-temp-file "emacspire-audit-" nil ".yml")))
    (unwind-protect
        (progn
          (with-temp-file file
            (insert "languages:\n  pyhton: false\nformatting:\n  pyhton: black\n  python: black\n"))
          (let ((problems (plist-get (emacspire-config-build file) :problems)))
            (should (cl-some (lambda (p) (string-match-p "languages\\.pyhton" p)) problems))
            (should (cl-some (lambda (p) (string-match-p "formatting\\.pyhton" p)) problems))
            (should-not (cl-some (lambda (p) (string-match-p "formatting\\.python" p)) problems))))
      (delete-file file))))

(ert-deftest emacspire-audit-remote-files-are-routed-without-marker-probes ()
  "A TRAMP file is routed by name; project markers must not be probed remotely."
  (emacspire-test-load-languages)
  (cl-letf (((symbol-function 'emacspire-project-root)
             (lambda (&rest _) (error "project root probed for a remote file")))
            ((symbol-function 'file-remote-p)
             (lambda (file &rest _) (and (string-prefix-p "/ssh:" file) "/ssh:host:"))))
    ;; A name that a pattern claims is routed without any probe.
    (should (equal "python"
                   (plist-get (emacspire-lang-entry-for-file "/ssh:host:/srv/app/tool.py") :name)))
    ;; A name only a project marker could claim must not probe the remote
    ;; project root: it is left unrouted, and no error escapes.
    (should-not (emacspire-lang-entry-for-file "/ssh:host:/srv/app/Makefile"))))

(ert-deftest emacspire-audit-routing-error-does-not-block-find-file ()
  "An error while routing must be recorded, not raised into find-file."
  (require 'emacspire-lang-registry)
  (cl-letf (((symbol-function 'emacspire-lang-entry-for-file)
             (lambda (&rest _) (error "routing broke"))))
    (with-temp-buffer
      (setq buffer-file-name "/tmp/emacspire-audit-x.py")
      (should-not (emacspire-lang--on-find-file))
      (setq buffer-file-name nil))))

(ert-deftest emacspire-terraform-has-its-own-language-module ()
  (should (file-exists-p
           (expand-file-name "emacspire/languages/emacspire-infra.el" emacspire-test-root))))

(ert-deftest emacspire-terraform-files-route-to-that-module ()
  (emacspire-test-load-languages)
  (should (equal "terraform"
                 (plist-get (emacspire-lang-entry-for-file "/tmp/infra/main.tf") :name))))

(ert-deftest emacspire-terraform-is-not-declared-in-the-prose-module ()
  (with-temp-buffer
    (insert-file-contents
     (expand-file-name "emacspire/languages/emacspire-prose.el" emacspire-test-root))
    (should-not (search-forward "terraform" nil t))))

(ert-deftest emacspire-database-repl-reuses-a-running-session ()
  "A running SQL session is shown, not reconnected."
  (require 'emacspire-database)
  (let* ((buffer (generate-new-buffer "*SQL: reuse-test*"))
         (process (start-process "emacspire-sql-test" buffer "sleep" "30"))
         (connected nil))
    (unwind-protect
        (let ((sql-buffer buffer))
          (cl-letf (((symbol-function 'emacspire-database-connect)
                     (lambda () (interactive) (setq connected t))))
            (should (eq buffer (emacspire-database-repl))))
          (should-not connected))
      (delete-process process)
      (kill-buffer buffer))))

(ert-deftest emacspire-database-repl-returns-the-buffer-sql-made ()
  "With no running session, connect, then return the buffer sql.el named."
  (require 'emacspire-database)
  (let* ((made (generate-new-buffer "*SQL: fresh-test*"))
         (sql-buffer nil))
    (unwind-protect
        (cl-letf (((symbol-function 'emacspire-database-connect)
                   (lambda () (interactive) (setq sql-buffer made))))
          (should (eq made (emacspire-database-repl))))
      (kill-buffer made))))

(ert-deftest emacspire-lang-grammar-offer-respects-the-setting ()
  (let ((asked nil) (emacspire-lang--grammar-asked nil))
    (emacspire-lang-test--config "treesit:\n  prompt: false\n")
    (cl-letf (((symbol-function 'emacspire-lang-grammar-ready-p) (lambda (_) nil))
              ((symbol-function 'y-or-n-p) (lambda (&rest _) (setq asked t) nil)))
      (emacspire-lang--offer-grammar '(:name "python" :grammar python)))
    (emacspire-lang-test--config "")
    (should-not asked)))

(ert-deftest emacspire-lang-grammar-offer-is-asked-once-per-session ()
  (let ((asked 0) (emacspire-lang--grammar-asked nil))
    (emacspire-lang-test--config "")
    (cl-letf (((symbol-function 'emacspire-lang-grammar-ready-p) (lambda (_) nil))
              ((symbol-function 'y-or-n-p) (lambda (&rest _) (cl-incf asked) nil)))
      (emacspire-lang--offer-grammar '(:name "python" :grammar python))
      (emacspire-lang--offer-grammar '(:name "python" :grammar python)))
    (should (= 1 asked))))

(ert-deftest emacspire-lang-grammar-yes-installs-the-grammar ()
  (let ((installed nil) (emacspire-lang--grammar-asked nil))
    (emacspire-lang-test--config "")
    (cl-letf (((symbol-function 'emacspire-lang-grammar-ready-p) (lambda (_) nil))
              ((symbol-function 'y-or-n-p) (lambda (&rest _) t))
              ((symbol-function 'treesit-install-language-grammar)
               (lambda (grammar &rest _) (setq installed grammar))))
      (emacspire-lang--offer-grammar '(:name "python" :grammar python)))
    (should (eq 'python installed))))

(ert-deftest emacspire-treesit-knows-where-the-common-grammars-come-from ()
  (require 'emacspire-treesit)
  (dolist (grammar '(python typescript rust go c))
    (should (assq grammar treesit-language-source-alist))))

(provide 'emacspire-lang-test)
;;; emacspire-lang-test.el ends here
