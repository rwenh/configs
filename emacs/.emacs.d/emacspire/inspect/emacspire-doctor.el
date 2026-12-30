;;; emacspire-doctor.el --- Checks with a fix for each problem -*- lexical-binding: t; -*-

;;; Commentary:

;; The doctor is the report of `emacspire-health', with two additions: checks for
;; outside programs (git, ripgrep, sqlite3, language servers, tree-sitter
;; grammars), and checks that the health module does not make (key conflicts,
;; recent crashes).  Every problem carries a fix.  A fix is either a command to run
;; (RET on its line runs it), or an install line to copy to the kill ring.  Install
;; lines are never run automatically: that would be the user's decision, not the
;; doctor's.

;;; Code:

(require 'cl-lib)
(require 'emacspire-config)
(require 'emacspire-health)
(require 'emacspire-keys)
(require 'emacspire-recovery)
(require 'emacspire-treesit)
(require 'emacspire-lang-registry)
(require 'emacspire-format-table)

(defconst emacspire-doctor--install-hints
  '(("git" :apt "sudo apt install git" :brew "brew install git"
     :winget "winget install Git.Git")
    ("rg" :apt "sudo apt install ripgrep" :brew "brew install ripgrep"
     :winget "winget install BurntSushi.ripgrep.MSVC")
    ("sqlite3" :apt "sudo apt install sqlite3" :brew "brew install sqlite"
     :winget "winget install SQLite.SQLite")
    ("pylsp" :pip "pip install python-lsp-server")
    ("black" :pip "pip install black")
    ("typescript-language-server" :npm "npm install -g typescript-language-server typescript@5")
    ("gopls" :go "go install golang.org/x/tools/gopls@latest")
    ("rust-analyzer" :rustup "rustup component add rust-analyzer")
    ("clangd" :apt "sudo apt install clangd" :brew "brew install llvm")
    ("bash-language-server" :npm "npm install -g bash-language-server")
    ("vscode-css-language-server" :npm "npm install -g vscode-langservers-extracted")
    ("vscode-html-language-server" :npm "npm install -g vscode-langservers-extracted")
    ("sqls" :go "go install github.com/sqls-server/sqls@latest")
    ("aspell" :apt "sudo apt install aspell aspell-en" :brew "brew install aspell")
    ("hunspell" :apt "sudo apt install hunspell hunspell-en-us" :brew "brew install hunspell")
    ("python3" :apt "sudo apt install python3" :brew "brew install python")
    ("debugpy" :apt "sudo apt install python3-debugpy" :pip "pip install debugpy")
    ("ruff" :pipx "pipx install ruff" :brew "brew install ruff")
    ("prettier" :npm "npm install -g prettier")
    ("rustfmt" :rustup "rustup component add rustfmt")
    ("gofmt" :apt "sudo apt install golang-go" :brew "brew install go")
    ("clang-format" :apt "sudo apt install clang-format" :brew "brew install clang-format")
    ("shfmt" :apt "sudo apt install shfmt" :brew "brew install shfmt")
    ("stylua" :cargo "cargo install stylua" :brew "brew install stylua")
    ("docker" :apt "sudo apt install docker.io" :brew "brew install --cask docker")
    ("terraform" :brew "brew install terraform"
     :apt "see https://developer.hashicorp.com/terraform/install")
    ("kubectl" :apt "sudo snap install kubectl --classic" :brew "brew install kubectl")
    ("direnv" :apt "sudo apt install direnv" :brew "brew install direnv"))
  "Install commands by tool name, keyed by the package manager that provides them.
These are shown and copied, never run.")

(defun emacspire-doctor--preferred-manager ()
  "Return the package manager keyword for this machine, first among the hints."
  (cond ((eq system-type 'windows-nt) :winget)
        ((eq system-type 'darwin) :brew)
        (t :apt)))

(defun emacspire-doctor--install-line (tool)
  "Return the install command for TOOL on this machine, as one line.
The package manager of this machine is preferred.  If the tool has no command
for it, the first command the tool does have is returned.  A tool with no hint
gets a plain instruction."
  (let ((hint (cdr (assoc tool emacspire-doctor--install-hints))))
    (cond
     ((null hint) (format "Install %s and make sure it is on PATH." tool))
     ((plist-get hint (emacspire-doctor--preferred-manager))
      (plist-get hint (emacspire-doctor--preferred-manager)))
     (t (cadr hint)))))

;; A check is (STATUS NAME MESSAGE FIX).  STATUS is `ok', `warn' or `fail'.  FIX is
;; nil, or a plist with :command (a command to run) or :copy (text to copy).

(defun emacspire-doctor--health-fix (name)
  "Return the fix for the health check NAME: an install line where one is known."
  (cond ((equal name "spelling")
         (list :copy (emacspire-doctor--install-line "aspell")))
        (t (list :command 'emacspire-health-show))))

(defun emacspire-doctor--health-checks ()
  "Turn each health-check result into a doctor check, with a fix for each problem."
  (mapcar (lambda (result)
            (pcase-let ((`(,name ,status ,message) result))
              (if (eq status 'ok)
                  (list 'ok name message nil)
                (list status name message (emacspire-doctor--health-fix name)))))
          (emacspire-health-run)))

(defun emacspire-doctor--program-check (program reason)
  "Return the check for PROGRAM, which is needed for REASON."
  (if (executable-find program)
      (list 'ok program (format "found, for %s" reason) nil)
    (list 'warn program (format "not found: needed for %s" reason)
          (list :copy (emacspire-doctor--install-line program)))))

(defun emacspire-doctor--tool-checks ()
  "Check the outside programs the configuration uses."
  (mapcar (lambda (entry) (apply #'emacspire-doctor--program-check entry))
          '(("rg" "project search")
            ("sqlite3" "SQL connections, notes and offline docs"))))

(defun emacspire-doctor--feature-checks ()
  "Check the programs that the features switched on in config.yml need.
A feature that is off needs nothing, so it gets no line."
  (delq nil
        (list
         (and (emacspire-config-get "devops.docker-enable" t)
              (emacspire-doctor--program-check "docker" "Docker commands"))
         (and (emacspire-config-get "devops.terraform-enable" t)
              (emacspire-doctor--program-check "terraform" "Terraform commands"))
         (and (emacspire-config-get "devops.kubernetes-enable" nil)
              (emacspire-doctor--program-check "kubectl" "Kubernetes commands"))
         (and (emacspire-config-get "project.direnv" t)
              (emacspire-doctor--program-check "direnv" "per-project environments")))))

(defun emacspire-doctor--formatter-checks ()
  "Check each formatter program that the formatting section names.
A program shared by several languages gets one line that names them all."
  (let (groups)
    (dolist (pair (emacspire-format-configured (emacspire-config-children "formatting")))
      (let* ((program (emacspire-format-program (cdr pair)))
             (entry (assoc program groups)))
        (if entry
            (setcdr entry (append (cdr entry) (list (car pair))))
          (push (list program (car pair)) groups))))
    (mapcar (lambda (group)
              (let ((program (car group))
                    (languages (mapconcat #'identity (cdr group) ", ")))
                (if (executable-find program)
                    (list 'ok (format "formatter %s" program)
                          (format "found, for %s" languages) nil)
                  (list 'warn (format "formatter %s" program)
                        (format "not found: %s formats %s" program languages)
                        (list :copy (emacspire-doctor--install-line program))))))
            (nreverse groups))))

(defun emacspire-doctor--debugpy-check ()
  "Check that python3 can import debugpy, the adapter Python debugging uses.
Nothing is checked when debugging or Python is off."
  (cond
   ((not (and (emacspire-config-get "debug.enable" t)
              (emacspire-lang-enabled-p "python")))
    nil)
   ((not (executable-find "python3"))
    (list 'warn "debugpy" "python3 is not installed: Python debugging needs it"
          (list :copy (emacspire-doctor--install-line "python3"))))
   ((eql 0 (call-process "python3" nil nil nil "-c" "import debugpy"))
    (list 'ok "debugpy" "importable by python3, for Python debugging" nil))
   (t (list 'warn "debugpy" "not importable by python3: Python debugging needs it"
            (list :copy (emacspire-doctor--install-line "debugpy"))))))

(defun emacspire-doctor--server-checks ()
  "One warning for each active language whose language server is not installed."
  (mapcar (lambda (missing)
            (pcase-let ((`(,language . ,program) missing))
              (list 'warn (format "server %s" language)
                    (format "%s is not installed: %s has no language server" program language)
                    (list :copy (emacspire-doctor--install-line program)))))
          (emacspire-lang-missing-servers)))

(defun emacspire-doctor--grammar-checks ()
  "One warning for each active language whose tree-sitter grammar is not installed."
  (let (checks)
    (dolist (entry emacspire-lang--table)
      (let ((name (car entry))
            (grammar (plist-get (cdr entry) :grammar)))
        (when (and grammar
                   (eq (cdr (assoc name emacspire-lang--status)) 'active)
                   (not (emacspire-lang-grammar-ready-p grammar)))
          (push (list 'warn (format "grammar %s" name)
                      (format "tree-sitter grammar %s is missing; %s uses the classic mode"
                              grammar name)
                      (list :command 'treesit-install-language-grammar))
                checks))))
    (nreverse checks)))

(defun emacspire-doctor--conflict-checks ()
  "One failure for each key that two declarations claim with different commands."
  (mapcar (lambda (conflict)
            (list 'fail "key conflict"
                  (format "%s was declared for %s and then for %s"
                          (nth 0 conflict) (nth 1 conflict) (nth 2 conflict))
                  (list :command 'emacspire-spot-check)))
          emacspire-keys--conflicts))

(defun emacspire-doctor--crash-checks ()
  "A warning when the last start did not finish: the recovery state says so."
  (let ((crashes (emacspire-recovery-crash-count)))
    (if (> crashes 0)
        (list (list 'warn "crashes" (format "%d crash(es) in a row before this start" crashes)
                    (list :command 'emacspire-recovery-restore-last-good)))
      (list (list 'ok "crashes" "none in a row" nil)))))

(defun emacspire-doctor-checks ()
  "Return every doctor check, in the order the report shows them."
  (append (emacspire-doctor--health-checks)
          (emacspire-doctor--tool-checks)
          (emacspire-doctor--feature-checks)
          (emacspire-doctor--formatter-checks)
          (delq nil (list (emacspire-doctor--debugpy-check)))
          (emacspire-doctor--server-checks)
          (emacspire-doctor--grammar-checks)
          (emacspire-doctor--conflict-checks)
          (emacspire-doctor--crash-checks)))

(defun emacspire-doctor--fix-label (fix)
  "Return the text shown for FIX on the line after its problem."
  (cond ((plist-get fix :command)
         (format "run M-x %s" (plist-get fix :command)))
        ((plist-get fix :copy)
         (format "copy: %s" (plist-get fix :copy)))
        (t "no fix")))

(defun emacspire-doctor--insert (checks)
  "Insert the report for CHECKS into the current buffer.
A fix line carries its fix as the `emacspire-doctor-fix' text property."
  (let* ((ok (cl-count 'ok checks :key #'car))
         (warn (cl-count 'warn checks :key #'car))
         (fail (cl-count 'fail checks :key #'car)))
    (insert (format "emacspire doctor: %d checks, %d ok, %d warning(s), %d failing\n\n"
                    (length checks) ok warn fail))
    (dolist (check checks)
      (pcase-let ((`(,status ,name ,message ,fix) check))
        (insert (format "  [%-4s] %-20s %s\n" (upcase (symbol-name status)) name message))
        (when fix
          (let ((start (point)))
            (insert (format "         fix: %s   (RET)\n" (emacspire-doctor--fix-label fix)))
            (put-text-property start (point) 'emacspire-doctor-fix fix)))))))

(defun emacspire-doctor-report-string ()
  "Return the doctor report as plain text, for the command line and for tests."
  (with-temp-buffer
    (emacspire-doctor--insert (emacspire-doctor-checks))
    (buffer-string)))

(defvar emacspire-doctor-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map special-mode-map)
    (define-key map (kbd "RET") #'emacspire-doctor-run-fix)
    (define-key map (kbd "g") #'emacspire-doctor)
    map)
  "Keys for the doctor buffer: RET runs the fix on the current line, g reruns.")

(define-derived-mode emacspire-doctor-mode special-mode "Doctor"
  "Major mode for the emacspire doctor report."
  (setq-local truncate-lines t))

(defun emacspire-doctor-run-fix ()
  "Run the fix on the current line: a command is called, text is copied."
  (interactive)
  (let ((fix (get-text-property (line-beginning-position) 'emacspire-doctor-fix)))
    (cond ((null fix) (user-error "No fix on this line"))
          ((plist-get fix :command) (call-interactively (plist-get fix :command)))
          ((plist-get fix :copy)
           (kill-new (plist-get fix :copy))
           (message "Copied: %s" (plist-get fix :copy))))))

(defun emacspire-doctor-environment ()
  "Return a plain-text description of this Emacs and its setup, for support.
It names the versions, the folders, and the outside tools, and never a secret."
  (concat
   (format "emacs: %s (%s)\n" emacs-version system-type)
   (format "config folder: %s\n" (directory-file-name user-emacs-directory))
   (format "state folder: %s\n" (directory-file-name emacspire-var-directory))
   (format "packages ready: %s\n" (if (bound-and-true-p emacspire-packages-ready) "yes" "no (safe or degraded mode)"))
   (format "languages declared: %d\n" (length emacspire-lang--table))
   (mapconcat (lambda (tool)
                (format "%s: %s\n" tool (or (executable-find tool) "not found")))
              '("git" "rg" "sqlite3" "pylsp" "black" "typescript-language-server")
              "")))

(defun emacspire-setup-marker ()
  "The file that records the first start has happened."
  (expand-file-name "setup-done" emacspire-var-directory))

(defun emacspire-setup-needed-p ()
  "Non-nil on the first start, when setup.first-run is on and no marker exists."
  (and (emacspire-config-get "setup.first-run" t)
       (not (file-exists-p (emacspire-setup-marker)))))

;;;###autoload
(defun emacspire-setup-first-run ()
  "On the first start, show the doctor once, and record that it was shown."
  (when (emacspire-setup-needed-p)
    (make-directory emacspire-var-directory t)
    (write-region "" nil (emacspire-setup-marker))
    (emacspire-doctor)))

;;;###autoload
(defun emacspire-doctor ()
  "Show the doctor report: every check, with a fix for each problem."
  (interactive)
  (let ((buffer (get-buffer-create "*emacspire doctor*")))
    (with-current-buffer buffer
      (let ((inhibit-read-only t))
        (erase-buffer)
        (emacspire-doctor--insert (emacspire-doctor-checks)))
      (emacspire-doctor-mode)
      (goto-char (point-min)))
    (pop-to-buffer buffer)))

(provide 'emacspire-doctor)
;;; emacspire-doctor.el ends here
