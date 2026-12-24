;;; emacspire-lang-registry.el -*- lexical-binding: t; -*-

;;; Commentary:

;; A language file calls `emacspire-lang-define' once, with what is
;; particular to that language: its modes, tree-sitter grammar, packages,
;; language servers, run command, REPL, test commands and debug provider.  The
;; registry does the rest, the same way for every language.  It installs the
;; packages (only when packages are ready), switches to tree-sitter modes where
;; their grammars are installed, registers the server with Eglot, and enables
;; `emacspire-lang-mode' in every buffer of the language, so the C-c x keys
;; work there.
;;
;; The REPL, test and debug commands read the same declaration, so no language
;; file re-implements them.  Languages are loaded by `emacspire-lazy' when a
;; file of their kind is opened, not at startup.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'emacspire-kernel)
(require 'emacspire-config)
(require 'emacspire-project)
(require 'emacspire-health)

(defvar emacspire-packages-ready)
(defvar eglot-server-programs)
(declare-function straight-use-package "straight")

(defvar emacspire-lang--table nil
  "Alist of (NAME . PLIST) for every declared language, in declaration order.")

(defvar emacspire-lang--status nil
  "Alist of (NAME . STATUS).  STATUS is `active', `disabled' or
  `needs-packages'.")

(defvar emacspire-lang-mode-map (make-sparse-keymap)
  "Keymap of `emacspire-lang-mode'.  Its keys are declared in lisp/keys.")

(define-minor-mode emacspire-lang-mode
  "Run, REPL, test and debug commands for the current language, on C-c x."
  :lighter " x"
  :keymap emacspire-lang-mode-map)

(defun emacspire-lang--set-status (name status)
  "Record STATUS for the language NAME."
  (setf (alist-get name emacspire-lang--status nil nil #'equal) status))

(defun emacspire-lang-enabled-p (name)
  "Return non-nil unless config.yml turns the language NAME off."
  (emacspire-config-get (format "languages.%s" name) t))

(defun emacspire-lang--packages-ready-p ()
  "Return non-nil when straight.el can install packages."
  (and (boundp 'emacspire-packages-ready) emacspire-packages-ready))

(defun emacspire-lang--install-one (package)
  "Install PACKAGE with straight.el, and return non-nil when it succeeded.
A failure is recorded in the runtime errors, not raised."
  (let (installed)
    (emacspire-guard (format "install %s" package)
      (straight-use-package package)
      (setq installed t))
    installed))

(defun emacspire-lang--install (packages)
  "Install PACKAGES, and return the ones that could not be installed."
  (let (failed)
    (dolist (package packages)
      (unless (emacspire-lang--install-one package)
        (push package failed)))
    (nreverse failed)))
(defun emacspire-lang--remap-pairs (modes grammar-ready)
  "Return the major-mode remaps for MODES.
When GRAMMAR-READY, each tree-sitter mode is replaced by its classic twin
(classic . tree-sitter).  Otherwise each tree-sitter mode whose grammar is
missing is replaced by its classic twin, when that twin is installed
(tree-sitter . classic).  A tree-sitter mode with no classic twin is left alone."
  (delq nil
        (mapcar (lambda (mode)
                  (let ((name (symbol-name mode)))
                    (when (string-suffix-p "-ts-mode" name)
                      (let ((classic (intern (concat (substring name 0 -8) "-mode"))))
                        (cond
                         ((not (memq classic modes)) nil)
                         (grammar-ready (cons classic mode))
                         ((fboundp classic) (cons mode classic))
                         (t nil))))))
                modes)))

(defun emacspire-lang--ts-pairs (modes)
  "Return the (CLASSIC . TREE-SITTER) pairs for MODES, when grammars are ready."
  (emacspire-lang--remap-pairs modes t))

(defun emacspire-lang--apply-remaps (modes grammar)
  "Make the major-mode remaps for MODES take effect, given the GRAMMAR."
  (dolist (pair (emacspire-lang--remap-pairs
                 modes (emacspire-lang-grammar-ready-p grammar)))
    (add-to-list 'major-mode-remap-alist pair)))

(defun emacspire-lang-grammar-ready-p (grammar)
  "Return non-nil when the tree-sitter GRAMMAR is installed."
  (and grammar (fboundp 'treesit-language-available-p)
       ;; With its quiet flag the function returns a list whose first element
       ;; says whether the grammar exists, so a missing grammar would look ready.
       (treesit-language-available-p grammar)))

(defun emacspire-lang-server-command (servers)
  "Return the first entry of SERVERS whose program is installed, or nil.
Each entry is a list: the program, then its arguments."
  (cl-find-if (lambda (server) (executable-find (car server))) servers))

(defun emacspire-lang--on-mode ()
  "Enable the language helpers in this buffer, then run the language's setup."
  (emacspire-guard "language mode"
    (emacspire-lang-mode 1)
    (let ((setup (plist-get (emacspire-lang-spec-for-mode) :setup)))
      (when (and setup (fboundp setup))
        (funcall setup)))))

(defun emacspire-lang-enable-here ()
  "Turn on the language helpers in this buffer, when its mode is a language mode.
Use this after a language is loaded into a buffer whose mode is already set,
because the mode hooks have already run for that buffer."
  (when (emacspire-lang-spec-for-mode)
    (emacspire-lang--on-mode)))

(defun emacspire-lang--activate (_name plist)
  "Make the language NAME live: modes, grammars, server and hooks."
  (let* ((modes (plist-get plist :modes))
         (grammar (plist-get plist :grammar))
         (server (emacspire-lang-server-command (plist-get plist :servers))))
    (emacspire-lang--apply-remaps modes grammar)
    (dolist (mode modes)
      (add-hook (intern (format "%s-hook" mode)) #'emacspire-lang--on-mode))
    (when server
      (with-eval-after-load 'eglot
        (push (cons modes server) eglot-server-programs)))
    nil))

(defun emacspire-lang-define (name &rest plist)
  "Declare the language NAME with the properties in PLIST, and activate it.
PLIST may hold:
  :modes          major modes that belong to the language
  :grammar        tree-sitter grammar name, when a tree-sitter mode exists
  :packages       packages to install when the language is first opened
  :servers        language servers: lists of program and arguments, in order
  :run            command template that runs the current file
  :repl           REPL programs, in order of preference
  :repl-function  a function that starts the REPL and returns its buffer
  :repl-buffer    name of the REPL buffer
  :test           plist with :file, :project and :point command templates
  :debug          plist with :provider, a debug adapter package's feature
  :setup          a function run in every buffer of the language
Declaring a language installs nothing: a file can declare several languages
and only the one being opened gets its packages (see `emacspire-lang-prepare').
A language turned off in config.yml is recorded as `disabled' and not activated."
  (let ((plist (append plist (list :name name))))
    (setf (alist-get name emacspire-lang--table nil nil #'equal) plist)
    (cond
     ((not (emacspire-lang-enabled-p name))
      (emacspire-lang--set-status name 'disabled))
     (t
      (emacspire-guard (format "language %s" name)
        (emacspire-lang--activate name plist))
      (emacspire-lang--set-status name (if (plist-get plist :packages)
                                           'needs-packages
                                         'active))))))

(defun emacspire-lang-prepare (name)
  "Install the packages of the language NAME when they are needed and available.
A language with a package that could not be installed becomes `failed', so its
status says what really loaded.  Return the status of the language afterwards."
  (when (and (eq (cdr (assoc name emacspire-lang--status)) 'needs-packages)
             (emacspire-lang--packages-ready-p))
    (let* ((plist (cdr (assoc name emacspire-lang--table)))
           (failed (emacspire-lang--install (plist-get plist :packages))))
      ;; Installing a mode package can make a classic mode available to remap to.
      (emacspire-lang--apply-remaps (plist-get plist :modes) (plist-get plist :grammar))
      (emacspire-lang--set-status name (if failed 'failed 'active))))
  (cdr (assoc name emacspire-lang--status)))
(defun emacspire-lang-spec-for-mode ()
  "Return the declaration of the active language for the current major mode,
  or nil."
  (cl-loop for (name . plist) in emacspire-lang--table
           when (and (eq (cdr (assoc name emacspire-lang--status)) 'active)
                     (apply #'derived-mode-p (plist-get plist :modes)))
           return plist))

(defun emacspire-lang-expand (template file &optional function)
  "Expand the command TEMPLATE for FILE and FUNCTION, quoting every value.
%f is the file name, %b the file name without its extension, and %s FUNCTION."
  (format-spec template
               `((?f . ,(shell-quote-argument (or file "")))
                 (?b . ,(shell-quote-argument
                         (if file (file-name-sans-extension
                                   (file-name-nondirectory file))
                           "")))
                 (?s . ,(shell-quote-argument (or function ""))))
               t))

(defun emacspire-lang-missing-tool (command)
  "Return the program COMMAND starts with, if it is not installed.  Otherwise
  nil."
  (let ((program (car (split-string-and-unquote command))))
    (and program
         (not (string-prefix-p "." program))
         (not (string-prefix-p "/" program))
         (not (executable-find program))
         program)))

(defun emacspire-lang-compile (command)
  "Run COMMAND in a compilation buffer, from the project root."
  (let ((missing (emacspire-lang-missing-tool command)))
    (when missing
      (user-error "%s is not installed" missing)))
  (let ((default-directory (or (emacspire-project-root) default-directory)))
    (compile command)))

(defun emacspire-lang-run ()
  "Run the current file with the run command of its language."
  (interactive)
  (let* ((spec (emacspire-lang-spec-for-mode))
         (template (and spec (plist-get spec :run))))
    (unless (buffer-file-name)
      (user-error "Save the buffer first"))
    (unless template
      (user-error "No run command is set for %s" major-mode))
    (emacspire-lang-compile (emacspire-lang-expand template
    (buffer-file-name)))))

(defun emacspire-lang-missing-servers ()
  "Return the (LANGUAGE . PROGRAM) pairs of active languages whose server is
  missing."
  (let (missing)
    (dolist (entry emacspire-lang--table)
      (let ((name (car entry)) (plist (cdr entry)))
        (when (and (eq (cdr (assoc name emacspire-lang--status)) 'active)
                   (plist-get plist :servers)
                   (not (emacspire-lang-server-command (plist-get plist
                   :servers))))
          (push (cons name (car (car (plist-get plist :servers)))) missing))))
    (nreverse missing)))

(defun emacspire-lang-status-counts ()
  "Return (ACTIVE DISABLED NEEDS-PACKAGES) counts across all declared
  languages."
  (let ((statuses (mapcar (lambda (entry) (cdr (assoc (car entry)
  emacspire-lang--status)))
                          emacspire-lang--table)))
    (list (cl-count 'active statuses)
          (cl-count 'disabled statuses)
          (cl-count 'needs-packages statuses))))

(defun emacspire-lang-failed-names ()
  "Return the names of the languages whose packages could not be installed."
  (cl-loop for entry in emacspire-lang--table
           for name = (car entry)
           when (eq (cdr (assoc name emacspire-lang--status)) 'failed)
           collect name))

(emacspire-health-register
 "languages"
 (lambda ()
   (let* ((counts (emacspire-lang-status-counts))
          (failed (emacspire-lang-failed-names))
          (missing (emacspire-lang-missing-servers))
          (summary (format "%d active, %d off, %d waiting for packages"
                           (nth 0 counts) (nth 1 counts) (nth 2 counts))))
     (cond
      (failed
       (cons 'warn (format "%s; failed to install: %s" summary
                           (mapconcat #'identity failed ", "))))
      (missing
       (cons 'warn (format "%s; servers not installed: %s" summary
                           (mapconcat (lambda (m) (format "%s (%s)" (cdr m) (car m)))
                                      missing ", "))))
      (t (cons 'ok summary))))))

(provide 'emacspire-lang-registry)
;;; emacspire-lang-registry.el ends here
