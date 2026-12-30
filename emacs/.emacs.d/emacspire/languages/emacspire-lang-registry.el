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
;; file re-implements them.  Each declaration also says which file names it owns
;; (:files, regular expressions) and which project markers identify it (:markers).
;; That is the only routing table: there is no separate index.  Declarations load
;; at startup, because they are small; packages install when a file of the language
;; is first opened.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'emacspire-kernel)
(require 'emacspire-config)
(require 'emacspire-project)
(require 'emacspire-health)
(require 'emacspire-lang-core)
(require 'emacspire-treesit)

(defvar emacspire-packages-ready)
(defvar major-mode-remap-alist)
(defvar treesit-language-source-alist)
(declare-function treesit-install-language-grammar "treesit")
(defvar eglot-server-programs)
(declare-function straight-use-package "straight")

(defvar emacspire-lang-mode-map (make-sparse-keymap)
  "Keymap of `emacspire-lang-mode'.  Its keys are declared in keys/.")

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
(defun emacspire-lang-install-all ()
  "Install the packages of every declared language, enabled or not.
Return the packages that could not be installed.  `emacspire lock' uses this,
so the lock holds what the configuration can use, not only what this session
happened to open."
  (let (failed)
    (dolist (entry emacspire-lang--table)
      (setq failed
            (append failed
                    (emacspire-lang--install (plist-get (cdr entry) :packages)))))
    failed))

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
      ;; Set the entry for these modes, rather than pushing another: evaluating a
      ;; declaration again (a reload) must not grow the list.
      (with-eval-after-load 'eglot
        (setf (alist-get modes eglot-server-programs nil nil #'equal) server)))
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

(defun emacspire-lang--marker-present-p (root marker)
  "Return non-nil when MARKER, a file name or a wildcard, exists in ROOT."
  (if (string-match-p "[*?]" marker)
      (and (directory-files root nil (wildcard-to-regexp marker) t) t)
    (file-exists-p (expand-file-name marker root))))

(defun emacspire-lang-entry-for-file (file)
  "Return the declaration of the enabled language that handles FILE, or nil.
A pattern in :files is tried first.  :markers apply to files that no pattern
claims, such as a Makefile.  A remote file (TRAMP) is routed by its name only,
since marker checks would cross the network on every open.  A language turned
off in config.yml is never returned."
  (let* ((name (file-name-nondirectory file))
         (live (cl-remove-if-not (lambda (entry) (emacspire-lang-enabled-p (car entry)))
                                 emacspire-lang--table)))
    (or (cdr (cl-find-if (lambda (entry)
                           (cl-some (lambda (pattern) (string-match-p pattern name))
                                    (plist-get (cdr entry) :files)))
                         live))
        (and (not (file-remote-p file))
             (let ((root (emacspire-project-root (file-name-directory file))))
               (and root
                    (cdr (cl-find-if
                          (lambda (entry)
                            (cl-some (lambda (marker)
                                       (emacspire-lang--marker-present-p root marker))
                                     (plist-get (cdr entry) :markers)))
                          live))))))))

(defvar emacspire-lang--grammar-asked nil
  "Grammars the user has already been asked about in this session.")

(defun emacspire-lang--offer-grammar (spec)
  "Offer once per session to install the tree-sitter grammar that SPEC needs.
The offer is made only when treesit.prompt is on, the grammar is missing, Emacs
can install grammars, and a source for the grammar is known.  Answering no is
remembered for the rest of the session, so the question is asked only once."
  (let ((grammar (plist-get spec :grammar)))
    (when (and grammar
               (emacspire-config-get "treesit.prompt" t)
               (fboundp 'treesit-install-language-grammar)
               (assq grammar treesit-language-source-alist)
               (not (memq grammar emacspire-lang--grammar-asked))
               (not (emacspire-lang-grammar-ready-p grammar)))
      (push grammar emacspire-lang--grammar-asked)
      (when (y-or-n-p (format "Install the tree-sitter grammar for %s? "
                              (plist-get spec :name)))
        (treesit-install-language-grammar grammar)))))

(defun emacspire-lang--on-find-file ()
  "Prepare the language of the file being opened, then select its mode.
Preparing is idempotent, so this is cheap for a language already in use.
It runs on every `find-file', so an error here is recorded by
`emacspire-guard' and never stops the file from opening."
  (emacspire-guard "language routing"
    (when buffer-file-name
      (let ((spec (emacspire-lang-entry-for-file buffer-file-name)))
        (when spec
          ;; The question waits until the file is open: a prompt in the hook would
          ;; hold up the file itself.
          (run-at-time 0 nil #'emacspire-lang--offer-grammar spec)
          (emacspire-lang-prepare (plist-get spec :name))
          ;; Select the mode again when it is blank, or when a remap now applies
          ;; (for example tree-sitter to classic, because the grammar is missing).
          (if (or (eq major-mode 'fundamental-mode)
                  (let ((remap (alist-get major-mode major-mode-remap-alist)))
                    (and remap (not (eq remap major-mode)))))
              (normal-mode)
            (emacspire-lang-enable-here)))))))

(add-hook 'find-file-hook #'emacspire-lang--on-find-file)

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
