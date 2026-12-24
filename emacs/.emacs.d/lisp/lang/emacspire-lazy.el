;;; emacspire-lazy.el -*- lexical-binding: t; -*-

;;; Commentary:

;; Languages cost nothing until they are needed.  This file is the index: which
;; file extensions, and which project markers, belong to which language, and
;; which language file defines it.  Opening a file whose language is not loaded
;; loads that language file, then re-selects the major mode, so the language's
;; declaration takes effect at once.  A language turned off in config.yml is
;; never loaded.  Nothing here runs on a timer.

;;; Code:

(require 'cl-lib)
(require 'emacspire-kernel)
(require 'emacspire-config)
(require 'emacspire-project)
(require 'emacspire-lang-registry)

(defvar major-mode-remap-alist)

(defconst emacspire-lazy-index
  '(;; LANGUAGE  FEATURE (lang file)   FILE PATTERNS
    ("c"          emacspire-c          ("\\.c\\'" "\\.h\\'")
      ("Makefile" "CMakeLists.txt"))
    ("cpp"        emacspire-c          ("\\.cc\\'" "\\.cpp\\'" "\\.cxx\\'"
    "\\.hpp\\'" "\\.hh\\'") ())
    ("python"     emacspire-python     ("\\.pyw?\\'")
      ("pyproject.toml" "setup.py" "requirements.txt"))
    ("go"         emacspire-go         ("\\.go\\'")
      ("go.mod"))
    ("rust"       emacspire-rust       ("\\.rs\\'")
      ("Cargo.toml"))
    ("ruby"       emacspire-ruby       ("\\.rb\\'" "\\.rake\\'" "Gemfile\\'"
    "Rakefile\\'") ("Gemfile"))
    ("javascript" emacspire-web        ("\\.jsx?\\'" "\\.mjs\\'")
      ("package.json"))
    ("typescript" emacspire-web        ("\\.tsx?\\'")
      ("tsconfig.json"))
    ("html"       emacspire-web        ("\\.html?\\'")
      ())
    ("css"        emacspire-web        ("\\.css\\'")
      ())
    ("java"       emacspire-jvm        ("\\.java\\'")
      ("pom.xml" "build.gradle"))
    ("kotlin"     emacspire-jvm        ("\\.kts?\\'")
      ("build.gradle.kts"))
    ("scala"      emacspire-jvm        ("\\.scala\\'" "\\.sbt\\'")
      ("build.sbt"))
    ("groovy"     emacspire-jvm        ("\\.groovy\\'" "\\.gradle\\'")
      ())
    ("csharp"     emacspire-csharp     ("\\.cs\\'")
      ("*.sln" "*.csproj"))
    ("dart"       emacspire-dart       ("\\.dart\\'")
      ("pubspec.yaml"))
    ("r"          emacspire-data       ("\\.[Rr]\\'")
      ())
    ("julia"      emacspire-data       ("\\.jl\\'")
      ("Project.toml"))
    ("haskell"    emacspire-functional ("\\.hs\\'")
      ("stack.yaml" "*.cabal"))
    ("clojure"    emacspire-functional ("\\.clj[sc]?\\'" "\\.edn\\'")
      ("deps.edn" "project.clj"))
    ("elixir"     emacspire-functional ("\\.exs?\\'")
      ("mix.exs"))
    ("erlang"     emacspire-functional ("\\.erl\\'")
      ("rebar.config"))
    ("ocaml"      emacspire-functional ("\\.mli?\\'")
      ("dune-project"))
    ("lua"        emacspire-lua        ("\\.lua\\'")
      ())
    ("php"        emacspire-php        ("\\.php\\'")
      ("composer.json"))
    ("prose"      emacspire-prose      ("\\.md\\'" "\\.markdown\\'"
    "\\.ya?ml\\'" "\\.toml\\'") ())
    ("terraform"  emacspire-terraform      ("\\.tf\\'")
      ("main.tf"))
    ("shell"      emacspire-shell      ("\\.sh\\'" "\\.bash\\'" "\\.zsh\\'")
      ())
    ("sql"        emacspire-sql        ("\\.sql\\'")
      ())
    ("zig"        emacspire-systems    ("\\.zig\\'")
      ("build.zig"))
    ("nix"        emacspire-systems    ("\\.nix\\'")
      ("flake.nix"))
    ("d"          emacspire-systems    ("\\.d\\'")
      ("dub.json")))
  "Which file patterns and project markers route to which language file.
Each entry is (LANGUAGE FEATURE PATTERNS MARKERS).  A language's declaration
lives in its FEATURE file; this index only routes to it.  A test checks that the
index and the language files agree.")

(defvar emacspire-lazy--loaded nil
  "Language files that this session has already loaded.")

(defun emacspire-lazy--enabled-entries ()
  "Return the index entries whose language is turned on in config.yml."
  (cl-remove-if-not (lambda (entry)
                      (emacspire-config-get (format "languages.%s" (car
                      entry)) t))
                    emacspire-lazy-index))

(defun emacspire-lazy--marker-present-p (root marker)
  "Return non-nil when MARKER, a file name or a wildcard, exists in ROOT."
  (if (string-match-p "[*?]" marker)
      (and (directory-files root nil (wildcard-to-regexp marker) t) t)
    (file-exists-p (expand-file-name marker root))))

(defun emacspire-lazy-entry-for-file (file)
  "Return the enabled index entry that handles FILE, or nil.
A file pattern is tried first.  Project markers apply to files that no
pattern claims, such as a Makefile or a file with no extension.  A remote
file (TRAMP) is routed by its name only: marker checks would cross the
network on every open."
  (let ((name (file-name-nondirectory file))
        (entries (emacspire-lazy--enabled-entries)))
    (or (cl-find-if (lambda (entry)
                      (cl-some (lambda (pattern) (string-match-p pattern name))
                               (nth 2 entry)))
                    entries)
        (and (not (file-remote-p file))
             (let ((root (emacspire-project-root (file-name-directory file))))
               (and root
                    (cl-find-if (lambda (entry)
                                  (cl-some (lambda (marker)
                                             (emacspire-lazy--marker-present-p
                                              root marker))
                                           (nth 3 entry)))
                                entries)))))))

(defun emacspire-lazy-load (feature)
  "Load the language file FEATURE once.  Return non-nil when it is loaded."
  (or (memq feature emacspire-lazy--loaded)
      (progn
        (push feature emacspire-lazy--loaded)
        (emacspire-require feature))))

(defun emacspire-lazy--on-find-file ()
  "Load and prepare the language of the file being opened, then select its mode.
Loading is idempotent, and so is preparing, so this is cheap for a language that
is already in use.  This runs on every `find-file', so an error here must not
stop the file from opening: it is recorded by `emacspire-guard' instead."
  (emacspire-guard "lazy"
    (when buffer-file-name
      (let ((entry (emacspire-lazy-entry-for-file buffer-file-name)))
        (when entry
          (emacspire-lazy-load (nth 1 entry))
          (emacspire-lang-prepare (nth 0 entry))
          ;; Select the mode again when it is blank, or when a remap now applies
          ;; (for example tree-sitter to classic, because the grammar is missing).
          (if (or (eq major-mode 'fundamental-mode)
                  (let ((remap (alist-get major-mode major-mode-remap-alist)))
                    (and remap (not (eq remap major-mode)))))
              (normal-mode)
            (emacspire-lang-enable-here)))))))

(add-hook 'find-file-hook #'emacspire-lazy--on-find-file)

(provide 'emacspire-lazy)
;;; emacspire-lazy.el ends here
