;;; emacspire-config.el --- Typed configuration loader -*- lexical-binding: t; -*-

;;; Commentary:

;; config.yml is read by a deliberately small YAML subset:
;;
;;   key: value                 scalars: text, numbers, true/false, null
;;   key:                       a nested map, indented two spaces
;;     child: value
;;   key:                       a block list
;;     - item
;;   key: [a, "b c"]            a flow list
;;   # comment                  full-line, or after a value and a space
;;
;; Tabs are rejected for indentation.  Parsing keeps every scalar as text;
;; `emacspire-config-schema' then coerces each value to its declared type.
;; So nothing becomes a symbol or a path by accident.  Problems are collected
;; with line numbers and listed by `emacspire-config-show'.  They never stop
;; Emacs from starting: an invalid value falls back to its schema default.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'emacspire-kernel)

(defgroup emacspire-config nil
  "Reading and validating config.yml."
  :group 'emacspire)

(defcustom emacspire-config-file
  (expand-file-name "config.yml" user-emacs-directory)
  "The configuration file read at startup."
  :type 'file :group 'emacspire-config)

(defvar emacspire-config-reload-hook nil
  "Hook run after `emacspire-config-reload' has applied a new configuration.")

(defvar emacspire-config--current nil
  "Plist from the last `emacspire-config-build', with keys
:values (typed, by dotted key), :raw (uncoerced, by dotted key),
:environment (a string) and :problems (a list of strings).")

;;;; Schema

(defconst emacspire-config-schema
  '(;; KEY                                  TYPE     DEFAULT             DOC                                               [CHOICES]
    ("environment"                          string   "auto"              "auto, or the name of an environments entry")
    ("general.theme"                        symbol   ef-dark             "Theme loaded at startup")
    ("general.font"                         string   "JetBrains Mono"    "Primary font family")
    ("general.font-size"                    integer  11                  "Point size of the default face")
    ("font.fallbacks"                       strings  ("Cascadia Code" "Fira Code" "Iosevka" "Source Code Pro" "DejaVu Sans Mono" "Monospace") "Monospace families tried in order when the configured font is missing")
    ("font.variable-family"                 string   "Inter"             "Family for variable-pitch text; empty leaves that face alone")
    ("general.show-dashboard"               boolean  t                   "Show the dashboard instead of *scratch*")
    ("theme.auto-switch"                    boolean  nil                 "Switch dark and light by the clock")
    ("theme.dark"                           symbol   ef-dark             "Theme used at night when auto-switch is on")
    ("theme.light"                          symbol   ef-light            "Theme used by day when auto-switch is on")
    ("theme.dark-hour"                      integer  19                  "Hour (0-23) when dark begins")
    ("theme.light-hour"                     integer  7                   "Hour (0-23) when light begins")
    ("completion.snippets"                  boolean  t                   "Expand snippets with tempel")
    ("completion.delay"                     float    0.15                "Seconds before the candidate popup appears")
    ("completion.auto-prefix"               integer  1                   "Characters typed before completion starts")
    ("completion.fuzzy-matching"            boolean  t                   "Match candidates in any order")
    ("completion.preview"                   boolean  t                   "Preview the selected candidate")
    ("completion.popup-height"              integer  16                  "Maximum rows in the candidate popup")
    ("lsp.enable"                           boolean  t                   "Start language servers")
    ("ui.breadcrumbs"                       boolean  t                   "Show the path to the symbol at point in the header line (breadcrumb)")
    ("docs.offline"                         boolean  t                   "Search offline Dash docsets (dash-docs, C-c H s)")
    ("docs.docsets"                         string   "Python_3, TypeScript, Go, C" "Comma-separated docsets to search offline")
    ("writing.width"                        integer  72                  "Line width for writing mode (writing.width, C-c W w)")
    ("lsp.inlay-hints"                      boolean  t                   "Show inlay hints from the language server, where Emacs supports them")
    ("editing.editorconfig"                 boolean  t                   "Apply .editorconfig settings to every file")
    ("ui.popups"                            boolean  t                   "Manage help, output and REPL windows as popups (popper)")
    ("ui.tree"                              boolean  t                   "Offer the project file tree (treemacs) on C-c T t")
    ("project.direnv"                       boolean  t                   "Load per-project environments from .envrc (envrc)")
    ("setup.first-run"                      boolean  t                   "Show the doctor once, on the first start")
    ("treesit.prompt"                       boolean  t                   "Offer once per session to install a missing tree-sitter grammar")
    ("lsp.large-file-threshold"             integer  100000              "Bytes above which LSP features are trimmed")
    ("lsp.idle-delay"                       float    0.5                 "Seconds of idle time before Eglot sends edits to the server")
    ("formatting.on-save"                   boolean  t                   "Format buffers when saving")
    ("formatting.show-errors"               symbol   errors              "Log all formatter output, or only errors"        (all errors))
    ("performance.read-process-output-max"  integer  4194304             "Bytes read from a process per call")
    ("performance.native-comp-jobs"         integer  0                   "Parallel native-compilation jobs; 0 means half the CPUs, at most four")
    ("performance.gc-threshold-mb"          integer  100                 "Garbage-collection threshold once startup has finished, in megabytes")
    ("performance.gc-idle-seconds"          integer  60                  "Idle seconds before an opportunistic full garbage collection")
    ("features.dashboard"                   boolean  t                   "Enable the dashboard")
    ("features.which-key"                   boolean  t                   "Show key hints after a prefix")
    ("features.beacon"                      boolean  t                   "Flash the cursor after window changes")
    ("features.rainbow-delimiters"          boolean  t                   "Colour nested brackets")
    ("features.highlight-indent-guides"     boolean  t                   "Draw indentation guides")
    ("features.pulsar"                      boolean  t                   "Pulse the line after jumps")
    ("features.line-numbers"                boolean  t                   "Show line numbers")
    ("features.relative-line-numbers"       boolean  nil                 "Relative rather than absolute line numbers")
    ("features.modeline"                    symbol   doom-modeline       "Mode line implementation"                        (doom-modeline simple))
    ("features.modeline-height"             integer  32                  "Mode line height in pixels")
    ("editing.surround"                     boolean  t                   "Surround and unsurround text")
    ("editing.smartparens"                  boolean  t                   "Pair brackets and quotes")
    ("editing.trim-on-save"                 boolean  t                   "Delete trailing whitespace when saving")
    ("workspace.enable"                     boolean  t                   "Use perspective workspaces")
    ("workspace.auto-switch"                boolean  t                   "Switch workspace with the project")
    ("workspace.save-on-exit"               boolean  t                   "Save workspaces when Emacs exits")
    ("workspace.state-file"                 path     "var/persp-state"   "Where workspaces are saved")
    ("workspace.defaults"                   strings  ("main" "debug" "scratch") "Workspaces created at startup")
    ("project.enable"                       boolean  t                   "Enable project integration")
    ("project.search-paths"                 paths    ("~/projects" "~/work" "~/code") "Directories scanned for projects")
    ("project.ignored-directories"          strings  (".git" "node_modules" "__pycache__" "target" "build" "dist" ".venv" "venv" ".next" ".nuxt" "coverage" ".cache") "Directories never searched")
    ("git.enable"                           boolean  t                   "Enable Git integration")
    ("git.auto-revert"                      boolean  t                   "Refresh files inside a Git work tree when Git changes them; other files are left alone")
    ("git.fill-column"                      integer  72                  "Column at which commit messages wrap")
    ("git.summary-max-length"               integer  50                  "Longest commit summary line")
    ("git.blame"                            boolean  t                   "Enable inline blame commands")
    ("git.gutter"                           boolean  t                   "Show changed lines in the margin")
    ("terminal.enable"                      boolean  t                   "Enable terminal integration")
    ("terminal.max-scrollback"              integer  100000              "Lines kept in a terminal buffer")
    ("terminal.kill-buffer-on-exit"         boolean  t                   "Close the buffer when the shell exits")
    ("debug.enable"                         boolean  t                   "Enable the debugger integration")
    ("windows.split-width-threshold"        integer  160                 "Width from which a split is side by side")
    ("search.long-line-length"              integer  100                 "Characters before a line counts as long in occur")
    ("spelling.enable"                      boolean  t                   "Enable on-the-fly spell checking")
    ("spelling.language"                    string   "en_US"             "Dictionary used by Ispell and Flyspell")
    ("recovery.max-crashes"                 integer  3                   "Consecutive crashes before the health check fails")
    ("recovery.keep-last-good"              boolean  t                   "Keep a copy of config.yml after each healthy start")
    ("repl.window-height"                   float    0.35                "Fraction of the frame used by REPL windows")
    ("repl.side"                            symbol   bottom              "Side where REPL windows appear"                  (bottom top left right))
    ("repl.auto-focus"                      boolean  t                   "Move point into a REPL when it opens")
    ("org.directory"                        path     "~/org"             "Org root; environments.<name>.org-directory overrides")
    ("org.agenda-files"                     paths    nil                 "Agenda files; empty means every .org file in the root")
    ("database.default-connection"          string   nil                 "Connection opened by default")
    ("devops.docker-enable"                 boolean  t                   "Enable Docker commands")
    ("devops.kubernetes-enable"             boolean  nil                 "Enable Kubernetes commands (needs kubectl)")
    ("devops.terraform-enable"              boolean  t                   "Enable Terraform commands")
    ("security.tls-verify"                  boolean  t                   "Verify TLS certificates")
    ("security.tls-min-prime-bits"          integer  3072                "Minimum Diffie-Hellman prime size")
    ("security.package-signatures"          symbol   require             "Applies to package.el only; straight.el does not verify signatures"                        (require allow-unsigned))
    ("security.network-security-level"      symbol   high                "Network security level"                          (low medium high))
    ("security.auth-sources"                paths    ("~/.authinfo.gpg" "~/.netrc") "Credential files, in order of preference")
    ("telemetry.enabled"                    boolean  t                   "Keep local usage statistics")
    ("telemetry.max-log-size"               integer  10485760            "Bytes before the telemetry log rotates")
    ("advanced.custom-load-path"            paths    nil                 "Extra directories added to load-path"))
  "Every setting emacspire understands.
Each entry is (KEY TYPE DEFAULT DOC [CHOICES]).  TYPE is one of `string',
`symbol', `boolean', `integer', `float', `path', `paths' or `strings'.
CHOICES, when present, lists the only symbols a `symbol' setting may take.")

(defconst emacspire-config-dynamic
  '(("languages"             . boolean)
    ("formatting"            . string)
    ("registers"             . path)
    ("database.connections"  . raw)
    ("environments"          . raw))
  "Prefixes whose children are open-ended, so they are not listed one by one.
Each entry is (PREFIX . TYPE).  `raw' values are kept exactly as parsed.")

(defconst emacspire-config-environment-keys
  '(("theme"            symbol  nil  "Theme for this environment")
    ("git-user-name"    string  nil  "Commit author name for this environment")
    ("git-user-email"   string  nil  "Commit author email for this environment")
    ("org-directory"    path    nil  "Org root for this environment")
    ("org-agenda-files" paths   nil  "Agenda files for this environment"))
  "Settings that an environments.<name> entry may override.
Each entry is (KEY TYPE DEFAULT DOC).  Any other setting under an environment is
reported as a problem, so a misspelled override is never ignored silently.
environments.<name>.match is also allowed: it chooses the environment.")

(defconst emacspire-config-language-names
  '("c" "cpp" "python" "go" "rust" "ruby" "javascript" "typescript" "html" "css"
    "java" "kotlin" "scala" "groovy" "csharp" "dart" "r" "julia" "haskell"
    "clojure" "elixir" "erlang" "ocaml" "lua" "php" "prose" "terraform" "shell"
    "sql" "zig" "nix" "d")
  "Names that languages.<name> may set.  A test keeps this equal to the language
index in emacspire/languages/emacspire-lang-registry.el.")

(defconst emacspire-config-formatter-languages
  '("python" "javascript" "typescript" "html" "css" "rust" "go" "c" "shell" "lua")
  "Names that formatting.<name> may set: the languages that have a formatter.")

(defconst emacspire-config-formatter-names
  '("black" "ruff" "prettier" "rustfmt" "gofmt" "clang-format" "shfmt" "stylua")
  "Names that formatting.<language> may set.  A test keeps this equal to the
formatter table in emacspire/ide/emacspire-format.el.")

(defconst emacspire-config--default-environment-hosts
  '(("work" "work" "corp")
    ("home" "home" "personal"))
  "Hostname words that select an environment when config.yml does not say.
Words are compared whole, so \"network\" never matches \"work\".")

;;;; Parsing

(defconst emacspire-config--key-regexp
  "\\`\\([A-Za-z0-9_.-]+\\):\\(?:[ \t]+\\(.*\\)\\)?\\'"
  "Matches `key: value' and `key:' once indentation has been removed.")

(defun emacspire-config--tokenize (text)
  "Split TEXT into meaningful lines.  Return (TOKENS . ERRORS).
Each token is (LINE INDENT BODY).  Blank and comment-only lines are dropped."
  (let ((tokens nil) (errors nil) (line 0))
    (dolist (raw (split-string text "\n"))
      (setq line (1+ line))
      (let* ((clean (string-trim-right raw "[ \t\r]+"))
             (lead (if (string-match "\\`[ \t]*" clean) (match-string 0 clean) ""))
             (body (substring clean (length lead))))
        (cond
         ((or (string-empty-p body) (string-prefix-p "#" body)) nil)
         ((string-match-p "\t" lead)
          (push (cons line "tabs are not allowed for indentation; use spaces") errors))
         (t (push (list line (length lead) body) tokens)))))
    (cons (nreverse tokens) (nreverse errors))))

(defun emacspire-config--strip-comment (text)
  "Return TEXT without a trailing comment.
A `#' starts a comment only when it follows whitespace and sits outside quotes."
  (let ((i 0) (n (length text)) (quote-char nil) (prev ?\s) (cut nil))
    (while (and (< i n) (not cut))
      (let ((c (aref text i)))
        (cond
         (quote-char (when (eq c quote-char) (setq quote-char nil)))
         ((and (memq c '(?\" ?\')) (memq prev '(?\s ?\t ?\[ ?,)))
          (setq quote-char c))
         ((and (eq c ?#) (memq prev '(?\s ?\t)))
          (setq cut i))))
      (setq prev (aref text i)
            i (1+ i)))
    (string-trim-right (if cut (substring text 0 cut) text))))

(defun emacspire-config--unscalar (text)
  "Return TEXT as a plain string, or nil for an empty value or null.
Quotes are removed; no other interpretation is applied."
  (let* ((s (string-trim text))
         (n (length s)))
    (cond
     ((or (string-empty-p s) (member s '("null" "Null" "NULL" "~"))) nil)
     ((and (>= n 2) (memq (aref s 0) '(?\" ?\')) (eq (aref s 0) (aref s (1- n))))
      (substring s 1 (1- n)))
     (t s))))

(defun emacspire-config--split-flow (body)
  "Split BODY, the inside of a flow list, at commas outside quotes."
  (let ((items nil) (current "") (quote-char nil) (i 0) (n (length body)))
    (while (< i n)
      (let ((c (aref body i)))
        (cond
         (quote-char
          (setq current (concat current (char-to-string c)))
          (when (eq c quote-char) (setq quote-char nil)))
         ((memq c '(?\" ?\'))
          (setq quote-char c
                current (concat current (char-to-string c))))
         ((eq c ?,)
          (push current items)
          (setq current ""))
         (t (setq current (concat current (char-to-string c))))))
      (setq i (1+ i)))
    (push current items)
    (nreverse items)))

(defun emacspire-config--flow (text line fail)
  "Parse the flow list TEXT, such as [a, \"b c\"], into a list of strings.
Report a missing closing bracket through FAIL, called with LINE and a message."
  (if (not (string-suffix-p "]" text))
      (progn (funcall fail line "flow list is missing its closing ']'") nil)
    (delq nil (mapcar #'emacspire-config--unscalar
                      (emacspire-config--split-flow (substring text 1 -1))))))

(defun emacspire-config--parse-tokens (tokens)
  "Parse TOKENS, from `emacspire-config--tokenize', into (TREE . ERRORS).
TREE is an alist keyed by symbols; block and flow lists become lists of strings."
  (let (errors)
    (cl-labels
        ((fail (line message) (push (cons line message) errors))
         (indent-of (token) (nth 1 token))
         (body-of (token) (nth 2 token))
         (line-of (token) (nth 0 token))
         (next-indent () (and tokens (indent-of (car tokens))))
         (list-item-p (text) (or (string= text "-") (string-prefix-p "- " text)))
         (scalar (text line)
           (let ((stripped (emacspire-config--strip-comment text)))
             (if (string-prefix-p "[" stripped)
                 (emacspire-config--flow stripped line #'fail)
               (emacspire-config--unscalar stripped))))
         (parse-block (indent)
           (cond ((null tokens) nil)
                 ((list-item-p (body-of (car tokens))) (parse-list indent))
                 (t (parse-map indent))))
         (parse-list (indent)
           (let (items)
             (while (and tokens (eql (next-indent) indent)
                         (list-item-p (body-of (car tokens))))
               (let* ((token (pop tokens))
                      (value (scalar (string-trim-left (substring (body-of token) 1))
                                     (line-of token))))
                 (if value
                     (push value items)
                   (fail (line-of token) "empty list item"))))
             (nreverse items)))
         (parse-map (indent)
           (let (entries)
             (while (and tokens (eql (next-indent) indent))
               (let* ((token (pop tokens))
                      (line (line-of token))
                      (body (body-of token)))
                 (cond
                  ((list-item-p body)
                   (fail line "list item where a 'key: value' was expected"))
                  ((string-match emacspire-config--key-regexp body)
                   ;; Capture the match groups before calling anything else
                   ;; that might reuse the match data.
                   (let* ((key (intern (match-string 1 body)))
                          (rest (match-string 2 body))
                          (inline (and rest (emacspire-config--strip-comment rest))))
                     (push (cons key
                                 (cond
                                  ((and inline (not (string-empty-p inline)))
                                   (scalar inline line))
                                  ((and tokens (> (next-indent) indent))
                                   (parse-block (next-indent)))
                                  (t nil)))
                           entries)))
                  (t (fail line (format "expected 'key: value', got '%s'" body))))))
             (while (and tokens (> (next-indent) indent))
               (fail (line-of (pop tokens)) "unexpected indentation"))
             (nreverse entries))))
      (let ((tree (parse-block (or (next-indent) 0))))
        (while tokens
          (fail (line-of (pop tokens)) "unexpected indentation"))
        (cons tree (nreverse errors))))))

(defun emacspire-config--parse-file (file)
  "Return (TREE . ERRORS) for FILE.  A missing file is an empty tree, not an error."
  (if (not (file-readable-p file))
      (cons nil nil)
    (condition-case err
        (let* ((text (with-temp-buffer
                       (let ((coding-system-for-read 'utf-8))
                         (insert-file-contents file))
                       (buffer-string)))
               (lexed (emacspire-config--tokenize text))
               (parsed (emacspire-config--parse-tokens (car lexed))))
          (cons (car parsed)
                (sort (append (cdr lexed) (cdr parsed))
                      (lambda (a b) (< (car a) (car b))))))
      (error (cons nil (list (cons 0 (format "cannot read the file: %s"
                                             (error-message-string err)))))))))

;;;; Coercion

(defun emacspire-config--expand-path (text)
  "Expand TEXT.  Relative paths are taken relative to `user-emacs-directory'."
  (if (or (file-name-absolute-p text) (string-prefix-p "~" text))
      (expand-file-name text)
    (expand-file-name text user-emacs-directory)))

(defun emacspire-config--coerce (type raw)
  "Coerce RAW, a parsed value, to TYPE.
Return (VALUE . nil) on success, or (nil . REASON) on failure."
  (pcase type
    ('raw     (cons raw nil))
    ('string  (if (stringp raw) (cons raw nil) (cons nil "expected text")))
    ('symbol  (if (stringp raw) (cons (intern raw) nil) (cons nil "expected a name")))
    ('path    (if (stringp raw)
                  (cons (emacspire-config--expand-path raw) nil)
                (cons nil "expected a path")))
    ('paths   (cond ((stringp raw)
                     (cons (list (emacspire-config--expand-path raw)) nil))
                    ((and (listp raw) (cl-every #'stringp raw))
                     (cons (mapcar #'emacspire-config--expand-path raw) nil))
                    (t (cons nil "expected a list of paths"))))
    ('strings (cond ((stringp raw) (cons (list raw) nil))
                    ((and (listp raw) (cl-every #'stringp raw)) (cons raw nil))
                    (t (cons nil "expected a list of text values"))))
    ('boolean (pcase raw
                ((or "true" "yes" "on")  (cons t nil))
                ((or "false" "no" "off") (cons nil nil))
                (_ (cons nil "expected true or false"))))
    ('integer (if (and (stringp raw) (string-match-p "\\`-?[0-9]+\\'" raw))
                  (cons (string-to-number raw) nil)
                (cons nil "expected a whole number")))
    ('float   (if (and (stringp raw)
                       (string-match-p "\\`-?[0-9]+\\(?:\\.[0-9]+\\)?\\'" raw))
                  (cons (float (string-to-number raw)) nil)
                (cons nil "expected a number")))
    (_        (cons nil (format "unknown type %S" type)))))

(defun emacspire-config--map-p (value)
  "Return non-nil when VALUE is a parsed mapping: an alist keyed by symbols."
  (and (consp value)
       (cl-every (lambda (cell) (and (consp cell) (symbolp (car cell)))) value)))

(defun emacspire-config--flatten (tree prefix table)
  "Store every leaf of TREE in TABLE under its dotted key below PREFIX.
Null values are treated as absent, so the schema default applies."
  (dolist (cell tree)
    (let ((path (if prefix
                    (concat prefix "." (symbol-name (car cell)))
                  (symbol-name (car cell))))
          (value (cdr cell)))
      (cond ((null value) nil)
            ((emacspire-config--map-p value)
             (emacspire-config--flatten value path table))
            (t (puthash path value table))))))

(defun emacspire-config--type-of (key)
  "Return the declared type of KEY, or nil when KEY is not a known setting."
  (or (nth 1 (assoc key emacspire-config-schema))
      (cl-loop for (prefix . type) in emacspire-config-dynamic
               when (string-prefix-p (concat prefix ".") key)
               return type)))

(defun emacspire-config--default (spec)
  "Return the default value for schema entry SPEC, with paths expanded."
  (let ((type (nth 1 spec)) (default (nth 2 spec)))
    (cond ((and (eq type 'path) (stringp default))
           (emacspire-config--expand-path default))
          ((and (eq type 'paths) default)
           (mapcar #'emacspire-config--expand-path default))
          (t default))))

(defun emacspire-config--unknown-language-p (key)
  "Return non-nil when KEY is languages.<name> or formatting.<name> with an
unknown name.  Schema keys are checked by their own rules, so they never reach
this function."
  (cond ((string-match "\\`languages\\.\\(.+\\)\\'" key)
         (not (member (match-string 1 key) emacspire-config-language-names)))
        ((string-match "\\`formatting\\.\\(.+\\)\\'" key)
         (not (member (match-string 1 key) emacspire-config-formatter-languages)))))

(defun emacspire-config--unknown-environment-key-p (key)
  "Non-nil when KEY is environments.<name>.<setting> with a setting that an
environment may not override."
  (when (string-match "\\`environments\\.[^.]+\\.\\(.+\\)\\'" key)
    (let ((setting (match-string 1 key)))
      (not (or (string= setting "match")
               (assoc setting emacspire-config-environment-keys))))))

(defun emacspire-config--apply (raw values)
  "Coerce every entry of RAW into the hash table VALUES.
Fill in schema defaults for anything absent.  Return a sorted list of problems."
  (let (problems)
    (maphash
     (lambda (key raw-value)
       (let ((type (emacspire-config--type-of key)))
         (if (null type)
             (push (format (concat "unknown key '%s' (settings for modules that are not "
                                   "in this release look the same; see docs/MIGRATION.md)")
                           key)
                   problems)
           (let ((result (emacspire-config--coerce type raw-value))
                 (choices (nth 4 (assoc key emacspire-config-schema))))
             (cond
              ((cdr result)
               (push (format "'%s': %s; using the default" key (cdr result)) problems))
              ((and choices (not (memq (car result) choices)))
               (push (format "'%s': %s is not one of %s; using the default"
                             key (car result) choices)
                     problems))
              ((and (not (assoc key emacspire-config-schema))
                    (emacspire-config--unknown-language-p key))
               (push (format "'%s': no language has that name; ignored" key)
                     problems))
              ((and (not (assoc key emacspire-config-schema))
                    (string-prefix-p "formatting." key)
                    (not (member (car result) emacspire-config-formatter-names)))
               (push (format "'%s': %s is not a known formatter (%s); ignored"
                             key (car result)
                             (mapconcat #'identity emacspire-config-formatter-names ", "))
                     problems))
              (t (puthash key (car result) values)))))))
     raw)
    (maphash
     (lambda (key _value)
       (when (emacspire-config--unknown-environment-key-p key)
         (push (format "'%s': an environment cannot override this; ignored" key)
               problems)))
     raw)
    (dolist (spec emacspire-config-schema)
      (when (eq (gethash (car spec) values 'emacspire--absent) 'emacspire--absent)
        (puthash (car spec) (emacspire-config--default spec) values)))
    (sort problems #'string<)))

;;;; Environments

(defun emacspire-config--key (key)
  "Return KEY, a symbol or a string, as a dotted string."
  (if (symbolp key) (symbol-name key) key))

(defun emacspire-config--host-table (raw)
  "Return an alist of (ENVIRONMENT . HOST-WORDS) from defaults and config."
  (let ((table (copy-alist emacspire-config--default-environment-hosts)))
    (maphash
     (lambda (key value)
       (when (string-match "\\`environments\\.\\([^.]+\\)\\.match\\'" key)
         (let ((env (match-string 1 key)))
           (when (and (listp value) (cl-every #'stringp value))
             (setf (alist-get env table nil nil #'equal) value)))))
     raw)
    table))

(defun emacspire-config--from-host (raw)
  "Pick an environment from whole words in the host name, or \"default\"."
  (let* ((words (split-string (downcase (or (system-name) "")) "[-._ ]+" t))
         (hit (cl-loop for (env . env-words) in (emacspire-config--host-table raw)
                       when (cl-intersection words (mapcar #'downcase env-words)
                                             :test #'equal)
                       return env)))
    (or hit "default")))

(defun emacspire-config--detect-environment (raw)
  "Return the active environment name.
Precedence: EMACSPIRE_ENV, then the `environment' key, then the host name."
  (let ((forced (or (getenv "EMACSPIRE_ENV") (getenv "EMACS_ENVIRONMENT")))
        (configured (gethash "environment" raw)))
    (cond ((and forced (not (string-empty-p forced))) forced)
          ((and (stringp configured) (not (member configured '("auto" ""))))
           configured)
          (t (emacspire-config--from-host raw)))))

;;;; Public interface

(defun emacspire-config-children (prefix)
  "Return an alist of (SUFFIX . VALUE) for every active key under PREFIX.
For example, (emacspire-config-children \"registers\") might return
((\"init\" . \"/home/me/.emacs.d/init.el\") ...), sorted by suffix."
  (let ((values (plist-get emacspire-config--current :values))
        (dot (concat prefix "."))
        result)
    (when values
      (maphash (lambda (key value)
                 (when (string-prefix-p dot key)
                   (push (cons (substring key (length dot)) value) result)))
               values))
    (sort result (lambda (a b) (string< (car a) (car b))))))

(defun emacspire-config-build (&optional file)
  "Parse FILE (default `emacspire-config-file') without making it active.
Return a plist with :values, :raw, :environment and :problems.  Pure apart
from reading FILE, so it is safe to call from tests and from CI."
  (let* ((file (or file emacspire-config-file))
         (parsed (emacspire-config--parse-file file))
         (raw (make-hash-table :test 'equal))
         (values (make-hash-table :test 'equal))
         (syntax (mapcar (lambda (e)
                           (if (and (integerp (car e)) (> (car e) 0))
                               (format "line %d: %s" (car e) (cdr e))
                             (cdr e)))
                         (cdr parsed))))
    (emacspire-config--flatten (car parsed) nil raw)
    (let* ((environment (emacspire-config--detect-environment raw))
           (problems (emacspire-config--apply raw values)))
      (list :values values
            :raw raw
            :environment environment
            :problems (append syntax problems)))))

(defun emacspire-config--fallback (message)
  "Return a plist holding only schema defaults, reporting MESSAGE."
  (let ((values (make-hash-table :test 'equal)))
    (dolist (spec emacspire-config-schema)
      (puthash (car spec) (emacspire-config--default spec) values))
    (list :values values
          :raw (make-hash-table :test 'equal)
          :environment "default"
          :problems (list message))))

(defun emacspire-config-load (&optional file)
  "Make FILE (default `emacspire-config-file') the active configuration.
Never signals.  Return the plist from `emacspire-config-build'."
  (let ((built (condition-case err
                   (emacspire-config-build file)
                 (error (emacspire-config--fallback
                         (format "could not load configuration: %s"
                                 (error-message-string err)))))))
    (setq emacspire-config--current built)
    (let ((n (length (plist-get built :problems))))
      (when (> n 0)
        (message "emacspire: %d configuration problem%s (M-x emacspire-config-show)"
                 n (if (= n 1) "" "s"))))
    built))

(defconst emacspire-config-project-file-name ".emacspire.yml"
  "The per-project settings file, found in a project folder or above it.")

(defconst emacspire-config-project-keys '("editing.trim-on-save" "treesit.prompt")
  "Settings a project file may set.  Each is read when a buffer is edited or saved,
so a project value takes effect there.  Settings read at startup stay global.")

(defvar-local emacspire-config--project nil
  "The project settings that apply to this buffer, as a hash table, or nil.")

(defvar emacspire-config--project-cache nil
  "Project files already read: a list of (FILE MTIME BUILT).")

(defun emacspire-config-get (key &optional default)
  "Return the active value of KEY, a dotted string or symbol, or DEFAULT.
A project file's value for this buffer wins over the global one.
Values are already typed: booleans are t or nil, paths are absolute."
  (let* ((normal (emacspire-config--key key))
         ;; A project may set a boolean to false, which is nil: so ask whether the
         ;; key is present at all, not whether its value is true.
         (unset 'emacspire-config--unset)
         (project (if emacspire-config--project
                      (gethash normal emacspire-config--project unset)
                    unset))
         (values (plist-get emacspire-config--current :values)))
    (cond ((not (eq project unset)) project)
          (values (gethash normal values default))
          (t default))))

(defun emacspire-config-project-file (dir)
  "Return the project settings file that applies to DIR, or nil."
  (let ((root (locate-dominating-file dir emacspire-config-project-file-name)))
    (and root (expand-file-name emacspire-config-project-file-name root))))

(defun emacspire-config--project-built (file)
  "Return the parsed FILE, reading it again only when it has changed."
  (let* ((mtime (file-attribute-modification-time (file-attributes file)))
         (hit (assoc file emacspire-config--project-cache)))
    (if (and hit (equal (nth 1 hit) mtime))
        (nth 2 hit)
      (let ((built (emacspire-config-build file)))
        (setq emacspire-config--project-cache
              (cons (list file mtime built)
                    (assoc-delete-all file emacspire-config--project-cache)))
        built))))

(defun emacspire-config-project-settings (file)
  "Return (VALUES . PROBLEMS) for the project file FILE.
VALUES is a hash of the allowed settings FILE sets.  PROBLEMS names every
setting that is not allowed, and every problem the file has."
  (let* ((built (emacspire-config--project-built file))
         (values (make-hash-table :test 'equal))
         (problems (copy-sequence (plist-get built :problems))))
    (maphash (lambda (key _raw)
               (if (member key emacspire-config-project-keys)
                   (puthash key (gethash key (plist-get built :values)) values)
                 (push (format "%s: not a project setting (a project file may set: %s)"
                               key (mapconcat #'identity emacspire-config-project-keys ", "))
                       problems)))
             (plist-get built :raw))
    (cons values problems)))

(defun emacspire-config--project-on-find-file ()
  "Give this buffer the settings of its project file, if it has one."
  (setq emacspire-config--project nil)
  (when buffer-file-name
    (let ((file (emacspire-config-project-file (file-name-directory buffer-file-name))))
      (when file
        (setq emacspire-config--project (car (emacspire-config-project-settings file)))))))

;; Runs before the language routing, so a project's treesit.prompt is in place when
;; that routing asks its question.
(add-hook 'find-file-hook #'emacspire-config--project-on-find-file -95)

(defun emacspire-config-environment ()
  "Return the name of the active environment, such as \"work\" or \"default\"."
  (or (plist-get emacspire-config--current :environment) "default"))

(defun emacspire-config--note-problem (message)
  "Add MESSAGE to the active problem list, once."
  (when emacspire-config--current
    (setq emacspire-config--current
          (plist-put emacspire-config--current :problems
                     (cl-adjoin message (plist-get emacspire-config--current :problems)
                                 :test #'equal)))))

(defun emacspire-config-env-get (key type &optional default)
  "Return environments.<active>.KEY, coerced to TYPE, or DEFAULT when unset.
This is the only way an environment overrides a general setting, so every
override is visible in one place."
  (let* ((raw (plist-get emacspire-config--current :raw))
         (path (format "environments.%s.%s"
                       (emacspire-config-environment) (emacspire-config--key key)))
         (value (and raw (gethash path raw))))
    (if (null value)
        default
      (let ((result (emacspire-config--coerce type value)))
        (if (cdr result)
            (progn
              (emacspire-config--note-problem
               (format "'%s': %s; using the default" path (cdr result)))
              default)
          (car result))))))

(defun emacspire-config-problems ()
  "Return the list of problems found in the active configuration."
  (plist-get emacspire-config--current :problems))

(defun emacspire-config-validate (&optional file)
  "Return the problems in FILE (default the config file).  Empty means valid.
Used by the test suite and CI to reject a broken config.yml before it ships."
  (plist-get (emacspire-config-build file) :problems))

(defun emacspire-config-reload ()
  "Re-read config.yml, then run each handler in `emacspire-config-reload-hook'.
Each handler runs under its own guard, so a handler that fails is recorded (see
M-x emacspire-timeline) and the rest still run."
  (interactive)
  (emacspire-config-load)
  (let ((before emacspire-runtime-errors))
    (dolist (handler emacspire-config-reload-hook)
      (emacspire-guard (format "reload %s" handler)
        (funcall handler)))
    (message "emacspire: configuration reloaded (environment: %s)%s"
             (emacspire-config-environment)
             (if (eq before emacspire-runtime-errors)
                 ""
               "; a reload handler failed"))))

(defun emacspire-config-show ()
  "Show every active setting, its current value, and any problems."
  (interactive)
  (with-current-buffer (get-buffer-create "*emacspire config*")
    (let ((inhibit-read-only t))
      (erase-buffer)
      (insert (format "File:        %s\nEnvironment: %s\n\n"
                      emacspire-config-file (emacspire-config-environment)))
      (dolist (spec emacspire-config-schema)
        (insert (format "%-38s %-30s %s\n"
                        (car spec)
                        (prin1-to-string (emacspire-config-get (car spec)))
                        (nth 3 spec))))
      (when (emacspire-config-problems)
        (insert "\nProblems:\n")
        (dolist (problem (emacspire-config-problems))
          (insert (format "  - %s\n" problem))))
      (special-mode))
    (pop-to-buffer (current-buffer))))

(defun emacspire-config-edit ()
  "Open the configuration file for editing."
  (interactive)
  (find-file emacspire-config-file))

(defvar emacspire-config--restart-watch nil
  "Alist of (KEY . VALUE-AT-STARTUP) for settings that only take effect at startup.")

(defun emacspire-config-watch-for-restart (key)
  "Remember the value of KEY at startup, so a reload can report a change to it.
Some settings choose what is loaded at startup, and a reload cannot apply them.
They are recorded here, and a reload says that a restart is needed."
  (unless (assoc key emacspire-config--restart-watch)
    (push (cons key (emacspire-config-get key nil)) emacspire-config--restart-watch)))

(defun emacspire-config--report-restart ()
  "Tell the user which startup-only settings have changed since startup."
  (dolist (entry emacspire-config--restart-watch)
    (unless (equal (cdr entry) (emacspire-config-get (car entry) nil))
      (message "emacspire: %s changed; restart Emacs to apply it" (car entry)))))

(add-hook 'emacspire-config-reload-hook #'emacspire-config--report-restart)

(provide 'emacspire-config)
;;; emacspire-config.el ends here
