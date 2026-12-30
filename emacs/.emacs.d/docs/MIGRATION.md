# Migration from the previous configuration (v3.5)

Paths in the `lisp/` columns are the layout of the previous configuration. The current layout is `emacspire/`, with one folder per area (see ARCHITECTURE.md). Rows marked as merged point to the file that now holds the code.

Every file of the previous configuration appears below, with where it goes, its status, its target grade, and the decision that governs it. Status values: **Shipped** (in this tree, tested, and booted with its packages), Every batch is now shipped. A file is never deleted without a row here saying why.

## Top level

| Previous file | New home | Status | Target | What changes |
|---|---|---|---|---|
| `init.el` | `init.el` | Shipped | Opus Magnum | Four ordered steps. Packages lazy by default. Degraded and safe modes. |
| `early-init.el` | `early-init.el` | Shipped | Opus Magnum | Safe-mode flag. Native-compilation cache under `var/`. `num-processors` replaces the `nproc` shell-out. Background colour is opt-in. |
| `config.yml` | `config.yml` | Shipped | Opus Magnum | Schema-typed. Environments matched by whole words. Problems reported, never silent. |

## Core (`core/`, 11 files)

| Previous file | New home | Status | Target | What changes |
|---|---|---|---|---|
| `emacs-ide-config.el` | `lisp/kernel/emacspire-config.el` | Shipped | Opus Magnum | Typed schema. Symbols only for enumerated values. Line-numbered errors. Environment detection by whole words. |
| `emacs-ide-health.el` | `lisp/kernel/emacspire-health.el` | Shipped | Opus Magnum | Each module registers its own checks. A failing check is reported, not raised. |
| `emacs-ide-security.el` | `lisp/kernel/emacspire-safety.el` | Shipped | Opus
Magnum | Policy applied, then the audit reads live state. `allow-unsigned` is
information, not a warning. |
| `emacs-ide-package.el` | `lisp/kernel/emacspire-kernel.el` | Shipped | Opus | Load times recorded by the loader. Shown by `C-c i t`. |
| `emacs-ide-recovery.el` | `lisp/kernel/emacspire-recovery.el` | Shipped | Opus Magnum | Crash counter and a last-known-good config. Restore is one command, and the health check reports crash loops. |
| `emacs-ide-diagnose.el` | `lisp/diagnostics/emacspire-diagnose.el` | Shipped | Opus | One report: environment, start timeline, health, security, keys, languages, memory, problems and runtime errors. The home folder is shown as `~`, so a saved report can go into a bug report. The garbage-collection threshold is shown, not asserted. |
| `emacs-ide-profiler.el` | merged into `emacspire/inspect/emacspire-diagnose.el` | Shipped | Cockpit | A thin layer over the built-in profiler: `C-c i p` starts it, and the same key stops it and shows the report. The old startup-profiling command is not carried over: the timeline (`C-c i t`) already shows where startup time goes. |
| `emacs-ide-spot-check.el` | `lisp/diagnostics/emacspire-spot-check.el` | Shipped | Opus | Generated from the key registry. Every declared key must be bound to its command, so a package that takes a key over is found. Also checks the modules, the load path, the config, and that `docs/KEYS.md` is current. |
| `emacs-ide-telemetry.el` | `lisp/kernel/emacspire-telemetry-record.el` (recorder) and `lisp/diagnostics/emacspire-telemetry.el` (viewer) | Shipped | Opus | Local only. One line per start: time, version, duration, mode, and the names of failures. Messages are never recorded, because they can hold paths. The recorder is in the kernel, because it must run at startup; this is the one exception to diagnostics staying off the boot path. The old usage tracking (which commands you ran) is not carried over. |
| `emacs-ide-analytics.el` | `lisp/tools/emacspire-analytics.el` | Removed | n/a | Runs tokei or cloc with an argument list, never a shell string. A built-in counter works where neither is installed. Adds commits per author over the last 30 days. |
| `emacs-ide-test.el` | `test/` | Shipped | Opus Magnum | Replaced by ERT suites that run in CI, not at boot. |

## Library (`lib/`, 6 files)

| Previous file | New home | Status | Target | What changes |
|---|---|---|---|---|
| `ide-common.el` | `lisp/util/emacspire-project.el` (root) and the helpers in `emacspire-text.el`, `emacspire-windows.el`, `emacspire-registers.el` | Shipped | Opus | The project root has one definition. The scattered `ignore-errors` calls are gone from the migrated code. |
| `ide-simple.el` | `lisp/util/emacspire-text.el` | Shipped | Opus | Same commands, each with a docstring. Date and file-name helpers are tested. |
| `ide-window.el` | `lisp/util/emacspire-windows.el` | Shipped | Cockpit | Built-in commands are used where Emacs has them. The split threshold comes from config. |
| `ide-register.el` | `lisp/util/emacspire-registers.el` | Shipped | Cockpit | Register names come from the config section. A name clash is reported, not resolved silently. |
| `ide-search.el` | `lisp/tools/emacspire-search.el` | Shipped | Opus | Uses consult-ripgrep when present. The ripgrep fallback quotes its one shell argument. |
| `ide-pair.el` | `lisp/editing/emacspire-pairs.el` | Shipped | Opus | Same wrapping rules. Markdown and Org bindings live in their own mode maps. |

## Modules (`modules/`, 28 files)

| Previous file | New home | Status | Target | What changes |
|---|---|---|---|---|
| `keybindings.el` | `lisp/keys/emacspire-keys.el` | Shipped | Opus Magnum | Every declared key is recorded and documented, whether or not its command is loaded. Conflicts are detected. The `C-c C-t` test binding that shadowed `org-todo` is gone. |
| `tools-org.el` | `lisp/tools/emacspire-org.el` | Shipped | Opus Magnum | The crash on work and home machines is fixed and covered by a regression test. Paths typed. Lazy until Org loads. |
| `ui-theme.el` | `lisp/ui/emacspire-theme.el` | Shipped | Opus Magnum | Environment override through one accessor. Clock switching is pure logic and tested. Reload-aware. |
| `ui-core.el` | `lisp/ui/emacspire-font.el`, `emacspire-look.el`, `emacspire-look-packages.el` | Shipped | Opus | Each visual feature is switched by a `features.*` key, and reload applies the change. ef-themes still loads at startup, because the theme must be applied. nerd-icons loads only with the Doom modeline. |
| `ui-modeline.el` | `lisp/ui/emacspire-look.el` (health segment), `lisp/ui/emacspire-look-packages.el` (Doom) | Shipped | Opus | The health segment is cached for a minute. Doom has its own segments, so the health segment shows in the simple mode line only. |
| `ui-dashboard.el` | `lisp/ui/emacspire-dashboard.el` | Shipped | Opus | The footer reads the public health summary, not internal variables. |
| `ui-workspace.el` | `lisp/ui/emacspire-workspace.el` | Shipped | Opus | The state path comes from config. A failed restore falls back to the defaults, and the failure is recorded. Prefix is C-c w (was C-c W). |
| `completion-core.el` | `lisp/completion/emacspire-completion.el` | Shipped | Opus Magnum | Same stack. Vertico and Corfu start at once, because the minibuffer and the popup need them. Consult, Embark and Cape load on first use. Fuzzy matching follows the config. |
| `completion-snippets.el` | `lisp/completion/emacspire-snippets.el` and `templates/tempel.eld` | Shipped | Opus | tempel replaces yasnippet, so templates are plain text in git. The starter set is small; the rest is yours to add. |
| `editing-core.el` | `lisp/editing/emacspire-editing.el` | Shipped | Opus | Electric pairing is used only when smartparens is off, so the two never fight. undo-tree and smartparens start with their buffers. |
| `tools-spelling.el` | `lisp/editing/emacspire-spelling.el` | Shipped | Opus | Flyspell starts only when a checker is installed. The dictionary comes from config. flyspell-correct is not carried over; Flyspell's built-in correction stays. |
| `tools-lsp.el` | `lisp/tools/emacspire-lsp.el` | Shipped | Opus Magnum | Eglot is the only client: lsp-mode was removed, and the C-c e keys call Eglot. A server starts only for a buffer below the size threshold. Consult-lsp and lsp-treemacs are not carried over. |
| `tools-git.el` | `lisp/tools/emacspire-git.el` | Shipped | Opus Magnum | Magit loads on demand, through its commands. The gutter follows git.gutter. Forge is not carried over: it is heavy and was rarely used. |
| `tools-format.el` | `lisp/tools/emacspire-format.el` | Shipped | Opus | One table maps languages to formatters, read from the `formatting` section. Formatters run asynchronously. |
| `apheleia-langs-patch.el` | merged into `lisp/tools/emacspire-format.el` | Shipped | Opus | The second and third sources of formatter choices are gone. |
| `tools-project.el` | `project.el`, built in; no module | Shipped (merged) | Opus | Projectile is not loaded. project.el covers the same workflow, under its own `C-c p` prefix. Consult-projectile keys are not carried over. |
| `tools-project-detect.el` | `lisp/lang/emacspire-lazy.el` | Shipped | Opus Magnum | Languages load on the first open of a file of their kind, or when a project marker is found. Nothing runs on a timer, so there is no idle loading. |
| `core-dev.el` | `lisp/lang/emacspire-lang-registry.el` | Shipped | Opus Magnum | One declaration per language. Packages install when the language is first opened, not when it is declared. Language servers register with Eglot. The `languages.*` settings are read here. |
| `tools-repl.el` | `lisp/tools/emacspire-repl.el` | Shipped | Opus | One command starts or shows the REPL of the current language, in a side window set by config. The REPL comes from the language declaration. |
| `tools-test.el` | `lisp/tools/emacspire-test-runner.el` | Shipped | Opus | Merged with the registry below. |
| `tools-test-runner-registry.el` | merged into `lisp/tools/emacspire-test-runner.el` | Shipped | Opus | Registry kept; one module instead of two. |
| `debug-core.el` | `lisp/tools/emacspire-debug.el` | Shipped | Cockpit | dap-mode installs the first time a debug command runs. `debug.enable` switches the feature off. |
| `tools-hydra.el` | `lisp/keys/emacspire-menus.el` | Shipped | Opus | Three menus on transient, which Emacs 29 includes: windows (`C-c h w`), text size (`C-c h s`) and inspection (`C-c h i`). No package, so nothing installs at startup. Replaces hydra, whose generated per-key docstrings broke the full-warning compile. |
| `tools-notes.el` | `lisp/tools/emacspire-notes.el` | Shipped | Opus | org-roam installs on the first note command. Notes live in a roam folder inside the active Org root. The sqlite3 check is in health. |
| `tools-rest.el` | `lisp/tools/emacspire-rest.el` | Shipped | Cockpit | A scratch buffer in restclient-mode. restclient installs the first time it opens. |
| `tools-database.el` | `lisp/tools/emacspire-database.el` | Shipped | Opus | Connections are read from config. Passwords come from auth-sources, never from `config.yml`. |
| `tools-devops.el` | `lisp/tools/emacspire-devops.el` | Shipped | Opus | `docker prune` and `terraform apply` ask first. Docker and Kubernetes install on first use. |
| `tools-terminal.el` | `lisp/tools/emacspire-terminal.el` | Shipped | Opus | vterm installs on first use, since it builds a native module. eshell is built in. The new module handles no errors silently. |

## Languages (`modules/langs/`, 17 files plus one duplicate)

Each language file moves to `lisp/lang/emacspire-<name>.el`, and is shipped. A language file only declares what is particular to its language: modes, grammar, packages, language server, run command, REPL, tests and debugger. The registry does the rest, and the language loads only when a file of its kind opens (see `emacspire-lazy.el`). Two languages are not carried over: V (`v-mode`), which the old file installed without any real use, and the old `lang-settings` values, which no language used.

| Previous file | New home |
|---|---|
| `lang-c.el` | `lisp/lang/emacspire-c.el` |
| `lang-csharp.el` | `lisp/lang/emacspire-csharp.el` |
| `lang-dart.el` | `lisp/lang/emacspire-dart.el` |
| `lang-data.el` (R, Julia) | `lisp/lang/emacspire-data.el` |
| `lang-functional.el` | `lisp/lang/emacspire-functional.el` |
| `lang-go.el` | `lisp/lang/emacspire-go.el` |
| `lang-jvm.el` | `lisp/lang/emacspire-jvm.el` |
| `lang-lua.el` | `lisp/lang/emacspire-lua.el` |
| `lang-php.el` | `lisp/lang/emacspire-php.el` |
| `lang-prose.el` | `lisp/lang/emacspire-prose.el` |
| `lang-python.el` | `lisp/lang/emacspire-python.el` (Opus Magnum) |
| `lang-ruby.el` | `lisp/lang/emacspire-ruby.el` |
| `lang-rust.el` | `lisp/lang/emacspire-rust.el` |
| `lang-shell.el` | `lisp/lang/emacspire-shell.el` |
| `lang-sql.el` | `lisp/lang/emacspire-sql.el` |
| `lang-systems.el` | `lisp/lang/emacspire-systems.el` |
| `lang-web.el` | `lisp/lang/emacspire-web.el` (Opus Magnum) |
| `langs/tools-org.el` | **deleted.** It was a stale copy of `modules/tools-org.el`, differing only by a missing `:straight nil`. The shipped version is `lisp/tools/emacspire-org.el`. |

## Configuration keys that changed

| Previous key | Now | Note |
|---|---|---|
| `environments` | unchanged, plus `environments.<name>.match` | Environments match whole words in the host name. |
| (none) | `environment` | `auto`, or a fixed name. `EMACSPIRE_ENV` overrides it. |
| `general.theme` in an environment | `environments.<name>.theme` | Read through `emacspire-config-env-get`. |
| `security.package-signatures: allow-unsigned` | still accepted; reported as information | The default is now `require`. |
| `performance.gc-threshold` | `performance.gc-threshold-mb` in `config.yml`
(megabytes) | Was an Elisp `defcustom` in `custom.el`; reloads without a
restart. |
| `performance.large-file-threshold` | removed | Use `lsp.large-file-threshold`. The two values had disagreed (100 KB and 10 MB). |
| `performance.startup-time-target` | removed | The timeline shows the real figure. |
| `theme.dark`, `theme.light` | new | Used by clock switching and `C-c i m`. |
| `org.directory`, `org.agenda-files` | new | General defaults; environments override them. |
| `analytics.long-line-length` | removed | `search.long-line-length` already sets the long-line limit. |
| `advanced.custom-load-path` | implemented | Folders listed here are added to `load-path` at startup. |
| `advanced.experimental` | removed | There are no experiments to switch. |
| `lang-settings` | removed | No language here reads it. |
| `completion.backend` | removed | Corfu is the only front end. |
| `project.indexing` | removed | project.el decides how files are listed. |
| `project.enable` | implemented | Off: emacspire's own project awareness is off. |
| `project.search-paths`, `project.ignored-directories` | implemented | Used by `C-c p o` to list git repositories. |

| `completion.backend: company` | removed; Corfu is the only front end |
| `formatting.show-errors: none` | removed; `errors` or `all` |
| `editing.meow` | removed; Meow was declared but never used |
| (none) | `completion.snippets` (`lsp.backend` was removed: Eglot is the only client) |
| (none) | `editing.smartparens`, `editing.trim-on-save`, `git.blame` |
| (none) | `windows.split-width-threshold`, `search.long-line-length` |
| (none) | `spelling.enable`, `spelling.language` |
| (none) | `recovery.max-crashes`, `recovery.keep-last-good` |

Keys for modules that are not in this release are reported as unknown. The message says so, and it points to this document. Nothing is silently ignored.

## Defects fixed, and how

| Defect in v3.5 | Fix |
|---|---|
| Org stack dies on work and home machines (symbol where a path was expected) | Paths are typed at the config boundary. A regression test covers the path that failed. |
| Settings became symbols by accident | Only enumerated settings become symbols. Everything else is a string. |
| Bad config lines silently dropped | Line-numbered problems, shown by `C-c i c` and by the health report. |
| `network-laptop` selected the work environment | Whole-word matching. Tested with `network`, `framework` and `homelab`. |
| Security audit reported "signatures checked" for `allow-unsigned` | The audit
reads live state and reports it as information. Tested. |
| Auto-save disabled, with no code restoring it | Restored in `init.el`. |
| `C-c C-t` bound globally, shadowing `org-todo` in Org buffers | Not carried into the registry. The test runner is bound only in language buffers, as `C-c x t`. |
| straight.el bootstrap evaluated an unpinned script from the network | Clone at a pinned commit, verify it, then load. |
| Config version numbers disagreed in four places | One `emacspire-version`. |
| Magit and the test suites loaded on every start | Lazy by default, and test code never loads at runtime. Magit loads on demand, through its commands. |
| GC threshold of 16 MB, too low for LSP | 100 MB after startup, with idle collection. |
| Key map could drift from the documentation | `docs/KEYS.md` is generated, and the gate fails when it is stale. |
| Diagnostics asserted one exact GC value | The report shows the value and never asserts it. |
| Theme colours hard-coded in `early-init.el` | Opt-in through `emacspire-startup-background`. |
| `nproc` shelled out at every start | `num-processors`. |
| Flyspell errored in every text buffer when no spell checker was installed | Flyspell starts only with a checker present. Health names what to install. |
| Crash detection could never fire (`signal-process` reports a dead PID with -1, not an error) | The return value is checked. A test covers it. |
| A failed workspace restore aborted the whole workspace module | Restore is guarded, and a failure falls back to the defaults and is recorded. |
| The key reference changed with the boot mode, so it was never a fixed document | Every declared key is recorded. Only the binding waits for its command. The reference is generated and checked by the gate. |
| `C-c W` workspace prefix, `C-c S s` spelling, `C-c y e` snippets | Now `C-c w`, `C-c s s`, and `M-+` (tempel). The old keys are not kept, to avoid two sets of bindings. |
| Each of the 17 language files (about 5,500 lines) re-implemented its own run, REPL, test and formatter commands | Each language is a short declaration. The run, REPL, test and debug commands are shared. |
| Tree-sitter support depended on a package (`treesit-auto`) | Emacs 29 ships the tree-sitter modes. A mode is used only when its grammar is installed; health names the grammars that are missing. |

## Hierarchy migration (December 2026)

The modules moved from `lisp/<layer>/` to `emacspire/<layer>/`, with these changes. The old paths in the tables above are kept as history.

| Before | After | Note |
|---|---|---|
| `lisp/util/` | `emacspire/core/` | project, text, windows, registers, language table |
| `lisp/util/emacspire-text.el` (file and buffer commands) | `emacspire/core/emacspire-files.el` | renamed `emacspire-files-*`; recentf and backups move here too |
| `lisp/editing/emacspire-editing.el` (defaults) | `emacspire/core/emacspire-defaults.el` | built-in, so safe mode keeps the defaults |
| `lisp/editing/emacspire-editing.el` (packages) | `emacspire/editing/emacspire-editing.el` | packages only |
| `lisp/tools/emacspire-lsp.el`, `emacspire-format.el`, `emacspire-debug.el` | `emacspire/ide/` | `emacspire-treesit.el` is new, split from the registry |
| `lisp/tools/emacspire-org.el` | `emacspire/workflows/emacspire-org.el` | |
| `lisp/tools/emacspire-search.el` and `emacspire-notes.el` | `emacspire/workflows/emacspire-research.el` | merged |
| `lisp/completion/emacspire-snippets.el` | merged into `emacspire/completion/emacspire-completion.el` | |
| `lisp/diagnostics/` | `emacspire/inspect/` | the profiler is merged into `emacspire-diagnose.el` |
| `lisp/tools/emacspire-analytics.el` | removed | a local reimplementation of line counters and git shortlog |
| `lisp/lang/emacspire-lazy.el` and `emacspire-lazy-index` | removed | routing is `:files` and `:markers` in each declaration |
| `lisp/lang/` (18 files) | `emacspire/languages/` (13 files plus the registry) | ruby, lua, php, shell into `scripting`; csharp, dart into `apps`; sql into `data`; terraform renamed `infra` |
| `emacspire-lsp` `lsp.backend` | Eglot only | `lsp.backend`, `lsp.inlay-hints`, `lsp.file-watch-threshold` and `lsp.diagnostics-provider` are removed; `lsp.idle-delay` now sets Eglot's change delay |
| `performance.native-comp-jobs: 4` | `0`, meaning automatic | half the CPUs, at most four |
| `analytics.*` settings | removed | |
| (none) | `emacspire/ide/emacspire-docs.el`, `emacspire/keys/emacspire-palette.el` | helpful, and a command palette built from the key registry |

Moves that did not change behaviour were made with `git mv`, so their history is kept.

## Second pass (December 2026)

- Four tools now load on first use, through the key registry: the REPL, the test runner, debug and database. Each has no work at load time. `devops` stays on the boot path, because its exit hook removes an unapplied Terraform plan and must run in every session. `org`, `research`, `terminal` and `git` also stay, for the reasons in the architecture guide.
- The REST scratch buffer loads on first use too, as before.
- `local/init.el` is loaded last, guarded, and is git-ignored.
- The side-window helper planned in the first pass was dropped. Only the REPL places a side window, so there was nothing to share.
- The test suites are reorganised by subject. `batch2` and `audit` are gone: their tests moved to the suite for their subject, the GC tests joined the kernel suite, and the terraform tests joined the language suite. `calibration` is now `config-readers`, because it checks that each setting has a reader. The total is unchanged.

## Third pass (December 2026)

- **Doctor.** `inspect/emacspire-doctor.el` adds checks for outside tools, language servers, tree-sitter grammars, key conflicts and crashes to the health report. Every problem has a fix: a command to run, or an install line to copy. Install lines are never run.
- **Command line.** `bin/emacspire` with `sync`, `doctor`, `check`, `lock`, `thaw` and `upgrade`.
- **CI.** The workflow now runs the package boot and the full-warning compile, and a lock job that fails when the committed `emacspire.lock.el` differs from the installed packages. The workflow must sit at the repository root's `.github/workflows/`, with `emacs/.emacs.d` as its working directory; it was previously inside the configuration folder, where GitHub never reads it.
- **Fixed.** The SQL REPL looked for a fixed buffer name that sql.el does not use, and it reconnected on every call.

## Fourth pass (December 2026)

- **Language check, live.** `scripts/language-check.sh` starts the Python, TypeScript, C and Go servers, checks that they attach, runs the formatter, and saves. CI installs the servers and runs it. Rust and Java are skipped: no server is in the CI image.
- **Found and fixed on the way.** The doctor's TypeScript install line installed TypeScript 7, which has no `tsserver.js`; it now pins `typescript@5`. The tree-sitter question blocks a non-interactive session, so it is asked only when a language file opens with its grammar missing.
- **Writing mode.** `C-c W w` wraps at `writing.width` and restores the buffer's settings; `C-c W c` counts words and characters.
- **Decisions.** `docs/DECISIONS.md` records what was built, what is open (evil, AI, offline docs, ligatures, breadcrumbs), and what was deliberately not added (forge, optional apps).
- **Quality.** The rows for the language server, the formatter and the config are recalibrated against the live checks and the tests.

## Fifth pass (December 2026): the decisions applied

- **Decided by you:** evil mode, the AI assistant and ligatures are not built. Breadcrumbs and offline documentation are built.
- **Breadcrumbs.** The breadcrumb package shows the path to the symbol at point in the header line (`ui.breadcrumbs`). Verified on a Python file: the header reads the class and the method.
- **Offline documentation.** dash-docs searches the docsets named in `docs.docsets` (`C-c H s`); `C-c H i` installs one, which needs the network once. The docset host is not reachable from the build environment, so the download itself is unverified here.
