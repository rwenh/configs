# Quality ladder

Every module is graded on three levels. A grade is a checklist, not an opinion. A module earns a level only when every item at that level is true, and has a test or an automatic check where one is possible.

## Cockpit (the floor)

- The module byte-compiles. Modules without packages compile with warnings as errors (`scripts/check.sh`, step 1).
- The module loads lazily unless it must be eager, and says why.
- Every command has a docstring. Every user-visible key is declared through `emacspire-keys-define`, or, for a package's own keymap, in the module that owns the mode.
- No error is silent. A failure reaches the health report, the timeline, or the runtime error list.
- Every setting is read through the typed config accessors.
- No shell command is built by joining user text. Arguments are passed as a list, or quoted with `shell-quote-argument`.

## Opus (the target for most modules)

Everything in Cockpit, plus:

- Every setting is declared in the schema with a type, a default and a description.
- Pure logic is separated from side effects and covered by ERT tests.
- Each external tool the module needs has a health check that says what to install, or the module stays off when the tool is missing.
- Reloading `config.yml` re-applies the module's settings without restarting Emacs.
- The module registers its key labels for which-key.

## Opus Magnum (the target for the kernel and the hot path)

Everything in Opus, plus:

- Each failure mode the module knows about has a test that reproduces it. The org crash and the crash-detection bug both have tests.
- The built-in mechanism is chosen whenever it is as good: project.el, `*-ts-mode`, Eglot, built-in Flyspell. A third-party package must beat the built-in one to earn its place.
- The module starts lazily and the boot stays fast. `scripts/boot-check.sh` boots the whole configuration with its packages, then boots it again and fails if Lisp initialization in the second boot takes longer than the budget of 2
seconds.
- The module's documentation says what it does not do, and what was left out of the previous configuration.

## Status

Grades were recalibrated in phase 1 of the calibration.  An Opus Magnum grade needs a test for every failure mode the module is known to have.  Where that test does not exist yet, the grade is Opus, and the module comes back to Opus Magnum when the test is written.  The one-line calibration record is in the last section.

| Module | Grade | Verified by |
|---|---|---|
| `init.el`, `early-init.el` | Opus Magnum | Automated in `test/emacspire-modes-test.el`, in child processes: degraded with git missing, degraded with a broken straight.el checkout, safe mode, and a clean-folder bootstrap (`scripts/bootstrap-check.sh`). Full boot and the full-warning compile run in the network job. |
| `emacspire/kernel/emacspire-config.el` | Opus | Typed config with a schema; every key has a reader (a test). Per-project `.emacspire.yml` overrides the settings read while editing or saving (tested, including a stored false). A startup setting in a project file is reported, not applied. |
| `emacspire/kernel/emacspire-safety.el` | Opus Magnum | Audit reads live state. `allow-unsigned` is reported as information, not a warning, because straight.el never reads the setting. |
| `emacspire/kernel/emacspire-health.el` | Opus | A failing check is reported, never raised. |
| `emacspire/kernel/emacspire-bootstrap.el` | Opus Magnum | Network test: clone and pin. Clean-directory load and build by hand. The on-demand package list is checked against the tools' sources (`test/emacspire-lock-test.el`), and a failed install is reported, not raised. |
| `emacspire/kernel/emacspire-kernel.el` | Opus Magnum | Error boundary and load-path order tested. |
| `emacspire/kernel/emacspire-recovery.el` | Opus Magnum | A real crash loop is tested: three SIGKILLed starts, a crash count of 3, the restore health check fails, and a healthy start resets the count. Each child is waited on by its own process ID. |
| `emacspire/workflows/emacspire-org.el` | Opus Magnum | A regression test covers the path that crashed the old module. |
| `emacspire/core/emacspire-project.el` | Opus Magnum | Tested on a real git repository. |
| `emacspire/core/emacspire-text.el`, `emacspire-windows.el`, `emacspire-registers.el` | Opus | Pure logic tested. Registers and windows checked in the live boot. |
| `emacspire/editing/emacspire-pairs.el` | Opus | Wrapping tested on a region. |
| `emacspire/editing/emacspire-spelling.el` | Opus | Checker choice, the no-checker path, a missing dictionary, reload of open buffers, and the real hunspell check in the opt-in tier. |
| `emacspire/editing/emacspire-editing.el` | Opus | Booted with undo-tree, smartparens, expand-region, avy, move-text, multiple-cursors and surround. |
| `emacspire/workflows/emacspire-research.el` | Opus | Ripgrep argument list and the TODO pattern tested. Project search and notes share this module, merged from their former files. |
| `emacspire/completion/emacspire-completion.el` | Opus | Booted: Vertico, Orderless, Marginalia, Corfu, Cape, Consult and Embark bound and active. |
| `emacspire/ide/emacspire-lsp.el` | Opus | Eglot is the only client, and the lsp-mode backend was removed. Live in CI (`scripts/language-check.sh`): for Python, TypeScript, C and Go the server attaches. Inlay hints are on by default where Emacs supports them (lsp.inlay-hints). |
| `emacspire/tools/emacspire-git.el` | Opus | Booted with Magit, diff-hl, git-timemachine, git-link and magit-todos. Magit stays unloaded until used. |
| `emacspire/ide/emacspire-format.el` | Opus | The formatter for each language comes from config.yml. Live in CI: the formatter rewrites a real file for Python, TypeScript, C and Go. Format on save was checked interactively for Python and TypeScript; batch Emacs does not run apheleia's after-save step, so CI calls the same formatter explicitly. |
| `emacspire/ui/emacspire-look.el` | Opus | Health segment and glyph tested. Booted. |
| `emacspire/ui/emacspire-look-packages.el` | Opus | Booted: pulsar, beacon, which-key and the Doom modeline with nerd-icons active. |
| `emacspire/ui/emacspire-dashboard.el` | Opus | Footer tested. Booted. |
| `emacspire/ui/emacspire-workspace.el` | Opus | Defaults tested. A failed restore sets the state file aside and falls back to the defaults. A missing state setting is tested too. Restoring real window layouts needs a graphical session, so it stays Opus. |
| `emacspire/ui/emacspire-font.el`, `emacspire-theme.el` | Opus | Logic tested. Theme applied in the live boot. Font appearance needs a graphical session. |
| `emacspire/keys/emacspire-keys.el` | Opus Magnum | Registry, conflicts, generated docs, map bindings and LSP table agreement tested. All declared keys bound in a live boot. |
| `emacspire/core/emacspire-lang-core.el` | Opus | The table's queries and command builders, which tools use. Expansion, the missing-tool check and the mode lookup are tested directly. The layer rule is checked by `test/emacspire-architecture-test.el`. |
| `emacspire/languages/emacspire-lang-registry.el` | Opus Magnum | Each known failure has a test: installing at declaration (now first use only), a missing grammar looking ready, remap rules, and a mode not switched on in an already-open buffer (a fresh-process test). Routing by declaration is tested too: pattern and marker routing, one owner per pattern, remote files routed by name, and a routing error never blocks find-file. |
| `emacspire/core/emacspire-defaults.el` | Opus | Safe mode keeps save-place and trim-on-save (fresh-process test). The final-newline rule is set as a default, so new buffers get it (tested). Electric pairs follow editing.smartparens (reload tests). |
| `emacspire/core/emacspire-files.el` | Opus | Backups, auto-save and recent files are inside `var/` (tested). The file and buffer commands are bound under `C-c F`, which the spot check verifies. |
| `emacspire/ide/emacspire-treesit.el` | Opus | Grammar readiness and remap rules tested: remap pairs follow grammar availability. |
| `emacspire/ide/emacspire-docs.el` | Cockpit | Verified by hand in a live session: `helpful-callable` opens a help buffer, and the C-h keys are bound when the package is installed. No test yet, so it stays Cockpit. |
| `emacspire/keys/emacspire-palette.el` | Opus | Entries are read from the registry and tested. A test chooses an entry and checks that exactly that command runs. Booted: 99 commands listed, and `C-c j` opens the palette. |
| `emacspire/inspect/emacspire-doctor.el` | Opus | Every problem carries a fix: a command (RET runs it) or an install line (RET copies it; never run). Tests cover: a fix for every non-ok check, copy and command fixes, a missing tool as a copyable warning, the report's shape. Verified live: 31 checks on this machine, each warning with its fix. |
| `emacspire/languages/emacspire-*.el` (13 language files) | Opus | Each loads and compiles. Five of them (Python, C, Rust, Go, Markdown) were opened in a real boot. The rest are data, checked by the index test; their packages were not all installed here. |
| `emacspire/tools/emacspire-repl.el`, `emacspire-test-runner.el` | Opus | Starter selection and command expansion tested. Test commands refuse cleanly when a language has none. Autoloaded from the key registry, so they load on first use. |
| `emacspire/ide/emacspire-debug.el` | Cockpit | The debug adapter starts and answers the Debug Adapter Protocol (debugpy 1.8.23). The dap-mode session through dap-python stays pending here, so no breakpoint stop, step or variable inspection was reached. A failure, recorded in docs/VERIFICATION.md. `dap-python` now sets its debugger to debugpy (`emacspire-python.el`; dap-mode defaults to ptvsd), which a live session has not yet checked. |
| `emacspire/tools/emacspire-database.el` | Opus | Verified against a real SQLite file: a configured connection starts a session, and a query returns its result (`select x + 1` gives 42). Fixed in this pass: the REPL looked for a fixed buffer name that sql.el does not use, and it reconnected on every call. Tests cover reuse of a running session and the buffer sql.el creates. |
| `emacspire/tools/emacspire-devops.el` | Cockpit | Terraform is not verified: the official release host is not reachable from the build environment, and the binary is not in the system archive. Plan, apply and cleanup are tested with stand-ins only. See docs/VERIFICATION.md. |
| `emacspire/tools/emacspire-rest.el` | Opus | Tested in `test/emacspire-rest-test.el`: the scratch buffer is written once, keeps what the user wrote, and a missing restclient is a clear user error. Also verified against a local test endpoint: restclient sent a GET and received 200 OK with the expected body. Autoloaded, so the command exists before the module loads. |
| `emacspire/tools/emacspire-terminal.el` | Cockpit | eshell and vterm run commands. vterm's first use checks its build requirements with install lines, builds the module once, and survives a daemon restart; verified from a fresh export, and tested for the requirement messages and the skipped build. No CI check covers vterm yet, so it stays Cockpit. See docs/VERIFICATION.md. |
| `emacspire/keys/emacspire-menus.el` | Opus | Compile-checked with full warnings against the installed packages. The keys that open the menus are bound in the live boot. The menus were not opened interactively. |
| `emacspire/inspect/emacspire-spot-check.el` | Opus Magnum | Tested for both outcomes: a key bound correctly is ok, and a key taken by another command fails. Booted: 135 declared keys checked, all agree. A deliberate takeover was caught in the live session. |
| `emacspire/inspect/emacspire-diagnose.el` | Opus | Redaction, the section list and saving tested. Report read in the live session. |
| `emacspire/inspect/emacspire-telemetry.el`, `emacspire/kernel/emacspire-telemetry-record.el` | Opus | Write, read back, rotate, summarise, and the off switch tested. Booted: a start is recorded, and the log holds labels only. |
| `test/` | Opus Magnum | The full suite runs in `scripts/check.sh`, which prints its count. The clone test needs the network and runs in CI, with the boot check. The real-tool tests run only when `EMACSPIRE_REAL_TOOL_TESTS` is set. The layer rules are checked by `test/emacspire-architecture-test.el`. |
| `emacspire/ide/emacspire-environment.el` | Cockpit | envrc is loaded when project.direnv is on, with a reload handler (tested through the rules). Not exercised with a real .envrc: that needs the direnv program. |
| `emacspire/workflows/emacspire-writing.el` | Opus | Toggle wraps at writing.width and restores the buffer's settings; the count reports words and characters. Both tested. Spell checking (flyspell) is not tested here. |

Every module of the previous configuration is mapped in [MIGRATION.md](MIGRATION.md), with its status and target grade.

## What the real-package boots found, and fixed

Phase 3 was checked by opening real files in a boot with straight.el installing the actual packages. That found errors the unit tests did not:

- **Languages installed their packages when declared.** A file that declared several languages installed all of them. Installation now waits for the first open of that language.
- **A language's mode was never enabled in a buffer that was already open in that mode.** Its helpers are now enabled explicitly after loading.
- **Tree-sitter modes were chosen with no grammar installed.** The grammar check misread the result of `treesit-language-available-p` when given its quiet flag, so a missing grammar looked installed. A test now covers a missing grammar.
- **A failed workspace restore also broke the fallback to the defaults.** The state that would not load is now set aside, and perspective restarts before the defaults are created.
- **Failures were recorded but not shown.** The health report now counts runtime errors.

## Phase 4: the diagnostics layer

- **Boot budget.** The second of two boots must finish Lisp initialization in under 2 seconds, measured
from the kernel's load to the startup summary. In this sandbox a measured boot
took 0.43 seconds.
- **Off the boot path.** Diagnostic commands load on first use through `autoload` declarations in the key file. A test boot confirmed none of the diagnostic modules are loaded at startup. The one exception is the boot-log recorder, which must run at startup, so it lives in the kernel as a small file.
- **Verified in a live session.** The spot check found 135 of 135 keys agreeing with their commands. A deliberate takeover of `C-c i x` was caught and reported as the key being bound to `ignore`.

## Calibration record

- **Phase 1 (claims true).** Nine declared settings had no reader: implemented `advanced.custom-load-path`, `project.enable`, `project.search-paths` and `project.ignored-directories` (through `C-c p o`); removed `project.indexing`, `completion.backend`, `analytics.long-line-length`, `advanced.experimental` and `lang-settings`.  A test now fails when a declared setting has no reader.  Nine Opus Magnum grades were lowered to Opus, because their failure modes are not yet tested.

### Phase 5: the audit

- **Gate.** `docs/KEYS.md` was stale by one wrapped row, so the docs test and check.sh step 4 failed. Regenerated; the gate is green.
- **Spelling.** Reload updates buffers that are already open, not only new ones. The checker-choice test checks the preference it is named for, and the no-checker path is tested. The hunspell parser reads only its dictionary section. The unset-LANG regression runs against a real hunspell in the opt-in tier.
- **Layers.** The read side of the language registry moved to `util/emacspire-lang-core.el`, so tools no longer depend on `lang/`. `test/emacspire-architecture-test.el` checks every require against the layer table, and kernel and util declare no package.
- **Corrections.** `allow-unsigned` is information. REST has a test (`test/emacspire-rest-test.el`), so it is Opus. The count is 284 tests, and there are 13 language files plus the registry. Test-runner stays Opus, because the expansion it uses is tested through `emacspire-lang-expand`.

### Phase 2 of the calibration

- Full-warning compile against the installed packages (`scripts/compile-check.sh`, network job). It replaced the reduced check for package modules as the place where package-dependent mistakes are caught. Four files were flagged. Three were real: dashboard used an obsolete footer setting, and its footer text was never connected; LSP variables were assigned without a declaration; hydra's generated per-key docstrings were too wide for the check, so hydra was replaced by the built-in transient menus, which generate nothing per key. The fourth, the magit display function, was a compile-time artifact: the function exists in the installed magit (checked by loading it), and the reference is now a quoted symbol.
- Start modes and crash recovery run in real child processes (`test/emacspire-modes-test.el`). Each child is explicit about safe mode, so a test cannot reach the network by accident.
- Workspace: a missing state-file setting no longer stops the start; it falls through to the defaults.
- Clean-folder bootstrap in the network job (`scripts/bootstrap-check.sh`).

- **Pass 3 (verification).** Gate green on Emacs 29.3, 29.4 and 30.1. Install boot and full-warning compile run with git URL rewrites for the two blocked packages (environment only, no recipe change). Hands-on checks of the LSP, formatter, documentation, palette and SQL rows. The SQL REPL bug and the palette test were added in this pass. Still unverified: the debug adapter, devops apply with a real Terraform, terminal (vterm), and the REST scratch buffer.
- **Pass 3 (features).** Doctor with fixes (`C-c i D`), the `bin/emacspire` command line, a package boot and a full-warning compile in CI, and a lock job that fails when the committed lock differs from the installed packages. The SQL REPL bug was found and fixed in this pass.
- **Pass 4 (calibration).** Live language checks in CI for Python, TypeScript, C and Go; the Go check needs a longer attach on a slow machine, which is why the attach wait is 120 seconds. Writing mode and its tests. Decisions for evil, AI, forge, offline docs, ligatures and breadcrumbs are recorded in `docs/DECISIONS.md`.

- **Verification pass.** Debug, Terraform, terminal and REST were run; results and blockers are in `docs/VERIFICATION.md`. The CI lock artifact could not be fetched from here.
