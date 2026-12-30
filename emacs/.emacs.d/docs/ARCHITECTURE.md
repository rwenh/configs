# Architecture

## Directory structure

```
~/.emacs.d/
├── early-init.el          startup tuning. No packages. Runs before the first frame.
├── init.el                the boot sequence. The only place module order is decided.
├── config.yml             the one file users edit. Validated against the schema.
├── local/init.el          optional, git-ignored personal Elisp, loaded last
├── emacspire/
│   ├── kernel/            the spine: loader, config, security, recovery, health, bootstrap, boot log
│   ├── core/              built-in helpers and defaults: project root, text, files, windows,
│   │                      registers, the language table, the formatter table, the editing defaults
│   ├── ui/                look and feel: font, theme, modeline, dashboard, workspace
│   ├── editing/           editing packages (undo-tree, smartparens, avy and the rest), pairs, spelling
│   ├── completion/        minibuffer and in-buffer completion, snippets (tempel)
│   ├── ide/               language intelligence: Eglot, tree-sitter, formatting, debugging, documentation, per-project environments (direnv)
│   ├── tools/             Git, terminal, REPL, tests, databases, DevOps, REST (the last four load on first use)
│   ├── workflows/         Org, research (project search and notes), writing (wrapped prose, word count)
│   ├── languages/         one declaration per language family, loaded at startup; packages on first open
│   ├── keys/              the key registry, the command palette, the menus; loaded last
│   └── inspect/           self-inspection: doctor (every check, with a fix), report, spot checks, profiler, boot log. Never on the boot path.
├── bin/emacspire          the command line: sync, doctor, check, lock, thaw, upgrade
├── templates/             tempel templates (tempel.eld)
├── test/                  ERT suites. Never loaded at runtime.
├── scripts/check.sh       the one gate for local work and CI
├── scripts/language-check.sh  live language servers and formatters (Python, TypeScript, C, Go)
├── docs/                  this directory
├── .github/workflows/     CI
├── emacspire.lock.el      record of package commits (not yet committed)
└── .gitignore             excludes var/, straight/, eln-cache/, *.elc, *.eln
```

Two directories are runtime state and are never committed: `var/` (backups, auto-save files, `custom.el`, native-compilation cache) and `straight/` (installed packages).

The names say when code runs and what it may touch. A module that needs no package loads in every mode, and a module that needs one is grouped as a package module in `init.el`. A file is either built-in or package-backed, never both.

| Directory | Loads when | May depend on | Must not depend on |
|---|---|---|---|
| `kernel/` | first, always | Emacs only | any other emacspire module, any package |
| `core/` | after the kernel, in every mode | kernel, Emacs | ui, editing, completion, ide, tools, workflows, languages, keys, inspect |
| `ui/` | at startup | kernel, core | editing, ide, tools, workflows, languages, keys |
| `editing/`, `completion/` | at startup or first use | kernel, core, ui | ide, tools, workflows, languages |
| `ide/` | first use of its command or language | kernel, core, ui, editing, completion | tools, workflows, languages |
| `tools/` | first use of its command | kernel, core, ui, editing, completion, ide | workflows, languages |
| `workflows/` | first use of its command | kernel, core, ui, editing, completion, tools | languages |
| `languages/` | at startup, as declarations; packages on first open | kernel, core, ide, tools | other language files, workflows |
| `keys/` | last | every layer; it only names commands | nothing |
| `inspect/` | on demand only | everything | the boot path |

## Boot sequence

`early-init.el` runs first. It sets the safe-mode flag, defers the garbage collector and file-name handlers, and sets frame defaults. It does not touch packages.

`init.el` then runs in five steps:

1. **Kernel.** Load `emacspire-config`, read `config.yml`, apply the security policy, start crash recovery, and register the health checks.
2. **Bootstrap.** Make straight.el available at the pinned commit. Skipped in safe mode. If git is missing, or the checkout does not match the pin, emacspire enters degraded mode.
3. **Built-in modules.** These need nothing beyond Emacs, so they load in every mode, safe mode included.
4. **Package modules.** These load only when packages are ready. In degraded and safe mode they are skipped, and the key reference marks the commands as not loaded.
5. **Keys.** The registry loads last. Each key is recorded, and bound when its command exists.

Every module loads through `emacspire-require`, so one failure cannot stop the others.

When startup finishes, the garbage-collection threshold rises to 100 MB, an idle collection is scheduled, and a one-line summary is shown.

## Naming

- Files: `emacspire-<area>-<topic>.el`. The feature name equals the file name without `.el`.
- Public functions: `emacspire-<topic>-<verb>`, for example `emacspire-org-configure`.
- Private functions and variables: `emacspire-<topic>--<name>`.
- Configuration keys: lowercase, dotted by section, for example `lsp.idle-delay`. Each key is declared in `emacspire-config-schema`.

## Configuration model

`config.yml` is parsed by a strict YAML subset (`emacspire-config.el`). The parser keeps every scalar as text. The schema then coerces each value to its declared type: `string`, `symbol` (with optional choices), `boolean`, `integer`, `float`, `path`, `paths` and `strings`. Nothing becomes a symbol or a path by accident.

Problems never stop startup. Syntax errors carry line numbers. Bad values and unknown keys fall back to the schema default and are listed by `C-c i c` and by the health report.

Environments: `environment: auto` selects an environment by matching whole words in the host name against `environments.<name>.match`. `EMACSPIRE_ENV` overrides that. A module reads an environment-specific value only through `emacspire-config-env-get`, so every override has one entry point.

## Package model

- **Pinned.** straight.el is cloned at a commit listed in `emacspire-bootstrap.el`. The checkout is verified to match before it is loaded. Packages are not pinned until `emacspire.lock.el` is committed: until then they follow git HEAD, and the security audit warns about it.
- **Lazy by default.** `use-package-always-defer` is on. A package that must run at startup says so with `:demand t`. Everything else starts on first use.
- **Locked.** `M-x emacspire-lock-freeze` writes `emacspire.lock.el`.  No lock file is committed yet:
  generate it on a machine with network access, then commit it. `M-x
    emacspire-lock-thaw` reproduces exactly those commits.
- **Bumped on purpose.** `M-x emacspire-bootstrap-check-upstream` shows the upstream tip. Moving the pin is a reviewed change.

## Failure model

There are three layers, and each is visible.

1. **Module.** `emacspire-require` records a failing module and carries on.
2. **Hook.** `emacspire-guard` wraps any hook body. An error is recorded and the hook returns nil, so one hook cannot break the rest.
3. **Whole session.** Degraded mode keeps the built-in modules when packages are unavailable. Safe mode keeps the kernel alone.

`C-c i t` lists every load time and every recorded failure. `C-c i h` checks the state of the whole system.

## Rules that keep the structure sound

1. A module begins with `(require 'emacspire-…)` for each dependency it uses, and nothing else.
2. Every package states how it starts: `:demand t`, `:hook`, `:commands` or `:bind`. A package with no trigger is a bug.
3. A hook body is wrapped in `emacspire-guard`.
4. A global command is bound only through `emacspire-keys-define`, in `emacspire/keys/`. A package's own keymap, such as Markdown's or Surround's, stays in the module that owns it, through `define-key` or `use-package :bind-keymap`.
5. A setting is read only through `emacspire-config-get` or `emacspire-config-env-get`, and only for a key declared in the schema.
6. No shell command is built by joining strings. Use `call-process` with an argument list.
7. Pure logic is separated from effects, so it can be tested without a display or a package.
8. Test files never load at runtime, and diagnostics never load at boot.
9. A tool that needs a package installs it the first time its command runs, through a guard that says when packages are not ready. Nothing is installed at startup for a tool that is not used.
10. A language is one declaration, and that declaration is its only routing table: `:files` holds its file-name patterns, and `:markers` holds the project files that identify it. A test checks that no two languages claim the same pattern. Packages a language needs install when the first file of that language opens.

## Languages

Each language is one `emacspire-lang-define` call. The registry gives every language the same behaviour: `C-c x` keys in its buffers, a run command, a REPL, test commands, a debug provider, a language server through Eglot, and tree-sitter modes wherever their grammar is installed. The language's classic mode is used when its grammar is missing, so a missing grammar never leaves a buffer without highlighting.
11. Self-inspection (`inspect/`) stays off the boot path. Its commands load on first use, through `autoload` declarations in the key file. The one exception is the boot-log recorder, `emacspire/kernel/emacspire-telemetry-record.el`, which must run at startup, so it sits in the kernel as a small file. Nothing in `inspect/` writes outside `var/`.

13. A tool that does no work at load time is autoloaded from the key registry, so it loads on first use. A module with load-time work stays on the boot path, and says why in its header. Three examples: `org` applies its settings whenever Org loads, so it cannot wait for an Org command; `devops` runs an exit hook that must run in every session; `research` registers its notes health check at load, so the first health report includes it.

12. The layer rules in the table above are checked by `test/emacspire-architecture-test.el`, which reads every `require` line. The one exception is the language registry: every language file requires `emacspire-lang-registry`, because each language is declared through it. Languages do not require one another, and the read side of the registry (`emacspire-lang-core`, in `core/`) is what tools use, so tools never depend on `languages/`.

## Diagnostics and the boot budget

`scripts/boot-check.sh` boots the configuration twice, with packages installed. The first boot installs what is needed and must finish with no failures. The second must finish Lisp initialization in under `EMACSPIRE_BOOT_BUDGET` seconds
(2.0 by default).  That time runs from the kernel's load to the startup summary, so
Emacs's own process start and frame creation are not part of it. CI runs this
check.

The self-inspection tools are the spot check (`C-c i x`), the report (`C-c i d`), the profiler (`C-c i p` and `C-c i r`), and the local boot log (`C-c i l`). The spot check compares every declared key with what Emacs binds, so it is the first place to look after a key or package change.

## Personal settings

`local/init.el`, when it exists, is loaded last, after the key registry. It is git-ignored, so personal Elisp stays out of the repository. It is guarded: an error in it is recorded in the runtime-error list, which `C-c i h` and the dashboard footer show, and it never stops the boot. Anything it sets can be checked with the spot check (`C-c i x`), which reports any key it takes over.
