# emacspire 4.0

A modular Emacs configuration built around one rule: every file declares when it runs and what it may depend on. This is the complete rewrite: the foundation; the editing, completion, language-client, git, formatting and interface modules; the language layer with its REPL, test, debug, database, DevOps, notes and terminal tools; and the diagnostics. [docs/MIGRATION.md](docs/MIGRATION.md) maps every file of the previous configuration to its new home.

## Requirements

Emacs 29.1 or newer, and git.

## Quick start

```sh
git clone <this repository> ~/.emacs.d
emacs
```

The first start clones straight.el at the pinned commit and installs the packages that need it. That is a one-time cost, about 30 seconds on a fast connection. Later starts take well under a second.

Edit `config.yml`, then press `C-c R` to apply the change. Press `C-c i c` to see every active setting and any problem with the file.

## Keys

The most used keys. [docs/KEYS.md](docs/KEYS.md) lists every key, generated from the registry.

| Key | What it does |
|---|---|
| `C-c R` | Reload `config.yml` |
| `C-c i h` | Health report |
| `C-c i s` | Security audit against the live Emacs state |
| `C-c i c` | Active configuration, with problems listed |
| `C-c i t` | Module load timeline |
| `C-c i R` | Restore the last known good `config.yml` |
| `C-x b` `C-.` `M-y` | Switch buffer (Consult), act on the thing at point (Embark), yank from history |
| `C-c e r` `C-c e a` `C-c e f` | Rename, code actions, format, through the active language client |
| `C-c g g` `C-c g b` | Magit status, inline blame |
| `C-c w s` | Switch workspace |
| `C-c f g` | Search the project |
| `C-c a` `C-c c` `C-c l` | Org agenda, capture, store link |

## Safe mode

`EMACSPIRE_SAFE=1 emacs` starts the kernel alone, with no packages. Use it when a change leaves Emacs unusable. `C-c i h` then explains what is missing.

## Checking a change

```sh
scripts/check.sh
```

This byte-compiles every module with warnings treated as errors, runs the test suites, validates `config.yml` against the schema, and boots `init.el` in safe mode. CI runs the same script on Emacs 29.4 and 30.1, with the network tests enabled.

## Languages

Open a file and its language loads: Python, Rust, Go, C, Markdown and the rest, 32 languages in all. Nothing loads until you open a file of its kind, and the packages a language needs install then, once. Inside any language buffer, `C-c x` runs the file (`C-c x c`), starts or shows the REPL (`C-c x r`), sends a region to it (`C-c x s`), and runs the tests of the file, the project, or the function at point (`C-c x t`, `C-c x p`, `C-c x n`). `C-c x d` starts debugging.

Turn a language off with `languages.<name>: false` in `config.yml`.

## Diagnostics

When something is wrong, `C-c i h` gives the health checks, `C-c i s` the security audit, and `C-c i t` the start timeline. `C-c i d` builds the full report, with the home folder shown as `~`, and `M-x emacspire-diagnose-save` writes it to `var/diagnose/` for a bug report. `C-c i x` checks every declared key against what Emacs actually binds, so a package that takes a key over is found at once.

Each start is recorded in a local log, `var/telemetry/boot.log`, with the time, the duration, the mode, and the names of any failures. Messages are never recorded, and nothing leaves the machine. `C-c i l` shows the log. Turn it off with `telemetry.enabled: false` in `config.yml`.

`C-c m l` counts the lines of the project by file type, and `C-c m g` counts commits by author over the last thirty days.

## Two choices you may want to change

The language client is Eglot, which is built into Emacs 29 and light. The `C-c e` keys call its rename, code-action and diagnostics commands. lsp-mode is not supported: its backend and settings were removed in the hierarchy migration.

Formatters come from one table, the `formatting` section of `config.yml`. Set the formatter for a language there, and nowhere else.

## Documents

- [docs/ARCHITECTURE.md](docs/ARCHITECTURE.md): the directory structure, the boot sequence, and the rules that keep it sound.
- [docs/QUALITY.md](docs/QUALITY.md): the grading ladder, from Cockpit to Opus Magnum, and each module's grade.
- [docs/MIGRATION.md](docs/MIGRATION.md): every file of the previous configuration, where it goes, and when.
- [docs/KEYS.md](docs/KEYS.md): the key map, generated from the registry.

## Command line

`bin/emacspire` runs the common tasks from a shell:

- `bin/emacspire sync` installs the packages (it boots once).
- `bin/emacspire doctor` prints every check, with a fix for each problem. It exits 1 when a check fails.
- `bin/emacspire check` runs the repository gate.
- `bin/emacspire lock` installs every package the configuration can use, then records their commits in `emacspire.lock.el`. `scripts/lock-check.el` checks the result before it is committed.
- `bin/emacspire thaw` installs exactly the recorded commits.
- `bin/emacspire upgrade` moves every package to its latest commit and records them. Review the lock diff before committing it.

Inside Emacs, `C-c i D` opens the same doctor report, where RET runs a fix or copies an install line.

