# configs

Personal editor configurations in one repository, for three editors: **Vimspire** for Vim, **nvim-ide** for Neovim and **emacspire** for Emacs. Each one is modular, and each folder works on its own. Features switch on only when the tools they need are present. emacspire also installs a tool's packages the first time that tool is used.

| | Vimspire (Vim) | nvim-ide (Neovim) | emacspire (Emacs) |
|---|---|---|---|
| Folder | [`vimspire/`](vimspire/) | [`nvim/`](nvim/) | [`emacs/.emacs.d/`](emacs/.emacs.d/) |
| Version | 2.0.0 · Vim 8.2+ (9.0+ recommended; tested on 9.1) | 2.6.1 · Neovim 0.13+ (latest stable) | 4.0.0 · Emacs 29.1+ |
| Config | `.vimrc`, plus hook files in `~/.vim/local/` | `init.lua` and `lua/` | `init.el`, `early-init.el` and `config.yml` |
| Language intelligence | coc.nvim (needs Node.js) | Built-in LSP client | Eglot, built into Emacs (lsp-mode is not supported) |
| Plugin manager | vim-plug | lazy.nvim | straight.el |
| Platforms | Linux (tested headless); WSL and macOS untested | Linux, macOS | Linux (CI runs on Ubuntu 24.04); `emacspire doctor` gives Homebrew and winget install hints |
| Guide | [vimspire/README.md](vimspire/README.md) | [nvim/README.md](nvim/README.md) | [emacs/.emacs.d/README.md](emacs/.emacs.d/README.md) |

## Layout

```
configs/
├── vimspire/                  Vimspire 2.0.0: one .vimrc and two hook files
│   ├── .vimrc                 the configuration, in 13 numbered sections (0 to 12)
│   ├── before.vim             hook 1: your flags and per-platform settings
│   ├── after.vim              hook 2: your mappings and autocommands
│   ├── smoke.sh               headless check of a fresh install
│   └── README.md
├── nvim/                      nvim-ide 2.6.1: Lua config for Neovim 0.13+
│   ├── init.lua               entry point and load order
│   ├── lua/
│   │   ├── core/              bootstrap, lazy.nvim setup, flags, health, reload
│   │   ├── config/            options, autocmds, keymaps/ (one file per area), commands, theme
│   │   ├── plugins/           plugin specs by domain: ui, editor, completion, lsp, treesitter, git, dap, test, ...
│   │   ├── lang/              one spec per language, in compiled/, scripting/, web/, jvm/, hdl/, data/, docs/
│   │   ├── toolchain/         tool detection, LSP and Mason registries, runner, tasks, platform
│   │   └── util/              path, cache, format, projconf, secure, exec, notify, ...
│   ├── scripts/               check.sh and its checks, gen_docs.lua, runtime probes
│   ├── tests/run.lua          unit tests for the pure modules
│   ├── lazy-lock.json         pinned plugin commits
│   ├── README.md, MANIFEST.md, KEYMAPS.md, TESTING.md, CURATION.md, complexity.md
│   └── VERSION, stylua.toml, .stylua-version, .luacheckrc
└── emacs/.emacs.d/            emacspire 4.0.0: straight.el, settings in YAML
    ├── early-init.el          startup tuning, before the first frame
    ├── init.el                the boot sequence
    ├── config.yml             the settings to edit, validated against a schema
    ├── emacspire/
    │   ├── kernel/            loader, config, security, recovery, health, boot log
    │   ├── core/              project root, files, windows, registers, language table, defaults
    │   ├── ui/                font, theme, modeline, dashboard, workspace
    │   ├── editing/           undo-tree, smartparens, avy and the rest, pairs, spelling
    │   ├── completion/        minibuffer and in-buffer completion, snippets
    │   ├── ide/               Eglot, tree-sitter, formatting, debugging, docs, per-project environments
    │   ├── tools/             Git, terminal, REPL, tests, databases, DevOps, REST
    │   ├── workflows/         Org, research (project search and notes), writing
    │   ├── languages/         one declaration per language family (32 languages)
    │   ├── keys/              key registry, command palette, menus; loads last
    │   └── inspect/           doctor, report, spot check, profiler, boot log; off the boot path
    ├── bin/emacspire          command line: sync, doctor, check, lock, thaw, upgrade
    ├── scripts/               check.sh (the gate), boot-check.sh, language-check.sh
    ├── test/                  ERT suites, never loaded at runtime
    ├── templates/             tempel templates
    ├── docs/                  architecture, install, keys, quality ladder, migration, decisions
    └── README.md
```

## Choosing an editor

Vimspire suits a lean Vim setup. Its language intelligence comes from coc.nvim, which needs Node.js, and each language server and debugger is installed by hand.

nvim-ide is a full IDE on Neovim. It uses Neovim's built-in LSP client, with Tree-sitter parsers managed by nvim-treesitter, and each language gets its own spec file.

emacspire is a full Emacs setup. It uses Eglot for language servers, covers 32 languages, and includes Org and writing workflows. Every file declares when it runs and what it may depend on.

Pick the editor you already use. Each folder works on its own, and nothing in one folder depends on another.

## Install

Back up any existing file or folder before you replace it. The commands below overwrite the target paths.

### Vimspire

```bash
cp vimspire/.vimrc ~/.vimrc
mkdir -p ~/.vim/local
cp vimspire/before.vim vimspire/after.vim ~/.vim/local/
vim      # then run :PlugInstall, and restart Vim
```

Then run `:Vimspire doctor`, which lists missing tools and closed gates. Vim no longer reads per-OS files from `~/.vim/local/os/`, so put platform-specific settings in `before.vim`. Full steps are in [vimspire/README.md](vimspire/README.md).

### nvim-ide

```bash
ln -sfn "$PWD/nvim" ~/.config/nvim     # move any existing ~/.config/nvim aside first
nvim                                    # lazy.nvim installs the plugins
```

Then, inside Neovim, run `:MasonInstallAll`, `:TSUpdate` and `:checkhealth core`. The requirements are in [nvim/MANIFEST.md](nvim/MANIFEST.md#external-tools), and the full steps are in [nvim/README.md](nvim/README.md#install).

### emacspire

```bash
ln -sfn "$PWD/emacs/.emacs.d" ~/.emacs.d   # move any existing ~/.emacs.d aside first
emacs                                       # the first start clones straight.el and installs packages
```

The first start needs network access and takes a few minutes. Optionally, put `~/.emacs.d/bin` on your `PATH`, then run `emacspire doctor`, which lists what is missing with an install line for each problem.

Link the folder rather than cloning the whole repository into `~/.emacs.d`, as the quick start in the Emacs README suggests. This repository keeps the config one level down.

## Vimspire

Vimspire is one generic Vim configuration in a single `.vimrc`, with two hook files for your own machine.

- **Gates.** Ten gates decide which plugins are declared: `always`, `node`, `coc`, `go`, `git`, `fzf`, `nerd`, `ctags`, `ale` and `debug`. A closed gate means the plugin is never declared, so it neither loads nor errors. `:Vimspire doctor` shows each gate as on or off.
- **Hooks.** `before.vim` is read in section 0, before any default is set, so it can override them. `after.vim` is read in section 12.
- **Clipboard.** Vimspire picks a mode at startup: none, system or mirror. `:Vimspire info` shows which one it chose.
- **Commands.** `:Vimspire` takes `doctor`, `keys`, `info`, `timing`, `lint`, `reload`, `clean`, `root`, `lock`, `restore` and `help`. The older names (`:VimInfo`, `:LintConfig`, `:CleanBuffers`, `:ProjectRoot`, `:ReloadConfig`) still work.
- **Platforms.** Native Windows is not supported, so run Vim inside WSL.

Set flags in `~/.vim/local/before.vim`. The most-used ones:

| Flag | Default | Effect |
|---|---|---|
| `g:vimspire_theme` | `catppuccin_mocha` | Colourscheme; `$VIMSPIRE_THEME` sets the default |
| `g:vimspire_clipboard` | `'auto'` | `'auto'`, `'mirror'` or `'none'` |
| `g:vimspire_nerd_font` | `1` | Icons and powerline separators |
| `g:vimspire_ale` | `0` | ALE linting and fixing |
| `g:vimspire_debug` | `0` | vimspector and its keys |
| `g:vimspire_format_on_save` | `0` | Format with coc on save |
| `g:vimspire_runners` | `{}` | F5–F8 overrides by filetype |
| `g:vimspire_big_file` | `500 * 1024` | Above this size, Vimspire switches off the heavier features |

The full flag table, clipboard modes, keys and known limits are in [vimspire/README.md](vimspire/README.md).

**Status:** tested in Vim 9.1 on Linux, headless. Interactive coc use, desktop clipboard, SSH, WSL and macOS are not yet tested. `smoke.sh` checks a fresh install headlessly, in a throwaway `HOME`.

## nvim-ide

nvim-ide is a modular Neovim IDE: lazy-loaded, LSP-first, with support for more than 20 languages. It requires Neovim 0.13 or later, the latest stable release.

- **Per-language support.** Each language has a spec file in `lua/lang/` that wires its language server, debugger, formatter, linter, test runner and task runner. The table in [nvim/README.md](nvim/README.md#languages) lists them.
- **Lazy loading.** A plugin loads on the event, command, filetype or key that needs it. The 117 pinned plugins are in `lazy-lock.json`, and [nvim/complexity.md](nvim/complexity.md) records startup figures.
- **Guarded.** Missing tools are reported once. Project files (`.lspconfig.lua`, `.nvim-dap.lua`, `.overseer.lua`) load only after `:trust`. `:Reload` rolls back if it fails.
- **Flags.** 58 escape hatches, set at the top of `init.lua`. [nvim/MANIFEST.md](nvim/MANIFEST.md) lists them all.
- **Checks.** `sh scripts/check.sh` runs StyLua, luacheck, unit tests, the module-graph, docs and module-size checks. It needs no plugin install and no network.

Leader is Space. Start with `<leader>ff` (find files), `<leader>fw` (live grep) and `<leader>ee` (file explorer). [nvim/KEYMAPS.md](nvim/KEYMAPS.md) lists every key.

## emacspire

emacspire is a modular Emacs configuration built around one rule: every file declares when it runs and what it may depend on. It is version 4.0.0 and needs Emacs 29.1 or newer, plus git.

- **Layers.** `emacspire/` is split into layers. The kernel loads first, then the built-in helpers, then ui, editing, completion, ide, tools, workflows, languages and keys. [emacs/.emacs.d/docs/ARCHITECTURE.md](emacs/.emacs.d/docs/ARCHITECTURE.md) has the dependency table, and a test reads every `require` line to enforce it.
- **Pinned packages.** straight.el is cloned at a pinned commit and verified before it loads. Packages start on first use unless a module needs them at startup. `bin/emacspire lock` records exact commits in `emacspire.lock.el`, and `bin/emacspire thaw` reinstalls them. The lock file is not committed yet.
- **Languages.** Opening a file loads its language, from Python and Rust to Go, C, Markdown and the rest. In a language buffer, `C-c x c` runs the file, `C-c x r` starts or shows the REPL, `C-c x s` sends a region to it, `C-c x t`, `C-c x p` and `C-c x n` run tests, and `C-c x d` starts debugging. Turn a language off with `languages.<name>: false` in `config.yml`.
- **Settings.** `config.yml` is the one file to edit. It is validated against a schema, and a problem never stops startup. `C-c i c` lists the active settings and any problem, and `C-c i R` restores the last known good `config.yml`.
- **Safe mode.** `EMACSPIRE_SAFE=1 emacs` starts the kernel alone, with no packages. Use it when a change leaves Emacs unusable.
- **Diagnostics.** `C-c i h` shows the health checks, `C-c i s` the security audit, `C-c i t` the start timeline, and `C-c i D` the doctor report, with a fix for each problem. `C-c i x` checks every declared key against what Emacs binds.
- **Local boot log.** Each start is recorded in `var/telemetry/boot.log`, with the time, duration, mode and any failure names. Messages are never recorded, and nothing leaves the machine. Set `telemetry.enabled: false` to turn it off.
- **Checks.** `scripts/check.sh` byte-compiles every module with warnings as errors, runs the tests, validates `config.yml` and boots in safe mode. CI runs the same script on Emacs 29.4 and 30.1.

Keys to learn first: `C-c R` (reload `config.yml`), `C-c i h` (health), `C-c g g` (Magit status), `C-c f g` (project search) and `C-c a` (Org agenda). [emacs/.emacs.d/docs/KEYS.md](emacs/.emacs.d/docs/KEYS.md) lists every key.

Emacs writes its runtime state to `var/`, which `emacs/.emacs.d/.gitignore` excludes along with `straight/` and the native-compilation cache. Personal Elisp goes in `local/init.el`, which git also ignores.

## Conventions

These rules apply across the three editors:

- **Optional tools.** Vimspire and nvim-ide switch a feature on only when its tool is installed. emacspire installs a tool's packages the first time that tool's command runs. Nothing errors on a machine without the tool.
- **Machine-specific settings stay out of the shared files.** Vim keeps them in hook files in `~/.vim/local/`. Neovim sets its flags at the top of `init.lua`, and `lua/core/flags.lua` registers each one and warns about a value of the wrong type. Emacs keeps its settings in `config.yml` and personal Elisp in `local/init.el`.
- **A failure stays local.** A missing tool closes a Vimspire gate. nvim-ide reports a failing module by name and carries on. emacspire records a failing module and keeps loading the rest.
- **Platform detection happens at startup in Vim and Neovim.** Vimspire detects the OS in section 0 of `.vimrc` and the clipboard in section 2. Neovim does it in `lua/toolchain/platform.lua`.

## Documentation

- Vimspire: [vimspire/README.md](vimspire/README.md) covers files, load order, every flag, clipboard modes, commands, keys, tests and known limits.
- nvim-ide: [nvim/README.md](nvim/README.md) covers install, languages and troubleshooting. [nvim/MANIFEST.md](nvim/MANIFEST.md) lists requirements, flags, plugins and modules. [nvim/KEYMAPS.md](nvim/KEYMAPS.md) lists every key. [nvim/TESTING.md](nvim/TESTING.md) says what each check proves.
- emacspire: [emacs/.emacs.d/README.md](emacs/.emacs.d/README.md) covers requirements, quick start, keys, safe mode, languages, diagnostics and the command line. [docs/INSTALL.md](emacs/.emacs.d/docs/INSTALL.md) covers installing it. [docs/ARCHITECTURE.md](emacs/.emacs.d/docs/ARCHITECTURE.md) covers the layers, the boot sequence and the rules that keep them sound. [docs/KEYS.md](emacs/.emacs.d/docs/KEYS.md) lists every key. [docs/QUALITY.md](emacs/.emacs.d/docs/QUALITY.md) grades each module. [docs/MIGRATION.md](emacs/.emacs.d/docs/MIGRATION.md) maps every file of the previous configuration. [docs/DECISIONS.md](emacs/.emacs.d/docs/DECISIONS.md) records settled and open choices.
