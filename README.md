# configs

Personal editor configurations in one repository, for two editors: **Vimspire** for Vim and **nvim-ide** for Neovim. Both are modular. A feature loads only when the tool it needs is installed, so the same files work on a bare machine and on a fully equipped one.

| | Vimspire (Vim) | nvim-ide (Neovim) |
|---|---|---|
| Folder | [`vimspire/`](vimspire/) | [`nvim/`](nvim/) |
| Version | 2.0.0 · Vim 8.2+ (9.0+ recommended; tested on 9.1) | 2.6.1 · Neovim 0.13+ (latest stable) |
| Config | `.vimrc`, plus hook files in `~/.vim/local/` | `init.lua` and `lua/` |
| Language intelligence | coc.nvim (needs Node.js) | Built-in LSP client |
| Plugin manager | vim-plug | lazy.nvim |
| Platforms | Linux (tested headless); WSL and macOS untested | Linux, macOS |
| Guide | [vimspire/README.md](vimspire/README.md) | [nvim/README.md](nvim/README.md) |

## Layout

```
configs/
├── vimspire/                  Vimspire 2.0.0: one .vimrc and two hook files
│   ├── .vimrc                 the configuration, in 13 numbered sections (0 to 12)
│   ├── before.vim             hook 1: your flags and per-platform settings
│   ├── after.vim              hook 2: your mappings and autocommands
│   ├── smoke.sh               headless check of a fresh install
│   └── README.md
└── nvim/                      nvim-ide 2.6.1: Lua config for Neovim 0.13+
    ├── init.lua               entry point and load order
    ├── lua/
    │   ├── core/              bootstrap, lazy.nvim setup, flags, health, reload
    │   ├── config/            options, autocmds, keymaps/ (one file per area), commands, theme
    │   ├── plugins/           plugin specs by domain: ui, editor, completion, lsp, treesitter, git, dap, test, ...
    │   ├── lang/              one spec per language, in compiled/, scripting/, web/, jvm/, hdl/, data/, docs/
    │   ├── toolchain/         tool detection, LSP and Mason registries, runner, tasks, platform
    │   └── util/              path, cache, format, projconf, secure, exec, notify, ...
    ├── scripts/               check.sh and its checks, gen_docs.lua, runtime probes
    ├── tests/run.lua          unit tests for the pure modules
    ├── lazy-lock.json         pinned plugin commits
    ├── README.md, MANIFEST.md, KEYMAPS.md, TESTING.md, CURATION.md, complexity.md
    └── VERSION, stylua.toml, .stylua-version, .luacheckrc
```

## Choosing an editor

Vimspire suits a lean Vim setup. Its language intelligence comes from coc.nvim, which needs Node.js, and each language server and debugger is installed by hand.

nvim-ide is a full IDE on Neovim. It uses Neovim's built-in LSP client, with Tree-sitter parsers managed by nvim-treesitter, and each language gets its own spec file.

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

## Conventions

These rules apply to both editors:

- **Optional tools.** A feature switches on only when its tool is installed. Nothing errors on a machine without that tool.
- **Machine-specific settings stay out of the shared files.** Vim keeps them in the hook files in `~/.vim/local/`. Neovim sets its flags at the top of `init.lua`, and `lua/core/flags.lua` registers each one and warns about a value of the wrong type.
- **Platform detection happens at startup.** Vimspire detects the OS in section 0 of `.vimrc` and the clipboard in section 2. Neovim does it in `lua/toolchain/platform.lua`.

## Documentation

- Vimspire: [vimspire/README.md](vimspire/README.md) covers files, load order, every flag, clipboard modes, commands, keys, tests and known limits.
- nvim-ide: [nvim/README.md](nvim/README.md) covers install, languages and troubleshooting. [nvim/MANIFEST.md](nvim/MANIFEST.md) lists requirements, flags, plugins and modules. [nvim/KEYMAPS.md](nvim/KEYMAPS.md) lists every key. [nvim/TESTING.md](nvim/TESTING.md) says what each check proves.
