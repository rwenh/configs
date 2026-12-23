# configs

Editor configurations for three editors in one repository: Vim, Neovim and Emacs. Each one is modular. Features load only when the tool they need is installed, so the same files work on a bare machine and on a fully equipped one.

| | Vim | Neovim | Emacs |
|---|---|---|---|
| Folder | [`vim/`](vim/) | [`nvim/`](nvim/) | [`emacs/.emacs.d/`](emacs/.emacs.d/) |
| Version | Vim 8.2+ (9.0+ recommended) | Neovim 0.11+ | Emacs 29.1+ |
| Config | `.vimrc`, plus hook files in `~/.vim/local/` | `init.lua` and `lua/` | `init.el`, `config.yml` and `modules/` |
| Language intelligence | coc.nvim (needs Node.js) | Built-in LSP client |
Eglot (built in), or lsp-mode with `lsp.backend` |
| Plugin manager | vim-plug | lazy.nvim | straight.el |
| Platforms | Linux, WSL, macOS | Linux, macOS | See the Emacs README |
| Guide | [vim/README.md](vim/README.md) | [nvim/README.md](nvim/README.md) | [emacs/.emacs.d/README.md](emacs/.emacs.d/README.md) |

## Layout

```
configs/
├── vim/                      Vimspire: one generic .vimrc, plus hook files
│   ├── .vimrc
│   ├── README.md
│   └── .vim/local/           before.vim, after.vim, os/{linux,macos,wsl}.vim
├── nvim/                     nvim-ide 2.6.1: Lua config, lazy.nvim plugins
│   ├── init.lua, lua/        core, config, lang, plugins, toolchain, util
│   ├── scripts/, tests/      checks and docs generators
│   └── README.md, MANIFEST.md, KEYMAPS.md
└── emacs/.emacs.d/           Enterprise Emacs IDE 4.0: straight.el, YAML
config
    ├── init.el, early-init.el
    ├── config.yml            the settings to edit
    ├── lisp/kernel, util, ui, editing, completion, tools, lang, keys,
diagnostics
    └── README.md
```

## Choosing an editor

Vim is an editor that gets IDE features from plugins. Vimspire makes it a working daily editor, but LSP depends on coc.nvim, and each language server and debugger has to be installed separately.

Neovim has an LSP client and Tree-sitter built in, and its config is written in
Lua. Emacs has Tree-sitter built in from version 29.1. This Emacs config adds
LSP through Eglot, or through lsp-mode when `lsp.backend` is set.

Pick the editor you already use. Each folder works on its own, and nothing in one folder depends on another.

## Install

Back up any existing file or folder before you replace it. The commands below overwrite the target paths.

### Vim

```bash
cp vim/.vimrc ~/.vimrc
mkdir -p ~/.vim/local/os
cp vim/.vim/local/before.vim vim/.vim/local/after.vim ~/.vim/local/
cp vim/.vim/local/os/*.vim ~/.vim/local/os/
vim      # then run :PlugInstall, and restart Vim
```

Only the OS file that matches your system loads, so copying all three is safe. Full steps and the list of settings are in [vim/README.md](vim/README.md).

### Neovim

```bash
ln -sfn "$PWD/nvim" ~/.config/nvim     # move any existing ~/.config/nvim aside first
nvim                                    # lazy.nvim installs the plugins
```

Then run the steps in [nvim/README.md](nvim/README.md#install), including `:MasonInstallAll`, `:TSUpdate` and `:checkhealth core`.

### Emacs

```bash
ln -sfn "$PWD/emacs/.emacs.d" ~/.emacs.d   # move any existing ~/.emacs.d aside first
emacs                                       # straight.el bootstraps on the first launch
```

Edit `config.yml` in the repository, then run `M-x emacs-ide-config-reload` (`C-c R`). The Emacs README's quick start clones the whole repository to `~/.emacs.d`. This repository keeps the config one level down, so use the link above instead.

Emacs writes runtime state to `var/` inside its own folder. The repository's `.gitignore` does not cover that folder yet, so add it before you commit from a linked `~/.emacs.d`.

## Conventions

These rules hold in all three editors:

- **Optional tools.** A feature switches on only when its tool is installed. Nothing errors on a machine without that tool.
- **Machine-specific settings stay out of the shared files.** Vim uses hook files in `~/.vim/local/`. Neovim keeps its flags in `lua/core/flags.lua`. Emacs keeps its settings in `config.yml`.
- **Platform detection happens at startup.** Vim detects the OS and clipboard in section 2 of `.vimrc`. Neovim does it in `lua/toolchain/platform.lua`.

## Documentation

- Vim: [vim/README.md](vim/README.md) covers files, load order, every flag, clipboard modes, commands, keys and known limits.
- Neovim: [nvim/README.md](nvim/README.md) covers install and languages. [nvim/MANIFEST.md](nvim/MANIFEST.md) lists requirements, flags and plugins. [nvim/KEYMAPS.md](nvim/KEYMAPS.md) lists every key.
- Emacs: [emacs/.emacs.d/README.md](emacs/.emacs.d/README.md) covers modules, load order and commands.
