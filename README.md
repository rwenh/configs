# Vimspire

A single-file Vim configuration. Each feature is wired only when the tool it needs is installed, so a bare machine starts cleanly and a fully equipped one gets everything.

> **Status:** untested as a whole. If something fails, run `:messages` and note the first error and its line number.

## Requirements

- Vim 8.2+ (9.0+ recommended), Git, and curl
- A Nerd Font for icons. On WSL, install it on Windows and select it in your terminal profile.
- Optional tools, each enabling one feature:

| Tool | Enables |
|---|---|
| Node.js and npm | Language servers (coc.nvim), Markdown preview |
| Universal Ctags | Tags and Tagbar |
| ripgrep | `:Rg` and fast grep |
| fzf and bat | fzf pickers and previews |
| Go | Go tooling |
| tmux | Window names and pane navigation |
| vint | `:Vimspire lint` |
| A clipboard provider | Clipboard access outside Vim; see [Clipboard](#clipboard) |

Install tools with your package manager:

```bash
# Arch / EndeavourOS
sudo pacman -S --needed git curl nodejs npm ripgrep fzf bat ctags

# Debian / Ubuntu (bat installs as batcat; symlink it to bat)
sudo apt install git curl nodejs npm ripgrep fzf bat universal-ctags

# macOS
brew install git node ripgrep fzf bat universal-ctags
```

Confirm Ctags is Universal Ctags: `ctags --version` should say so. Clipboard providers are optional and may need to be installed separately.

## Install

1. Save the configuration as `~/.vimrc`.
2. Optionally create `~/.vim/local` for machine-specific hook files:
   ```bash
   mkdir -p ~/.vim/local
   ```
3. Open Vim and run `:PlugInstall`.
4. Restart Vim, then run `:Vimspire doctor` and `:Vimspire keys`.
5. Test:
   - `gd` on a definition in a Python, TypeScript, Go, Rust, or C file. This needs Node.js and the relevant language server.
   - `F5` in a runnable file.

Coc installs its extensions on the first start after `:PlugInstall`. If `gd` still does nothing after a restart, see [Troubleshooting](#troubleshooting).

## Configuration

Set flags in `~/.vim/local/before.vim`, which runs before the defaults. `~/.vim/local/after.vim` runs last, for your own mappings and autocommands.

```vim
" ~/.vim/local/before.vim
let g:vimspire_ale     = 1
let g:vimspire_runners = {'python': {'run': 'python3.12 {fp}'}}
```

| Flag | Default | Effect |
|---|---|---|
| `g:vimspire_theme` | `catppuccin_mocha` | Colourscheme; also settable with `$VIMSPIRE_THEME` |
| `g:vimspire_clipboard` | `'auto'` | `'auto'`, `'mirror'`, or `'none'` |
| `g:vimspire_nerd_font` | `1` | Icons and powerline separators |
| `g:vimspire_ale` | `0` | ALE linting and fixing |
| `g:vimspire_debug` | `0` | Vimspector and startup messages |
| `g:vimspire_format_on_save` | `0` | Format with coc on save |
| `g:vimspire_strip_whitespace` | `1` | Remove trailing spaces on save |
| `g:vimspire_session_autoload` | `0` | Reopen the last session at startup |
| `g:vimspire_tmux_rename` | `1` | Name the tmux window after the file |
| `g:vimspire_ctags` | `'ctags'` | Ctags executable |
| `g:vimspire_root_markers` | VCS and project files | What marks a project root |
| `g:vimspire_runners` | `{}` | Runner overrides for F5–F8, by filetype |

Themes: `catppuccin_mocha`, `catppuccin_macchiato`, `catppuccin_frappe`, `catppuccin_latte`, `gruvbox`, `onedark`, `default`.

## Commands

| Command | Purpose |
|---|---|
| `:Vimspire doctor` | Missing tools and which features are on or off |
| `:Vimspire keys` | Every binding and its description |
| `:Vimspire info` | Versions, clipboard mode, theme, and tools |
| `:Vimspire timing` | Startup time |
| `:Vimspire lint` | Check this vimrc with vint |
| `:Vimspire reload` | Re-read the vimrc |
| `:Vimspire clean` | Close saved, unused buffers |
| `:Vimspire root` | Move to the project root |
| `:Vimspire lock` | Pin plugin commits to `~/.vim/plugin-lock.vim` |
| `:Vimspire restore` | Check out the pinned commits |

`:Vimspire help` lists these inside Vim.

## Keys

Space is the leader. Pause after pressing it and which-key shows the groups.

| Prefix | Group |
|---|---|
| `e` / `E` | File tree / reveal the current file in it |
| `f` | fzf finders |
| `g`, `h`, `d` | Git, hunks, diff |
| `c` | Code (coc) |
| `t`, `T` | Tests, terminal |
| `b`, `w`, `q`, `l` | Buffers, windows, quickfix, location list |
| `s` | Search |
| `u` | Toggles |
| `S` | Sessions |
| `m`, `r`, `D` | Markdown, REST, database |
| `v` | Vimspire |
| `y` | Clipboard |

Also: `F5`–`F8` run, compile, build, and test. `Ctrl-h/j/k/l` move between Vim windows and tmux panes. `Ctrl-\` toggles the terminal. `F1`–`F4` and `F10`–`F12` belong to the debugger, which needs `g:vimspire_debug`.

`:Vimspire keys` lists every binding, including buffer-local ones.

## Clipboard

Vimspire selects a clipboard mode at startup:

- **system**: Vim has clipboard support and a supported display is available. The `+` and `*` registers use the desktop clipboard.
- **mirror**: Vim uses an external provider, such as `clip.exe` on WSL, `pbcopy` on macOS, `wl-copy` on Wayland, or `xclip`/`xsel` on X11.
- **none**: No supported clipboard integration was detected; yanks stay inside Vim.

Check the selected mode with `:Vimspire info`. To inspect detected tools, run `:Vimspire doctor`. A detected provider should still be tested by copying harmless text and pasting it into another application.

## Troubleshooting

| Symptom | Check |
|---|---|
| Errors at startup | `:messages` |
| A feature does nothing | `:Vimspire doctor` lists missing tools |
| `gd` does nothing | Run `:CocInfo`, then confirm the language server is installed |
| A key runs the wrong thing | `:Vimspire doctor` warns about keys declared twice |
| Yanks do not reach the desktop | Check `:Vimspire info` and install a clipboard provider if the mode is `none` |
| F5 says no run command | Add the filetype to `g:vimspire_runners` |

## Known limits

- **WSL paste is slow.** Each paste starts PowerShell to read the clipboard. Copying out is fast.
- **Plugin changes need a restart.** `:Vimspire reload` re-reads settings only.
- **Missing tools switch features off silently.** `:Vimspire doctor` reports what is off and why.
- **Large files** (over 500 KB) lose context, matchup, and gitgutter. Over 10 MB, swap and undo are also off.
- **Tags skip coc's languages** when Node.js is present: Python, JavaScript, TypeScript, Go, Rust, and C-family. Edit `s:coc_covered` to change this.
- **Markdown preview** needs its npm step. If `:PlugInstall` fails there, run `npm install` in `~/.vim/plugged/markdown-preview.nvim/app`.
- **`]e` and `[e`** move lines (vim-unimpaired). Use `]g` and `[g` for diagnostics.
