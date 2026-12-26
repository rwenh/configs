# Vimspire

A generic Vim configuration in one file (`.vimrc`), with small local hook files for machine- and OS-specific settings. Each feature is wired only when the tool it needs is installed, so a bare machine starts cleanly and a fully equipped one gets everything.

> **Status:** Tested in Vim 9.1 on Linux. The hook files ran with simulated
environments, and a headless startup on a clean profile with the full plugin set
produced no errors. Not yet tested: interactive use (coc and its language
servers, clipboard on a desktop), WSL, and macOS. Native Windows is not
supported; see [Platforms](#platforms). The items under
[Known limits](#known-limits) are trade-offs and setup steps, not open bugs.
If something fails, run `:messages` and note the first error and its line
number.

## Platforms

| Platform | Status | Clipboard |
|---|---|---|
| Linux | Supported | Wayland or X11 tools, or Vim's own register |
| WSL | Supported | `clip.exe`, or Vim's own register under WSLg |
| macOS | Supported, untested | `pbcopy`, or Vim's own register |
| Native Windows | Not supported. The vimrc stops early and prints a message. |
Windows Vim reads `_vimrc` and `vimfiles`, not `~/.vimrc` and `~/.vim`, and the
clipboard fallback runs through `sh`. Run Vim inside WSL. |

## Files

```
~/.vimrc                      the configuration: .vimrc from this project, unchanged
~/.vim/local/before.vim       hook 1: your flags, and OS selection
~/.vim/local/os/linux.vim     loaded by before.vim on Linux
~/.vim/local/os/macos.vim     loaded by before.vim on macOS
~/.vim/local/os/wsl.vim       loaded by before.vim on WSL
~/.vim/local/after.vim        hook 2: your mappings and autocommands
```

Created automatically:

| Path | Created by |
|---|---|
| `~/.vim/{swap,backup,undo,tags,sessions,db_ui}` | `.vimrc`, on start |
| `~/.vim/autoload/plug.vim`, `~/.vim/plugged/` | vim-plug, on first start |
| `~/.vim/plugin-lock.vim` | `:Vimspire lock` |

## Requirements

- Vim 8.2+ (9.0+ recommended), Git, and curl
- A Nerd Font for icons. On WSL, install it on Windows and select it in your terminal profile.

Optional tools, each enabling one feature. Install only the ones for features
you use. `:Vimspire doctor` lists what is missing and what it switches off.

| Tool | Enables |
|---|---|
| Node.js and npm | Language servers (coc.nvim), Markdown preview |
| Universal Ctags | Tags and Tagbar |
| ripgrep | `:Rg` and fast grep |
| fzf and bat | fzf pickers and previews |
| Go | Go tooling |
| tmux | Window names and pane navigation |
| vint | `:Vimspire lint` |
| A clipboard tool | Yanks reach other apps; see [Clipboard](#clipboard) |

Install with your package manager:

```bash
# Arch / EndeavourOS
sudo pacman -S --needed git curl nodejs npm ripgrep fzf bat ctags wl-clipboard xclip

# Debian / Ubuntu (bat installs as batcat; symlink it to bat)
sudo apt install git curl nodejs npm ripgrep fzf bat universal-ctags wl-clipboard xclip

# macOS (pbcopy is built in)
brew install git node ripgrep fzf bat universal-ctags
```

`wl-clipboard` provides `wl-copy` and `wl-paste`. Install it on Wayland
sessions, and `xclip` on X11. On a Wayland session with no XWayland, `:Vimspire
doctor` warns when `wl-copy` is missing. Confirm Ctags is Universal Ctags with
`ctags --version`.

## Install

1. Copy `.vimrc` to `~/.vimrc`.
2. Create the local folder: `mkdir -p ~/.vim/local/os`
3. Copy `before.vim` and `after.vim` to `~/.vim/local/`. Copy the three OS files to `~/.vim/local/os/`. Only the file for the current OS loads, so copying all three to every machine is safe.
4. Open Vim, run `:PlugInstall`, then restart Vim.
5. Run `:Vimspire doctor`, `:Vimspire info`, and `:echo has('clipboard')`.
6. Test:
   - `gd` on a definition in a Python, TypeScript, Go, Rust, or C file. This needs Node.js and the language server.
   - `F5` in a runnable file.
   - `<leader>yy` on a line, then paste it into another app. The `<leader>y`
      keys exist only when a clipboard mode is found; see
      [Clipboard](#clipboard).

Coc installs its extensions on the first start after `:PlugInstall`. If `gd` still does nothing after a restart, see [Troubleshooting](#troubleshooting).

## Load order

1. Section 0 reads `~/.vim/local/before.vim` (hook 1). That file selects and loads its OS file. Then each flag gets its default, unless it is already set.
2. Sections 1 and 2 set up the keymap registry, which-key, and environment detection: platform, tools, clipboard, theme, and databases.
3. Sections 3 to 5 set options, editor behaviour, and plugin settings.
4. Section 6 declares the plugins whose gates are open, then calls `plug#end()`.
5. Sections 7 to 11 set filetypes, appearance, coc, keymaps, and commands.
6. Section 12 reads `~/.vim/local/after.vim` (hook 2) and records startup time.

## Configuration map

`.vimrc` is written in thirteen sections (0 to 12), each with a banner. Above
section 0, a short guard stops the file with a message on native Windows.

| Section | Contents |
|---|---|
| 0 | Flags and hook 1 |
| 1 | Reporting, keymap registry, which-key tree |
| 2 | Environment: platform, tools, clipboard, themes, databases |
| 3 | Options |
| 4 | Behaviour: helpers and autocommands |
| 5 | Plugin settings, read before `plug#end()` |
| 6 | Plugin table and vim-plug bootstrap |
| 7 | Filetypes: indent and format rules, as data |
| 8 | Appearance: colourscheme and statusline |
| 9 | Language intelligence: coc.nvim |
| 10 | Keymaps, each declared once |
| 11 | Commands and runners |
| 12 | Hook 2 and startup timing |

Plugins load through gates. A gate that is closed means the plugin is never declared, so it neither loads nor errors:

| Gate | Opens when | Enables |
|---|---|---|
| always | Always | Core plugins, editing aids, terminal, tests, REST, databases |
| node | `node` is on PATH | Markdown preview |
| coc | `node` is on PATH | coc.nvim, vim-snippets, and the coc keys: `gd`,
`gy`, `gi`, `gr`, `K`, `]g`, `[g`, `<leader>c` |
| go | `go` is on PATH | vim-go |
| git | `git` is on PATH | fugitive, gitgutter, GV, diffconflicts, `:Git` keys |
| fzf | `fzf` is on PATH | fzf.vim pickers |
| ctags | Universal Ctags is on PATH | gutentags, Tagbar |
| nerd | `g:vimspire_nerd_font` is 1 | Icons and powerline separators |
| ale | `g:vimspire_ale` is 1 | ALE linting and fixing |
| debug | `g:vimspire_debug` is 1 | vimspector and its keys |

coc.nvim also needs its plugin installed. `:Vimspire doctor` shows each gate as on or off.

## Configuration

Set flags in `~/.vim/local/before.vim`. Vimspire keeps any value you set there.
Flags are read at startup, and `:Vimspire reload` re-reads them, but plugin
changes need a restart. Put your own mappings and autocommands in `after.vim`,
with a comment for each mapping, and do not reuse a key that `:Vimspire keys`
lists. Example:

```vim
" ~/.vim/local/before.vim
let g:vimspire_ale     = 1
let g:vimspire_runners = {'python': {'run': 'python3.12 {fp}'}}
```

Per-OS files in `~/.vim/local/os/` set defaults only. `before.vim` loads them
first and then reads your settings, so a value you set in `before.vim` wins over
them.

| Flag | Default | Effect |
|---|---|---|
| `g:vimspire_theme` | `catppuccin_mocha` | Colourscheme. `$VIMSPIRE_THEME` sets the default. |
| `g:vimspire_clipboard` | `'auto'` | `'auto'`, `'mirror'`, or `'none'`. See [Clipboard](#clipboard). |
| `g:vimspire_nerd_font` | `1` | Icons and powerline separators |
| `g:vimspire_ale` | `0` | ALE linting and fixing |
| `g:vimspire_debug` | `0` | vimspector, and startup messages |
| `g:vimspire_format_on_save` | `0` | Format with coc on save |
| `g:vimspire_strip_whitespace` | `1` | Remove trailing spaces on save |
| `g:vimspire_session_autoload` | `0` | Reopen the last session at startup |
| `g:vimspire_tmux_rename` | `1` | Name the tmux window after the file |
| `g:vimspire_ctags` | `'ctags'` | Ctags executable |
| `g:vimspire_root_markers` | VCS and project files | What marks a project root |
| `g:vimspire_runners` | `{}` | F5–F8 overrides, by filetype. An entry replaces the default for that filetype. |
| `g:vimspire_big_file` | `500 * 1024` | Above this size, context, matchup, gitgutter, and coc turn off |
| `g:vimspire_huge_file` | `10 * 1024 * 1024` | Above this size, swap and undo
also turn off, along with wrap, the cursor line, and relative numbers |
| `g:vimspire_slow_ms` | `150` | Startup time above which `:Vimspire doctor` warns |

Themes: `catppuccin_mocha`, `catppuccin_macchiato`, `catppuccin_frappe`, `catppuccin_latte`, `gruvbox`, `onedark`, `default`.

## Clipboard

Vimspire picks one mode at startup, in this order:

1. If `g:vimspire_clipboard` is `'none'`, the mode is **none**.
2. Unless the setting is `'mirror'`, Vim has `+clipboard`, and `$DISPLAY` is set or the platform is macOS, the mode is **system**. The `+` and `*` registers use Vim's own clipboard.
3. Otherwise the first tool found is used, in this order: `clip.exe` (WSL),
`pbcopy` (macOS), `wl-copy` (Wayland, which needs `$WAYLAND_DISPLAY`), then
`xclip` and `xsel` (X11, which need `$DISPLAY`). The mode is **mirror**.
4. Otherwise the mode is **none**, and yanks stay inside Vim.

To check your setup:

- `:Vimspire info` shows the selected mode.
- `:echo has('clipboard')` prints `1` when Vim has clipboard support compiled in.
- Yank with `<leader>yy` and paste into another application.

To force mirror mode, set `let g:vimspire_clipboard = 'mirror'` in
`before.vim`. Vimspire does not force it. On Linux the default is `'auto'`,
which uses `wl-copy` on a Wayland session with no `$DISPLAY`, and Vim's own
register when `$DISPLAY` is set and Vim has `+clipboard`.

**Wayland without XWayland:** Vim's `+` register talks to X11 only, so a
session with no `$DISPLAY` never gets system mode. Vimspire uses mirror mode
through `wl-copy` when it is installed, and none otherwise. `:Vimspire doctor`
warns when `wl-copy` is missing in this case.

**WSL:** under WSLg, Vim's own register is used, and pastes are usually quicker. Without
WSLg, yanks go through `clip.exe`, and each paste starts PowerShell. See
[Known limits](#known-limits).

Over SSH, the mode depends on what the remote machine has. `ssh -X` with a Vim that has clipboard support gives system mode. Without forwarding, your local clipboard is not reached. Vimspire does not use OSC 52.

## Commands

| Command | Purpose |
|---|---|
| `:Vimspire doctor` | Missing tools and which features are on or off |
| `:Vimspire keys` | Every binding and its description |
| `:Vimspire info` | Versions, clipboard mode, theme, and tools |
| `:Vimspire timing` | Startup time |
| `:Vimspire lint` | Check this vimrc with vint |
| `:Vimspire reload` | Re-read the vimrc and its flags. Plugin changes need a
restart. |
| `:Vimspire clean` | Close saved buffers that no window shows |
| `:Vimspire root` | Move to the project root |
| `:Vimspire lock` | Pin plugin commits to `~/.vim/plugin-lock.vim` |
| `:Vimspire restore` | Check out the pinned commits |

`:Vimspire help` lists these inside Vim. The older names still work: `:VimInfo`, `:LintConfig`, `:CleanBuffers`, `:ProjectRoot`, and `:ReloadConfig`.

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
| `a`, `x` | ALE and debugger, when enabled |

Other keys:

- `F5`–`F8` run, compile, build, and test.
- `F1`–`F4` and `F10`–`F12` belong to the debugger, which needs `g:vimspire_debug`.
- `Ctrl-h/j/k/l` move between Vim windows and tmux panes.
- `Ctrl-\` toggles the terminal.
- `]b` and `[b` step through file buffers. `]g` and `[g` step through coc
diagnostics. `]h` and `[h` step through git hunks, when git is on PATH.
- `gd`, `gy`, `gi`, `gr`, and `K` are coc navigation and hover.
- `jk` or `kj` leave insert mode. `Alt-j` and `Alt-k` move lines.

`:Vimspire keys` lists every binding, including buffer-local ones. It does not
list mappings from `after.vim` or from plugins.

## Troubleshooting

| Symptom | Check |
|---|---|
| Errors at startup | `:messages` |
| A feature does nothing | `:Vimspire doctor` lists missing tools and closed gates |
| Flags in `before.vim` do nothing | The file must be at `~/.vim/local/before.vim`. Check with `ls ~/.vim/local/`. |
| `gd` does nothing | Run `:CocInfo`, then confirm the language server is installed |
| A key runs the wrong thing | `:Vimspire doctor` warns about keys declared twice |
| Yanks do not reach other apps | `:echo has('clipboard')`, then `:Vimspire info`. Install `wl-clipboard` (Wayland) or `xclip` (X11). Set `g:vimspire_clipboard = 'mirror'` only if Vim's own register does not reach your apps. |
| `<leader>y` keys are missing | No clipboard mode was found. `:Vimspire info` shows the mode. |
| A plugin change does nothing | Restart Vim. `:Vimspire reload` does not load plugins. |
| `:MarkdownPreview` fails | Run `npm install` in `~/.vim/plugged/markdown-preview.nvim/app`. `:Vimspire doctor` lists this step while it is pending. |
| A key from `after.vim` is missing from `:Vimspire keys` | Expected. See [Known limits](#known-limits). |
| Native Windows stops with a message | Run Vim inside WSL. |
| F5 says no run command | Add the filetype to `g:vimspire_runners` |

## Known limits

These are trade-offs and setup steps. Each item says what to do about it.

- **Clipboard on Wayland without `wl-copy`.** Install `wl-clipboard` and leave `g:vimspire_clipboard` at `'auto'`. On a Wayland session with no `$DISPLAY`, `'auto'` uses `wl-copy`. Set `'mirror'` only if Vim's `+` register does not reliably reach your other apps. `:Vimspire doctor` warns when `wl-copy` is missing. See [Clipboard](#clipboard).
- **WSL paste is slow.** Each paste starts PowerShell to read the clipboard, and copying out is fast. Accept it. Under WSLg, Vim's own register is used by default and is often quicker, so remove `'mirror'` from `before.vim` if you set it. `:Vimspire doctor` notes the PowerShell path.
- **Native Windows is not supported.** Run Vim inside WSL. On native Windows, the vimrc stops early with a message.
- **Plugin changes need a restart.** Restart Vim after `:PlugInstall` and after any change to the plugin table. `:Vimspire reload` re-reads settings only.
- **Missing tools switch features off.** Install only the optional tools for the features you use. `:Vimspire doctor` lists what is off and why.
- **Mappings in `after.vim` are plain Vim mappings.** They do not appear in `:Vimspire keys`, and they skip the duplicate-key check. Keep a comment for each one in `after.vim`, and do not reuse a key that `:Vimspire keys` lists.
- **The duplicate-key check covers Vimspire's own bindings only.** Plugin mappings are not checked, so a clean `:Vimspire doctor` does not rule out a clash. When you add a plugin, check its mappings against `:Vimspire keys` yourself.
- **Large files** (over `g:vimspire_big_file`, 500 KB by default) lose context, matchup, gitgutter, and coc. Over `g:vimspire_huge_file`, 10 MB by default, swap and undo are also off. Keep the defaults. Raise the thresholds in `before.vim` only if the shutoffs get in the way and your machine handles larger files comfortably.
- **Tags skip coc's languages.** When coc is installed and Node.js is present, gutentags leaves these untagged: Python, JavaScript, and TypeScript (with their JSX and TSX variants) always, and Go, Rust, and C-family only when their language server is on PATH. Keep the defaults, so tags and coc do not cover the same languages. Edit `s:coc_servers` in `.vimrc` only if you want tags for a language coc handles. That edit also changes which coc extensions get installed.
- **Markdown preview needs its npm step.** vim-plug runs `npm install` in `~/.vim/plugged/markdown-preview.nvim/app` after `:PlugInstall`. If that fails, run it by hand. `:Vimspire doctor` reports the step while it is pending. Skip it if you do not use `:MarkdownPreview`.
- **`]e` and `[e`** move lines (vim-unimpaired), so they are not diagnostics.
Use `]g` and `[g` for diagnostics, which need coc.
