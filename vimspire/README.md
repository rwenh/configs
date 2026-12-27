# Vimspire

A generic Vim configuration in one file (`.vimrc`), with two small hook files for your own machine settings. Each feature loads only when the tool it needs is installed, so a bare machine starts cleanly and a fully equipped one gets its features. ALE and the debugger stay off until you set their flags.

> **Status:** Tested in Vim 9.1 on Linux, headless: startup prints no messages and `:Vimspire doctor` reports no problems. Sticky context was also checked in tmux. Not yet tested: interactive coc use, desktop clipboard, SSH, WSL and macOS. If something fails, run `:messages` and note the first error and its line number.

## Quick start

You need Vim 8.2 or newer (9.0+ recommended; tested on 9.1), git and curl. Icons need a Nerd Font; on WSL, install it on Windows and select it in your terminal profile.

1. Copy `.vimrc` to `~/.vimrc`.
2. Create the hook folder and copy the two hooks into it, from the project folder:

   ```bash
   mkdir -p ~/.vim/local
   cp before.vim after.vim ~/.vim/local/
   ```

3. Open Vim, run `:PlugInstall`, then restart Vim.
4. Check the setup with `:Vimspire doctor` (missing tools and closed gates) and `:Vimspire info` (versions, clipboard mode, theme).
5. Try it: `gd` on a definition (needs Node.js and a language server), `F5` in a runnable file, and `<leader>yy` on a line, then paste into another app.

Coc installs its extensions on the first start after `:PlugInstall`. If `gd` still does nothing after a restart, see [Troubleshooting](#troubleshooting).

## Optional tools

Each tool enables one feature. Install only the ones you use; `:Vimspire doctor` shows what is missing.

| Tool | Enables |
|---|---|
| Node.js and npm | coc.nvim language servers, Markdown preview |
| Universal Ctags | Tags and Tagbar |
| ripgrep | `:Rg`, and a faster `grep` (plain grep otherwise) |
| fzf and bat | fzf pickers and previews |
| Go | Go tooling |
| tmux | Window names and pane navigation |
| vint | `:Vimspire lint` |
| A clipboard tool | Yanks reach other apps (see [Clipboard](#clipboard)) |

```bash
# Arch / EndeavourOS
sudo pacman -S --needed git curl nodejs npm ripgrep fzf bat ctags wl-clipboard xclip

# Debian / Ubuntu (bat installs as batcat; symlink it to bat)
sudo apt install git curl nodejs npm ripgrep fzf bat universal-ctags wl-clipboard xclip

# macOS (pbcopy is built in)
brew install git node ripgrep fzf bat universal-ctags
```

Use `wl-clipboard` on Wayland and `xclip` on X11. Confirm that Ctags is Universal Ctags with `ctags --version`.

## Platforms

| Platform | Status | Clipboard |
|---|---|---|
| Linux | Tested, headless | Wayland or X11 tools, or Vim's own register |
| WSL | Untested | `clip.exe`, or Vim's own register under WSLg |
| macOS | Untested | `pbcopy`, or Vim's own register |
| Native Windows | Not supported | None |

Native Windows Vim reads `_vimrc` and `vimfiles`, not `~/.vimrc` and `~/.vim`. The vimrc stops early with a message there, so run Vim inside WSL instead.

## Files

The project is one flat folder. Each file goes to one place:

```
vimspire/
├── .vimrc       -> ~/.vimrc                 the configuration, unchanged
├── before.vim   -> ~/.vim/local/before.vim  hook 1: your flags and per-platform settings
├── after.vim    -> ~/.vim/local/after.vim   hook 2: your mappings and autocommands
├── smoke.sh     headless check of a fresh install (see Tests)
└── README.md    this file
```

Vimspire also creates `~/.vim/{swap,backup,undo,tags,sessions,db_ui}` on start, `~/.vim/autoload/plug.vim` and `~/.vim/plugged/` on first start (vim-plug), and `~/.vim/plugin-lock.vim` when you run `:Vimspire lock`.

## Configuration

Set flags in `~/.vim/local/before.vim`. Vimspire keeps any value you set there. Flags are read at startup. `:Vimspire reload` re-reads them, but plugin changes need a restart.

```vim
" ~/.vim/local/before.vim
let g:vimspire_ale     = 1
let g:vimspire_runners = {'python': {'run': 'python3.12 {fp}'}}
```

Put your own mappings and autocommands in `after.vim`. Comment each mapping, and do not reuse a key that `:Vimspire keys` lists.

Platform-specific settings go in `before.vim`, guarded by `g:vimspire_os`. Vimspire sets it in section 0, before `before.vim` is read, to `'linux'`, `'wsl'`, `'macos'` or `'other'`. Set it with `vim --cmd` to override. `before.vim` has commented WSL and macOS examples.

**Upgrading from the per-OS files:** `~/.vim/local/os/` is no longer read. Move its settings into `before.vim`, then delete the folder. `:Vimspire doctor` warns while it exists.

| Flag | Default | Effect |
|---|---|---|
| `g:vimspire_theme` | `catppuccin_mocha` | Colourscheme; `$VIMSPIRE_THEME` sets the default. Also `catppuccin_macchiato`, `catppuccin_frappe`, `catppuccin_latte`, `gruvbox`, `onedark`, `default`. |
| `g:vimspire_clipboard` | `'auto'` | `'auto'`, `'mirror'` or `'none'`. See [Clipboard](#clipboard). |
| `g:vimspire_nerd_font` | `1` | Icons and powerline separators |
| `g:vimspire_ale` | `0` | ALE linting and fixing |
| `g:vimspire_debug` | `0` | vimspector and its keys; also shows the startup time |
| `g:vimspire_format_on_save` | `0` | Format with coc on save |
| `g:vimspire_strip_whitespace` | `1` | Remove trailing spaces on save |
| `g:vimspire_session_autoload` | `0` | Reopen the last session at startup |
| `g:vimspire_tmux_rename` | `1` | Name the tmux window after the file |
| `g:vimspire_ctags` | `'ctags'` | Ctags executable |
| `g:vimspire_root_markers` | VCS and project files | What marks a project root |
| `g:vimspire_runners` | `{}` | F5–F8 overrides by filetype; an entry replaces the default for that filetype |
| `g:vimspire_big_file` | `500 * 1024` | Above this size, context, matchup, gitgutter and coc turn off |
| `g:vimspire_huge_file` | `10 * 1024 * 1024` | Above this size, swap and undo also turn off, along with wrap, the cursor line and relative numbers |
| `g:vimspire_slow_ms` | `150` | Startup time above which `:Vimspire doctor` warns |
| `g:vimspire_os` | detected | Platform, as described above |

## Clipboard

Vimspire picks one mode at startup:

1. If `g:vimspire_clipboard` is `'none'`, the mode is **none**.
2. Otherwise, if the setting is not `'mirror'`, Vim has `+clipboard`, and `$DISPLAY` is set (or the platform is macOS), the mode is **system**. The `+` and `*` registers use Vim's own clipboard.
3. Otherwise, the first tool found is used: `clip.exe` (WSL), `pbcopy` (macOS), `wl-copy` (needs `$WAYLAND_DISPLAY`), or `xclip` and `xsel` (need `$DISPLAY`). The mode is **mirror**.
4. Otherwise the mode is **none**, and yanks stay inside Vim.

Check it with `:Vimspire info` (the mode), `:echo has('clipboard')` (prints `1` when Vim has clipboard support), and a `<leader>yy` yank pasted into another app.

- **Wayland without XWayland:** Vim's `+` register talks only to X11, so system mode never applies without `$DISPLAY`. Vimspire uses mirror mode through `wl-copy` if it is installed, and none otherwise.
- **WSL (untested):** under WSLg with `+clipboard`, Vim's own register is used, so pastes do not start PowerShell. Without WSLg, yanks go through `clip.exe`, and each paste starts PowerShell.
- **SSH (untested):** `ssh -X` with a Vim that has clipboard support gives system mode. Without forwarding, your local clipboard is not reached. Vimspire does not use OSC 52.

Set `let g:vimspire_clipboard = 'mirror'` in `before.vim` only if Vim's own register does not reliably reach your other apps.

## Keys and commands

| Command | Purpose |
|---|---|
| `:Vimspire doctor` | Missing tools, closed gates and warnings |
| `:Vimspire keys` | Every binding and its description (not `after.vim` or plugin mappings) |
| `:Vimspire info` | Versions, clipboard mode, theme and tools |
| `:Vimspire timing` | Startup time |
| `:Vimspire lint` | Lint this vimrc with vint |
| `:Vimspire reload` | Re-read the vimrc and its flags |
| `:Vimspire clean` | Close saved buffers that no window shows |
| `:Vimspire root` | Move to the project root |
| `:Vimspire lock` | Pin plugin commits to `~/.vim/plugin-lock.vim` |
| `:Vimspire restore` | Check out the pinned commits |

`:Vimspire help` lists these inside Vim. The older names still work: `:VimInfo`, `:LintConfig`, `:CleanBuffers`, `:ProjectRoot` and `:ReloadConfig`.

Space is the leader. Pause after pressing it and which-key shows the groups:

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

- `F5`–`F8`: run, compile, build, test.
- `F1`–`F4` and `F10`–`F12`: the debugger, when `g:vimspire_debug` is 1.
- `Ctrl-h/j/k/l`: move between Vim windows and tmux panes. `Ctrl-\`: toggle the terminal.
- `]b` and `[b`: file buffers. `]g` and `[g`: coc diagnostics. `]h` and `[h`: git hunks.
- `gd`, `gy`, `gi`, `gr`, `K`: coc navigation and hover.
- `jk` or `kj`: leave insert mode. `Alt-j` and `Alt-k`: move lines. `]e` and `[e` also move lines (vim-unimpaired), so use `]g` and `[g` for diagnostics.
- `H` and `zt` account for the sticky header, because context.vim remaps them. To keep Vim's own, set `let g:context_add_mappings = 0` in `before.vim`.

## Tests

`smoke.sh` checks a fresh install headlessly. It confirms that startup prints no messages of its own, that every declared plugin installs, that no key is declared twice, that context.vim reads its blacklists, and that sticky context is off in a big buffer and on in a small one. It begins by printing your Vim version, which helps when you report a failure.

Run it from the project folder:

```bash
cd /path/to/vimspire
./smoke.sh                  # tests the .vimrc in this folder
./smoke.sh path/to/.vimrc   # tests another .vimrc
```

- **Keep `smoke.sh` beside `.vimrc`, `before.vim` and `after.vim`.** It finds them from its own location, so `bash /path/to/vimspire/smoke.sh` works from any directory. If they are missing, it stops with a message before changing anything.
- **Startup messages:** the check compares startup messages with those of a plain `vim -u NONE` start, and ignores Vim's own `Messages maintainer:` line. Any other line it lists was printed by your vimrc or a plugin.
- **Cleanup:** the script builds a throwaway `HOME` in a temporary folder, so your `~/.vim` and the project folder are not changed. It deletes that folder when it exits, even if a check fails.
- **Needs** network access (to clone vim-plug and run `:PlugInstall`), git, curl and Vim 8.2+. The script checks for them first. The sticky-context check needs tmux and is skipped without it. It was run with Vim 9.1.

## Troubleshooting

| Symptom | Fix |
|---|---|
| Errors at startup | Run `:messages` |
| A feature does nothing | Run `:Vimspire doctor` |
| Flags in `before.vim` do nothing | Check the file is at `~/.vim/local/before.vim` (`ls ~/.vim/local/`) |
| `~/.vim/local/os/` warning | Move its settings into `before.vim`, then delete the folder |
| `gd` does nothing | Run `:CocInfo`, then confirm the language server is installed |
| A key runs the wrong thing | `:Vimspire doctor` warns about keys declared twice |
| Yanks do not reach other apps | Run `:Vimspire info`; install `wl-clipboard` (Wayland) or `xclip` (X11). See [Clipboard](#clipboard). |
| `<leader>y` keys are missing | No clipboard mode was found; `:Vimspire info` shows the mode |
| A plugin change does nothing | Restart Vim. `:Vimspire reload` does not load plugins. |
| `:MarkdownPreview` fails | Run `npm install` in `~/.vim/plugged/markdown-preview.nvim/app`. Doctor lists this step while it is pending. |
| A key from `after.vim` is missing from `:Vimspire keys` | Expected; `after.vim` mappings are not listed |
| Native Windows stops with a message | Run Vim inside WSL |
| F5 says there is no run command | Add the filetype to `g:vimspire_runners` |
| `smoke: cannot find before.vim` | `smoke.sh` must sit in the vimspire folder, beside `before.vim` and `after.vim`. |
| `FAIL startup printed messages` | The indented lines were printed at startup by your vimrc or a plugin. Run `:messages` in Vim to find the source. |

## Known limits

- **WSL paste is untested and may be slow:** each paste starts PowerShell. Under WSLg, Vim's own register avoids that, so remove `'mirror'` from `before.vim` if you set it.
- **Tags skip coc's languages.** With coc and Node.js present, gutentags leaves Python, JavaScript and TypeScript untagged, and Go, Rust and C-family when their language server is on PATH. JSON, YAML, GraphQL, CSV, Markdown and plain text are never tagged. Keep the defaults so tags and coc do not overlap. Editing `s:coc_servers` in `.vimrc` also changes which coc extensions get installed.
- **Mappings in `after.vim`** are plain Vim mappings. They do not appear in `:Vimspire keys` and skip the duplicate-key check.
- **The duplicate-key check covers only Vimspire's own bindings.** When you add a plugin, check its mappings against `:Vimspire keys` yourself.
- **Markdown preview** needs its npm step, which vim-plug runs after `:PlugInstall`. If that fails, run it by hand. Skip it if you do not use `:MarkdownPreview`.

## How it works

`.vimrc` has 13 sections, numbered 0 to 12, each with a banner. The load order is:

1. Section 0 detects the platform into `g:vimspire_os`, reads `before.vim` (hook 1), and gives each unset flag its default.
2. Sections 1 and 2 set up the keymap registry, which-key, and environment detection: platform, tools, clipboard, theme and databases.
3. Sections 3 to 5 set options, behaviour and plugin settings.
4. Section 6 declares the plugins whose gates are open, then calls `plug#end()`.
5. Sections 7 to 11 set filetypes, appearance, coc, keymaps and commands.
6. Section 12 reads `after.vim` (hook 2) and records startup time.

Plugins load through gates. A closed gate means the plugin is never declared, so it neither loads nor errors. `:Vimspire doctor` shows each gate as on or off, and coc.nvim also needs its plugin installed.

| Gate | Opens when | Enables |
|---|---|---|
| always | Always | Core plugins, editing aids, terminal, tests, REST, databases |
| node | `node` on PATH | Markdown preview |
| coc | `node` on PATH | coc.nvim, vim-snippets, and the coc keys: `gd`, `gy`, `gi`, `gr`, `K`, `]g`, `[g`, `<leader>c` |
| go | `go` on PATH | vim-go |
| git | `git` on PATH | fugitive, gitgutter, GV, diffconflicts, `:Git` keys |
| fzf | `fzf` on PATH | fzf.vim pickers |
| ctags | Universal Ctags on PATH | gutentags, Tagbar |
| nerd | `g:vimspire_nerd_font` is 1 | Icons and powerline separators |
| ale | `g:vimspire_ale` is 1 | ALE linting and fixing |
| debug | `g:vimspire_debug` is 1 | vimspector and its keys |
