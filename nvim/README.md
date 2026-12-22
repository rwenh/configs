# nvim-ide

A modular Neovim IDE: lazy-loaded, LSP-first, 20+ languages.

**Neovim 0.13+** (latest stable) · Linux and macOS · **v2.6.1**

- [MANIFEST.md](MANIFEST.md): identity, requirements, plugin dependencies, configuration flags
- [KEYMAPS.md](KEYMAPS.md): every key, by context

## What you get

- Per-language LSP, DAP, formatting, linting, tests, and a task runner.
- Lazy loading: a plugin loads on the event, command, filetype, or key that needs it.
- Guarded: missing tools are reported once, project configs need `:trust`, and multi-step changes roll back on failure.

## Install

Requirements are listed in [MANIFEST.md](MANIFEST.md#external-tools). There is no build step.

```bash
git clone https://github.com/rwenh/configs.git ~/dotfiles
ln -sfn ~/dotfiles/nvim ~/.config/nvim     # move any existing ~/.config/nvim aside first
nvim                                        # lazy.nvim installs the plugins; wait for 100%
```

Then, inside Neovim:

```vim
:MasonInstallAll     " LSP servers, DAP adapters, formatters, linters
:TSUpdate            " treesitter parsers
:checkhealth core    " expect no ERROR
:Lazy restore        " check out the locked commits (fresh clones)
:Lazy lock           " pin the plugin commits, then commit lazy-lock.json
```

On a slow network, raise `vim.g.mason_install_timeout_ms` in `init.lua` before the first launch.

## Use

Leader is `Space`. Start with these five:

| Key | Action |
|-----|--------|
| `<leader>ff` | find files |
| `<leader>fw` | live grep |
| `<leader>ee` | file explorer |
| `<leader>.g` | LazyGit |
| `F5` | debug, in a supported filetype |

- Theme: `lua/config/theme.lua`; `<leader>ut` toggles dark and light.

## Languages

| Language | LSP | DAP | Format | Lint | Test |
|----------|-----|-----|--------|------|------|
| Lua | lua_ls | — | stylua | — | — |
| Python | basedpyright | debugpy | black + isort | ruff (+ pylint opt-in) | pytest |
| Rust | rust-analyzer | codelldb | rustfmt | clippy | cargo test |
| Go | gopls | delve | goimports + gofumpt | staticcheck | go test |
| TypeScript / JavaScript | typescript-tools | pwa-node | prettier | eslint_d | vitest / jest |
| Java | jdtls | java-debug | jdtls built-in | — | JUnit |
| Kotlin | kotlin_language_server | kotlin-debug-adapter | ktlint | — | JUnit |
| Ruby | solargraph | rdbg | rubocop | rubocop | rspec |
| Elixir | elixir-ls (or NextLS) | elixir-ls | mix format | — | ExUnit |
| C / C++ | clangd | codelldb | clang-format | clang-tidy (C) | ctest |
| HTML | html-lsp | — | prettier | htmlhint¹ | — |
| CSS / SCSS | cssls + cssmodules_ls | — | prettier | stylelint¹ | — |
| SQL | sqls | — | sqlfmt | — | — |
| Markdown | — | — | prettier | — | — |
| Zig | zls | codelldb | zig fmt | — | zig build test |
| Fortran | fortls | — | fprettify | — | — |
| COBOL | —² | — | — | — | — |
| VHDL | vhdl_ls³ | — | vsg⁴ | — | ghdl |

¹ Only when a config file is found in the project root.
² No language server is wired. Compile and run with `cobc` (`<leader>cob`); `<leader>coc` checks syntax.
³ Not in Mason: `cargo install vhdl_ls`.
⁴ Formats a temporary copy with `vsg --fix -f`.

## Layout


```

init.lua                  entry point and load order
lua/core/                 bootstrap, lazy (plugin setup), flags (with flags_core and flags_project), health, reload
lua/config/               options, autocmds, keymaps, commands, theme, highlights, diagnostics, focus, dashboard
lua/plugins/              ui, editor, completion, treesitter, lsp, git, dap, test, advanced, hud, workflow;
                          registry.lua imports them with the language specs
lua/lang/                 one spec file per language (compiled/, scripting/, web/, jvm/, hdl/, data/, docs/),
                          plus helper modules (*_helpers.lua); core never requires it
lua/toolchain/            tool detection, LSP and Mason registries, runners, tasks, platform
lua/util/                 path, cache, format, secure, projconf, notify, icons,
snippets and other shared helpers
lazy-lock.json            pinned plugin commits
scripts/gen_docs.lua      regenerates the flags and plugins tables in MANIFEST.md from the sources
scripts/check.sh          runs every repository check; check_graph.lua and check_docs.lua hold the structure and docs checks
docs checks
scripts/check_size.lua    the 500-line module budget
scripts/runtime.sh        headless probes against the real config; fixtures and
probes live in scripts/runtime/
tests/run.lua             unit tests for the pure modules

```

## Verify

This repository has no CI workflow, so run the script before each commit.

`sh scripts/check.sh` runs every check that needs no plugin install and no network:

- StyLua at the version pinned in `.stylua-version`, and luacheck (`.luacheckrc`) for undefined globals and unused variables
- unit tests for the pure modules (`tests/run.lua`)
- `scripts/check_graph.lua`: every local require resolves, every spec file is registered, every `vim.g` read is registered, and core/ never requires lang/ or plugins/ (lang/ never requires plugins/)
- `scripts/check_docs.lua`: every KEYMAPS.md key is bound, lazy-lock.json matches the plugin specs by exact name, both ways
- the generated MANIFEST tables are current
- `scripts/check_size.lua`: no module under `lua/` is over 500 lines (see
complexity.md)

Startup smoke, which needs network for the first run: `nvim --headless -u scripts/startup_smoke.lua`. It starts the real `init.lua` with every plugin spec registered and nothing installed. `WRONG_FLAG=1` checks the wrong-type notice.

Runtime probes run the real config against language servers, formatters and the keymap table: `sh scripts/runtime.sh`. They skip what is not installed. TESTING.md says what they prove and what they do not.

In the editor, `:checkhealth core` reports the tools this config uses. Then open a file in each language you touched and run its build, run and test keys from KEYMAPS.md.

## Design

- One source per concern: `core/flags.lua` for escape hatches (read with
`flags.get(name)`, write with `flags.set`, never `vim.g` directly),
`toolchain/packages.lua` for the language-server registry (one row per server:
lspconfig name, Mason package, binary), `util/cache.lua` for every TTL and
file-signature cache, `util/projconf.lua` for the trust-gated per-project Lua
files, `util/limits.lua` for size limits, `toolchain/detect.lua` for version
detection.
- Project roots: a primary marker (`mix.exs`, `Cargo.toml`, `pyproject.toml`, `config/application.rb`, …) wins over a nearer `package.json` or `Makefile`. See the header of `util/path.lua`.
- `lua/lang/<group>/<language>.lua` holds each language's plugin spec and
keymaps. Helper modules beside it (`*_helpers.lua`) hold logic that needs no
plugin. Core requires neither `lang/` nor `plugins/`, and `lang/` never requires
`plugins/`; `scripts/check_graph.lua` enforces both.
- External programs run through `util/exec.lua` from an argv list, never
through a shell string. Values built from user input are escaped with
`shellescape` or `fnameescape` before they reach a shell.
- Notices go through `util/notify.lua` and carry a `[tag]` prefix, so a message names the module that raised it.
- Language keymaps are buffer-local, declared with `util/buf_keymap.lua` `keys()` in the language spec.
- Overseer templates come from the current project only, read through `util/project_templates.lua`.
- Large files (over 500 KB by default) drop treesitter, folds, syntax, and extra features.
- DAP adapters register on the first matching filetype.

## Troubleshooting

| Symptom | Fix |
|---------|-----|
| LSP does not attach; `gd` does nothing | `:MasonInstallAll`, then `:checkhealth lsp` and `:LspInfo`. A server missing from `PATH` is named once in a notice. |
| `:MasonInstallAll` stalls | raise `vim.g.mason_install_timeout_ms` (stall limit: time with no package finished) |
| Treesitter highlighting broken | `:TSUpdate` |
| Plugins drift after `:Lazy update` | `:Lazy lock`, then commit `lazy-lock.json` |
| Plugins do not load | remove `~/.local/share/nvim`, `~/.cache/nvim`, and `~/.local/state/nvim`; restart; then `:MasonInstallAll`, `:TSUpdate`, `:Lazy lock` |
| `<Esc>` leaves a full-screen program | add the program to `vim.g.terminal_tui_programs` |
| Wrong project root | set `vim.g.path_debug = true` and read the DEBUG notices |
| Java workspace is stale | delete `~/.local/share/nvim/jdtls-workspace/` and restart |
| `.http` files fail to load | install the tree-sitter CLI (`:checkhealth core` prints the command for your system) |
| Format silently does nothing | read the WARN notice; raise `vim.g.format_timeout_ms` or `vim.g.format_timeout_by_ft` |
| Neovim older than 0.13 | the config stops at startup with a message. Install the latest stable release (0.13), which Arch packages too, from your package manager, the release tarball or an AppImage; check with `nvim --version` |
| Treesitter parsers do not build | install `tree-sitter-cli` 0.26.1+ with your
package manager (not npm); `:checkhealth core` shows the version |
