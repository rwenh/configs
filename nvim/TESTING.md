# Testing

This config is checked in four layers. Each layer proves something different, and none proves the rest. Read the
last section before you rely on a result.

| Layer | Command | Needs | What it proves |
|---|---|---|---|
| Static | `sh scripts/check.sh` | StyLua, luacheck, Neovim 0.13+ | Formatting,
lint, every Lua file parses, 88 unit tests, module graph, docs and lock
agreement, generated tables, module-size budget |
| Startup smoke | `nvim --headless -u scripts/startup_smoke.lua` | network on first run | The real `init.lua` starts with every plugin spec registered |
| Runtime probes | `sh scripts/runtime.sh` | the tools each probe names (see below) | Language servers attach and answer, formatters change buffers, `%` matches, no keymap is set from two config files |
| Manual | in your own terminal | your machine | Everything the sandbox cannot show: colours, fonts, clipboard, real projects, debuggers |

## Runtime probes

`scripts/runtime.sh` restores the locked plugins on the first run, into `$RUNTIME_DATA` (default
`$RUNTIME_WORK/data`), then runs each probe in `scripts/runtime/`. A probe whose tool is not on PATH reports
SKIP. Any FAIL makes the script exit non-zero. Environment variables: `NVIM` (binary), `RUNTIME_WORK` (scratch
directory), `RUNTIME_DATA` (reuse an existing plugin directory).

| Probe | Tools it needs | What it checks |
|---|---|---|
| startup smoke | none beyond nvim | every plugin spec registers |
| `lsp_probe.lua` | `basedpyright-langserver`, `tsc` with TypeScript 5
(typescript-tools needs `tsserver.js`, which TypeScript 7 lacks; the probe SKIPs
without it) | the server attaches, go-to-definition lands on the right line,
Python reports a type error |
| `format_probe.lua` | `black`, `prettier`, `stylua` | conform changes the buffer for Python, TypeScript, JSON, Markdown and Lua |
| `matchup_probe.lua` | none beyond nvim | `%` jumps from `if` to `end` and across parentheses, through vim-matchup |
| `keymap_trace.lua` | none beyond nvim | opens one file per supported filetype and checks that no mapping is set from two config files in the same scope, and that no lazy.nvim key is declared by two plugins |

Each probe writes `PASS`, `FAIL`, `SKIP` and `INFO` lines plus a `RESULT` line. `scripts/runtime/common.lua`
holds the reporter. To add a probe, call `common.lua` the same way and add one `probe` line to `runtime.sh`.

### What the runtime layer does not cover

- DAP sessions, test runners, and the run keys for each language
- Mason installs (the sandbox could not load Mason's registry through GitHub's API)
- Terminal rendering, clipboard, and Kitty integration
- Platforms other than Linux (the README names macOS and WSL)
- Real projects. The fixtures are one-file projects
- Startup time under a full day of use

## Last recorded run

Sandbox, Linux, Neovim 0.13.0 (the latest stable release, which Arch packages),
tree-sitter-cli 0.26.1, TypeScript 5.9.3, basedpyright, black, prettier, stylua
2.6.0, luacheck 0.23.0 (run under Neovim with a small lfs shim), fd-find. Run
2026-12-22 after the move to 0.13.

- `sh scripts/check.sh` exits 0, and the unit tests report 90 passed.
- `sh scripts/runtime.sh` reports no failures: startup smoke, LSP (python and typescript), formatters, matchup, treesitter (highlighting, indent, text objects, selection, toggle), keymaps.
- Keymap trace: 2822 registrations across 1992 distinct mappings, no conflicts.
- Global keymap diff against the pre-migration snapshot: only this migration's keys, plus Neovim's own defaults (`grx`, `[n`/`]n`, `an`/`in`). `]c`, `[c`, `]a` and `[a` are not overridden globally.
- Kulala prompts for a license token when the tree-sitter CLI is present. `runtime.sh` sets a placeholder, because headless runs have no terminal and the prompt loops otherwise.
- The gitcommit parser could not be built with `tree-sitter build` in the sandbox (the compiler was killed). It was built with gcc and placed by hand. A normal machine should build it through the CLI.
- An earlier run on 0.12.2 counted 613 keymap registrations. That version is no longer supported, and the config refuses to start on it, so the figure is not carried forward.
 
Before the formatter fix, format-on-save failed for every filetype whose entry in `formatters_by_ft` was a bare
string. The format probe was written to catch that class of error.

