# Testing

This config is checked in four layers. Each layer proves something different, and none proves the rest. Read the
last section before you rely on a result.

| Layer | Command | Needs | What it proves |
|---|---|---|---|
| Static | `sh scripts/check.sh` | StyLua, luacheck, nvim 0.11+ | Formatting,
lint, every Lua file parses, 79 unit tests, module graph, docs and lock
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

Sandbox, Linux, Neovim 0.11.4, TypeScript 5.9.3, basedpyright, black, prettier,
stylua 2.6.0, luacheck 0.23.0, fd-find. Run 2026-12-22 after the audit fixes.
Run again after any change to a language module, the LSP setup, or the formatter
table.

- static: all checks pass (`sh scripts/check.sh`, exit 0), including the size budget
- runtime: startup smoke, LSP (python and typescript), formatters (5 filetypes), matchup (2 checks) and keymaps all pass
- keymap trace: 2928 registrations across 2038 distinct mappings, no conflicts. The earlier figure (2107 from 2997) came from a machine with more language tools installed, so the count moves with the tools present.
- with TypeScript 7 installed, the LSP probe reports SKIP and the config leaves typescript-tools off with a notice. It does not fail.
- with `fd` absent, opening a Python buffer shows one notice and no error.

Before the formatter fix, format-on-save failed for every filetype whose entry in `formatters_by_ft` was a bare
string. The format probe was written to catch that class of error.

