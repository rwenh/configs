# Complexity

The numbers below were measured in the sandbox on Linux with Neovim 0.11.4. They are a baseline for judging
growth, not a promise about any machine.

## Size

- Lua modules under `lua/`: 87, 17,175 lines in total
- Plugins locked in `lazy-lock.json`: 117
- Plugins loaded eagerly at startup: 7 of 117
- Repo modules loaded at startup: 44
- Startup, wall-clock, headless, median of 7 runs: 79 ms (bare `nvim -u NONE`: 7 ms)
- Distinct runtime mappings: 2107 (2997 registrations) across 30 sample filetypes
- Flags with a documented effect: 58

## Budget

`scripts/check_size.lua` fails when any module under `lua/` passes 500 lines. The largest module is
`lua/config/keymaps.lua` at 495 lines, so it is at the limit now. Any change that grows it must split it first.

## Hot spots and the split plan

These modules are the most likely to become hard to change. None of these splits is done. Each needs its own
change, and the keymap and LSP probes should run before and after.

| Module | Lines | Why it is a hot spot | Proposed split |
|---|---|---|---|
| `lua/config/keymaps.lua` | 495 | every global key lives here, by domain | `config/keymaps/` with one file per domain (windows, buffers, search, git, diagnostics), loaded in the same order |
| `lua/plugins/ui.lua` | 459 | statusline, tabline, terminal and dashboard in one spec | one spec file per UI part |
| `lua/config/commands.lua` | 434 | user commands for every domain | group by domain, as the keymap split does |
| `lua/plugins/editor.lua` | 415 | telescope, the file tree and the editor helpers | telescope in its own file |
| `lua/lang/jvm/java.lua`, `lua/lang/scripting/python.lua` | 412, 374 | large, but cohesive per language | leave until a second language needs the same logic |

## Not worth doing yet

- A generic per-language framework. The language modules differ enough that a framework would add indirection
  before it removed duplication. The shared helpers that did repeat are now in `util/fs`, `util/path` and
  `core/flags`.
- A shared `doctor` helper. The three `doctor` functions report different facts for different tools.
