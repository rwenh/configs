-- lua/core/flags_core.lua — escape hatches for the editor itself: display, LSP, DAP and tasks.
--
-- One part of the flag registry. core/flags.lua reads both parts in order and assembles M.list from them, so the
-- order of entries here is the order the docs and the health report show. Add an entry in its group.

---@type FlagSpec[]
return {
  -- ── Core display & behaviour ────────────────────────────────────────────────
  {
    group = "Core display & behaviour",
    name = "disable_highlight_overrides",
    type = "boolean",
    default = "false",
    effect = "Skip all highlight overrides",
  },
  {
    group = "Core display & behaviour",
    name = "disable_tint",
    type = "boolean",
    default = "false",
    effect = "Disable tint.nvim inactive-window dimming",
  },
  {
    group = "Core display & behaviour",
    name = "disable_smear_cursor",
    type = "boolean",
    default = "false",
    effect = "Disable smear-cursor (re-enables mini.animate's cursor animation)",
  },
  {
    group = "Core display & behaviour",
    name = "disable_mini_pairs",
    type = "boolean",
    default = "false",
    effect = "Disable mini.pairs auto-close brackets",
  },
  {
    group = "Core display & behaviour",
    name = "disable_autoformat",
    type = "boolean",
    default = "false",
    effect = "Disable format-on-save globally (`:ToggleAutoformat` flips it live)",
  },
  {
    group = "Core display & behaviour",
    name = "disable_treesitter_folds",
    type = "boolean",
    default = "false",
    effect = "Use indent folding instead of treesitter",
  },
  {
    group = "Core display & behaviour",
    name = "large_file_bytes",
    type = "number",
    default = "512000",
    effect = "Size in bytes above which buffers drop treesitter, folds, syntax and LSP-heavy features (default 500 KB)",
  },
  {
    group = "Core display & behaviour",
    name = "disable_trim_whitespace",
    type = "boolean",
    default = "false",
    effect = "Don't trim trailing whitespace on save (per buffer: `vim.b.disable_trim_whitespace`)",
  },
  {
    group = "Core display & behaviour",
    name = "disable_theme_autoswitch",
    type = "boolean",
    default = "false",
    effect = "Don't flip dark/light at `day_start`/`day_end` (startup choice only)",
  },
  {
    group = "Core display & behaviour",
    name = "theme_option_patches",
    type = "table",
    default = "nil",
    effect = 'Per-theme option patches, e.g. `{ tokyonight = { background = "dark" } }`',
  },
  {
    group = "Core display & behaviour",
    name = "icon_overrides",
    type = "table",
    default = "nil",
    effect = 'Override icon groups, e.g. `{ kinds = { Function = "ƒ" } }`',
  },
  {
    group = "Core display & behaviour",
    name = "auto_cd_root",
    type = "boolean",
    default = "false",
    effect = "Auto-cd to project root on `BufEnter`",
  },
  {
    group = "Core display & behaviour",
    name = "runner_autosave",
    type = "boolean",
    default = "true",
    effect = "Auto-save before running a file with the runner",
  },
  {
    group = "Core display & behaviour",
    name = "disable_project_configs",
    type = "boolean",
    default = "false",
    effect = "Never load per-project Lua files (`.lspconfig.lua`, `.nvim-dap.lua`, `.overseer.lua`); otherwise they load only after you `:trust` them",
  },
  {
    group = "Core display & behaviour",
    name = "spell_wordlist",
    type = "string",
    default = "nil",
    effect = "Path to a personal spell file",
  },
  {
    group = "Core display & behaviour",
    name = "filetype_options",
    type = "table",
    default = "nil",
    effect = 'Per-filetype option overrides, e.g. `{ rust = { colorcolumn = "100" } }`',
  },

  -- ── LSP & formatting ────────────────────────────────────────────────────────
  {
    group = "LSP & formatting",
    name = "format_timeout_ms",
    type = "number",
    default = "3000",
    effect = "Global format timeout (ms)",
  },
  {
    group = "LSP & formatting",
    name = "format_timeout_by_ft",
    type = "table",
    default = "{}",
    effect = "Per-filetype timeout, e.g. `{ python = 5000, cpp = 4000 }`",
  },
  {
    group = "LSP & formatting",
    name = "enable_pylint",
    type = "boolean",
    default = "false",
    effect = "Opt-in pylint alongside ruff",
  },
  {
    group = "LSP & formatting",
    name = "lsp_on_attach_overrides",
    type = "table",
    default = "nil",
    effect = "Per-server on_attach overrides, e.g. `{ lua_ls = function(c, b) end }`",
  },
  {
    group = "LSP & formatting",
    name = "completion_sources_by_ft",
    type = "table",
    default = "nil",
    effect = 'Per-filetype blink.cmp sources, e.g. `{ sql = { "lsp", "dadbod", "buffer" } }` (SQL defaults to dadbod)',
  },
  {
    group = "LSP & formatting",
    name = "debugpy_python",
    type = "string",
    default = "nil",
    effect = "Pin the Python interpreter for debugpy. It is probed for `import debugpy`; if the probe fails, auto-detection continues",
  },
  {
    group = "LSP & formatting",
    name = "ts_import_preference",
    type = "string",
    default = '"non-relative"',
    effect = "TypeScript import module-specifier preference",
  },

  -- ── DAP & testing ───────────────────────────────────────────────────────────
  {
    group = "DAP & testing",
    name = "dap_bp_autosave_ms",
    type = "number",
    default = "60000",
    effect = "DAP breakpoint autosave interval (ms); `0` disables",
  },
  {
    group = "DAP & testing",
    name = "neotest_concurrency",
    type = "number",
    default = "4",
    effect = "Parallel test-suite concurrency (`<leader>'P`)",
  },

  -- ── Task runner & workflow ──────────────────────────────────────────────────
  {
    group = "Task runner & workflow",
    name = "mason_install_timeout_ms",
    type = "number",
    default = "120000",
    effect = "Stall limit for `:MasonInstallAll` (ms): reported when no package finishes for this long",
  },
  {
    group = "Task runner & workflow",
    name = "mason_extras",
    type = "table",
    default = "nil",
    effect = "Extra Mason packages appended to the extras list",
  },
  {
    group = "Task runner & workflow",
    name = "overseer_auto_scroll",
    type = "boolean",
    default = "true",
    effect = "Auto-scroll Overseer task output",
  },
  {
    group = "Task runner & workflow",
    name = "terminal_tui_programs",
    type = "table",
    default = "nil",
    effect = "Extra full-screen programs that keep their own `<Esc>` (lazygit, htop, yazi… are built in)",
  },
}
