-- lua/core/flags_project.lua — escape hatches for the project: roots and paths, UI extras and language settings.
--
-- One part of the flag registry. core/flags.lua reads both parts in order and assembles M.list from them, so the
-- order of entries here is the order the docs and the health report show. Add an entry in its group.

---@type FlagSpec[]
return {
  -- ── Project root & paths ────────────────────────────────────────────────────
  {
    group = "Project root & paths",
    name = "path_max_walk_depth",
    type = "number",
    default = "20",
    effect = "Upward-walk limit for root detection",
  },
  {
    group = "Project root & paths",
    name = "path_cache_ttl",
    type = "number",
    default = "30",
    effect = "Root-cache lifetime (seconds)",
  },
  {
    group = "Project root & paths",
    name = "path_debug",
    type = "boolean",
    default = "false",
    effect = "Log cwd fallbacks at DEBUG",
  },
  {
    group = "Project root & paths",
    name = "path_prefer_vcs",
    type = "boolean",
    default = "false",
    effect = "Prefer the `.git`/`.hg`/`.svn` root over a nearer `Makefile`/`package.json`",
  },
  {
    group = "Project root & paths",
    name = "path_ignore_dirs",
    type = "table",
    default = "nil",
    effect = "Extra directory names (exact match) to skip during the root walk",
  },
  {
    group = "Project root & paths",
    name = "cmake_build_dir",
    type = "string",
    default = '"build"',
    effect = "CMake build directory name (C/C++/CTest)",
  },
  {
    group = "Project root & paths",
    name = "lazy_cache_path",
    type = "string",
    default = "nil",
    effect = "Custom path for the offline lazy.nvim cache",
  },

  -- ── UI extras ───────────────────────────────────────────────────────────────
  {
    group = "UI extras",
    name = "symbol_usage_max_lines",
    type = "number",
    default = "2000",
    effect = "Disable symbol-usage.nvim above this line count",
  },
  {
    group = "UI extras",
    name = "force_mini_animate_scroll",
    type = "boolean",
    default = "false",
    effect = "Let mini.animate animate scrolling (neoscroll owns scrolling by default)",
  },
  {
    group = "UI extras",
    name = "octo_timeout_ms",
    type = "number",
    default = "10000",
    effect = "Octo.nvim request timeout (ms)",
  },

  -- ── Language-specific ───────────────────────────────────────────────────────
  {
    group = "Language-specific",
    name = "disable_vsg_format",
    type = "boolean",
    default = "false",
    effect = "Disable the vsg VHDL formatter",
  },
  {
    group = "Language-specific",
    name = "elixir_use_nextls",
    type = "boolean",
    default = "false",
    effect = "Use NextLS instead of elixir-ls (needs the `nextls` binary)",
  },
  {
    group = "Language-specific",
    name = "nextls_bin",
    type = "string",
    default = '"nextls"',
    effect = "Path to the NextLS binary",
  },
  {
    group = "Language-specific",
    name = "kotlin_spring_cache_ttl",
    type = "number",
    default = "300",
    effect = "Spring Boot detection cache TTL (seconds; `0` = no cache)",
  },
  {
    group = "Language-specific",
    name = "jdtls_heap_mb",
    type = "number",
    default = "1024",
    effect = "Initial heap for the jdtls JVM (`-Xms`), in MB",
  },
  {
    group = "Language-specific",
    name = "python_venv_auto_refresh",
    type = "boolean",
    default = "true",
    effect = "Auto-activate the cached venv for a project when a Python buffer opens (venv-selector `cached_venv_automatic_activation`); `false` turns it off",
  },
  {
    group = "Language-specific",
    name = "python_probe_timeout_ms",
    type = "number",
    default = "4000",
    effect = "Timeout for each interpreter probe (`import debugpy`), in ms",
  },
  {
    group = "Language-specific",
    name = "python_probe_ttl",
    type = "number",
    default = "120",
    effect = "Seconds a verified debugpy interpreter, or a miss, is cached per project root",
  },
  {
    group = "Language-specific",
    name = "python_docstring_style",
    type = "string",
    default = '"google_docstrings"',
    effect = "Neogen Python docstring convention",
  },
  {
    group = "Language-specific",
    name = "c_build_flags",
    type = "string",
    default = '"-Wall -Wextra -g"',
    effect = "GCC flags for `<leader>cb` (sanitised to `[A-Za-z0-9 -._=/+:,@]`)",
  },
  {
    group = "Language-specific",
    name = "cpp_build_flags",
    type = "string",
    default = '"-Wall -std=c++17 -g"',
    effect = "G++ flags for `<leader>ccx` and the runner",
  },
  {
    group = "Language-specific",
    name = "fortran_build_flags",
    type = "string",
    default = '"-Wall"',
    effect = "gfortran flags for `<leader>ftb`",
  },
  {
    group = "Language-specific",
    name = "cobol_format",
    type = "string",
    default = '"fixed"',
    effect = '`"free"` adds `-free` to cobc',
  },
  {
    group = "Language-specific",
    name = "rustaceanvim_features",
    type = "table",
    default = "nil",
    effect = "Active Cargo features (toggle with `<leader>rf`; applied live)",
  },
  {
    group = "Language-specific",
    name = "rest_auth_tokens",
    type = "table",
    default = "nil",
    effect = 'Seed auth tokens for the REST client, `{ name = "Bearer …" }`',
  },
  {
    group = "Language-specific",
    name = "ts_disable",
    type = "table",
    default = "nil",
    effect = 'Treesitter parsers to disable, e.g. `{ "vhdl", "fortran" }`',
  },
  {
    group = "Language-specific",
    name = "ts_auto_install",
    type = "boolean",
    default = "true",
    effect = "Auto-install missing parsers when the tree-sitter CLI is present",
  },

  -- ── Database (util.dburl) ──────────────────────────────────────────────
  {
    group = "Language-specific",
    name = "db_url_env_vars",
    type = "table",
    default = '{ "DATABASE_URL", "DB_URL", "DATABASE_URI" }',
    effect = "Environment variables tried in order for the database URL",
  },
  {
    group = "Language-specific",
    name = "db_url_dotenv_files",
    type = "table",
    default = '{ ".env", ".env.local", ".env.development" }',
    effect = "Dotenv files searched in the project root for the URL. Read only after the trust prompt (`vim.secure`); off with `disable_project_configs`",
  },
}
