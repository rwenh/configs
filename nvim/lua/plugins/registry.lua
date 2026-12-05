-- lua/plugins/registry.lua — plugin spec registry
--
-- Import ORDER IS LOAD-ORDER SENSITIVE for some entries:
--   completion  before lsp      (blink capabilities injected in lsp.lua)
--   lsp         before lang/*   (lang specs extend lsp servers/parsers)
--   web         before html/css (autotag + emmet consumed by html/css)
--   database    owns SQL config  (sql.lua removed — was an empty stub)
--

return {
  -- ── Core plugin infrastructure ─────────────────────────────────────────────
  { import = "plugins.ui" },
  { import = "plugins.editor" },
  { import = "plugins.completion" },
  { import = "plugins.treesitter" },
  { import = "plugins.lsp" },
  { import = "plugins.git" },
  { import = "plugins.dap" },
  { import = "plugins.test" },
  { import = "plugins.advanced" },
  { import = "plugins.hud" },
  { import = "plugins.workflow" },

  -- ── Language specs ─────────────────────────────────────────────────────────
  -- Systems languages
  { import = "plugins.lang_c" },
  { import = "plugins.lang_cpp" },
  { import = "plugins.lang_rust" },
  { import = "plugins.lang_go" },
  { import = "plugins.lang_python" },
  { import = "plugins.lang_java" },
  { import = "plugins.lang_kotlin" },

  -- Web / scripted
  { import = "plugins.lang_javascript" },
  { import = "plugins.lang_typescript" },
  { import = "plugins.lang_web" },
  { import = "plugins.lang_html" },
  { import = "plugins.lang_css" },

  -- Data / markup
  { import = "plugins.lang_database" },
  { import = "plugins.lang_markdown" },
  { import = "plugins.lang_rest" },

  -- Scripted / JVM
  { import = "plugins.lang_ruby" },
  { import = "plugins.lang_elixir" },

  -- Esoteric / domain-specific
  { import = "plugins.lang_fortran" },
  { import = "plugins.lang_zig" },
  { import = "plugins.lang_cobol" },
  { import = "plugins.lang_vhdl" },
  { import = "plugins.lang_lua" },
  { import = "plugins.lang_shell" },
  { import = "plugins.lang_julia" },
  { import = "plugins.lang_nim" },
}
