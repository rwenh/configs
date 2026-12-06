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
  { import = "lang.compiled.c" },
  { import = "lang.compiled.cpp" },
  { import = "lang.compiled.rust" },
  { import = "lang.compiled.go" },
  { import = "lang.scripting.python" },
  { import = "lang.jvm.java" },
  { import = "lang.jvm.kotlin" },

  -- Web / scripted
  { import = "lang.web.javascript" },
  { import = "lang.web.typescript" },
  { import = "lang.web.tooling" },
  { import = "lang.web.html" },
  { import = "lang.web.css" },

  -- Data / markup
  { import = "lang.data.database" },
  { import = "lang.docs.markdown" },
  { import = "lang.data.rest" },

  -- Scripted / JVM
  { import = "lang.scripting.ruby" },
  { import = "lang.scripting.elixir" },

  -- Esoteric / domain-specific
  { import = "lang.compiled.fortran" },
  { import = "lang.compiled.zig" },
  { import = "lang.compiled.cobol" },
  { import = "lang.hdl.vhdl" },
  { import = "lang.scripting.lua" },
  { import = "lang.scripting.shell" },
  { import = "lang.scripting.julia" },
  { import = "lang.compiled.nim" },
}
