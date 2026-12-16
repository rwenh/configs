-- lua/config/diagnostics.lua — how diagnostics look, in every buffer and for every language server.
--
-- Configured once at startup from init.lua, so it applies before the first server attaches. A language that needs
-- a different look declares it in its own spec file, not here.

local icons = require("util.icons")

local M = {}

function M.setup()
  vim.diagnostic.config({
    virtual_text = { prefix = "●", spacing = 4 },
    signs = {
      text = {
        [vim.diagnostic.severity.ERROR] = icons.diagnostics.Error,
        [vim.diagnostic.severity.WARN] = icons.diagnostics.Warn,
        [vim.diagnostic.severity.HINT] = icons.diagnostics.Hint,
        [vim.diagnostic.severity.INFO] = icons.diagnostics.Info,
      },
    },
    underline = true,
    severity_sort = true,
    update_in_insert = false,
    float = { border = "rounded", source = true },
  })
end

return M
