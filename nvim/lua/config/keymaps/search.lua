-- lua/config/keymaps/search.lua — Search and replace. Loaded in order by config/keymaps.lua.

local B = require("config.keymaps.base")
local map = B.map
local spectre_call = B.spectre_call

-- ── Search & replace ──────────────────────────────────────────────────────────
for _, spec in ipairs({
  {
    "<leader>/s",
    function(s)
      s.open()
    end,
    "Search & replace (Spectre)",
  },
  {
    "<leader>/w",
    function(s)
      s.open_visual({ select_word = true })
    end,
    "Replace word under cursor",
  },
  {
    "<leader>/f",
    function(s)
      s.open_file_search()
    end,
    "Replace in current file",
  },
}) do
  map("n", spec[1], spectre_call(spec[2]), { desc = spec[3] })
end
