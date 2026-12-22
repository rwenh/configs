-- lua/config/keymaps/harpoon.lua — Harpoon file marks. Loaded in order by config/keymaps.lua.

local B = require("config.keymaps.base")
local map = B.map
local harpoon_call = B.harpoon_call

-- ── Harpoon ───────────────────────────────────────────────────────────────────
map(
  "n",
  "<leader>ha",
  harpoon_call(function(h)
    h:list():add()
  end),
  { desc = "Harpoon add file" }
)
map(
  "n",
  "<leader>hm",
  harpoon_call(function(h)
    h.ui:toggle_quick_menu(h:list())
  end),
  { desc = "Harpoon menu" }
)
for i = 1, 4 do
  map(
    "n",
    "<leader>h" .. i,
    harpoon_call(function(h)
      h:list():select(i)
    end),
    { desc = "Harpoon jump " .. i }
  )
  map(
    "n",
    "<M-" .. i .. ">",
    harpoon_call(function(h)
      h:list():select(i)
    end),
    { noremap = true, silent = true, desc = "Harpoon file " .. i }
  )
end
