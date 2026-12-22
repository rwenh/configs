-- lua/config/keymaps/flash.lua — Flash jumps. Loaded in order by config/keymaps.lua.

local B = require("config.keymaps.base")
local map = B.map
local flash_call = B.flash_call

-- ── Flash ─────────────────────────────────────────────────────────────────────
map(
  { "n", "x", "o" },
  "s",
  flash_call(function(f)
    f.jump()
  end),
  { desc = "Flash jump" }
)
