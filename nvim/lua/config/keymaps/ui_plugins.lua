-- lua/config/keymaps/ui_plugins.lua — Noice messages and Focus mode. Loaded in order by config/keymaps.lua.

local B = require("config.keymaps.base")
local map = B.map
local focus_call = B.focus_call

-- ── Noice ─────────────────────────────────────────────────────────────────────
map("n", "<leader>un", "<cmd>Noice dismiss<cr>", { desc = "Dismiss notifications" })
map("n", "<leader>uN", "<cmd>Noice history<cr>", { desc = "Notification history" })

-- ── Focus ─────────────────────────────────────────────────────────────────────
map(
  "n",
  "<leader>uF",
  focus_call(function(f)
    f.toggle()
  end),
  { desc = "Deep focus mode" }
)
