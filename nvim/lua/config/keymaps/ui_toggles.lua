-- lua/config/keymaps/ui_toggles.lua — UI toggles. Loaded in order by config/keymaps.lua.

local B = require("config.keymaps.base")
local map = B.map

-- ── UI toggles ────────────────────────────────────────────────────────────────
map("n", "<leader>ut", "<cmd>lua require('config.theme').toggle()<cr>", { desc = "Toggle theme" })
map("n", "<leader>uw", "<cmd>ToggleWrap<cr>", { desc = "Toggle wrap" })
map("n", "<leader>us", "<cmd>ToggleSpell<cr>", { desc = "Toggle spell" })
map("n", "<leader>ul", "<cmd>set number! relativenumber!<cr>", { desc = "Toggle line numbers" })
