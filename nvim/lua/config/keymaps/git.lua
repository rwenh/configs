-- lua/config/keymaps/git.lua — Git. Loaded in order by config/keymaps.lua.

local B = require("config.keymaps.base")
local map = B.map

-- ── Git ───────────────────────────────────────────────────────────────────────
map("n", "<leader>.g", "<cmd>LazyGit<cr>", { desc = "LazyGit" })
map("n", "<leader>.b", "<cmd>Telescope git_branches<cr>", { desc = "Git branches" })
map("n", "<leader>.c", "<cmd>Telescope git_commits<cr>", { desc = "Git commits" })
map("n", "<leader>.s", "<cmd>Telescope git_status<cr>", { desc = "Git status" })
map("n", "<leader>.d", "<cmd>DiffviewOpen<cr>", { desc = "Git diff" })
map("n", "<leader>.h", "<cmd>DiffviewFileHistory<cr>", { desc = "File history" })
