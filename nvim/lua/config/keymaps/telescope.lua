-- lua/config/keymaps/telescope.lua — Telescope pickers. Loaded in order by config/keymaps.lua.

local B = require("config.keymaps.base")
local map = B.map
local send_notice = B.send_notice

-- ── Telescope ─────────────────────────────────────────────────────────────────
local telescope_maps = {
  { "<leader>ff", "find_files", "Find files" },
  { "<leader>fg", "git_files", "Find git files" },
  { "<leader>fw", "live_grep", "Find word (grep)" },
  { "<leader>fb", "buffers", "Find buffers" },
  { "<leader>fh", "help_tags", "Find help" },
  { "<leader>fm", "marks", "Find marks" },
  { "<leader>fk", "keymaps", "Find keymaps" },
  { "<leader>fc", "commands", "Find commands" },
  { "<leader>fo", "oldfiles", "Recent files" },
}
for _, spec in ipairs(telescope_maps) do
  local lhs, picker, desc = spec[1], spec[2], spec[3]
  map("n", lhs, function()
    local ok, tb = pcall(require, "telescope.builtin")
    if ok then
      pcall(tb[picker])
    else
      send_notice("telescope", "not loaded", vim.log.levels.WARN)
    end
  end, { desc = desc })
end
map("n", "<leader>fr", "<cmd>TelescopeResume<cr>", { desc = "Resume last search" })
map("n", "<C-s>", "<cmd>Telescope live_grep<cr>", { noremap = true, silent = true, desc = "Live grep" })
