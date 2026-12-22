-- lua/config/keymaps/utilities.lua — Utilities. Loaded in order by config/keymaps.lua.

local B = require("config.keymaps.base")
local map = B.map
local send_notice = B.send_notice

-- ── Utilities ─────────────────────────────────────────────────────────────────
map("n", "<leader>xc", "<cmd>CopyPath<cr>", { desc = "Copy file path (absolute)" })
map("n", "<leader>xr", "<cmd>CopyRelPath<cr>", { desc = "Copy file path (relative)" })
map("n", "<leader>xd", "<cmd>cd %:p:h<cr>", { desc = "CD to file directory" })
map("n", "<leader>xe", function()
  local file = vim.api.nvim_buf_get_name(0)
  local stat = file ~= "" and vim.uv.fs_stat(file) or nil
  if not stat then
    send_notice("xe", "buffer has no file on disk", vim.log.levels.WARN)
    return
  end
  local ok, err = vim.uv.fs_chmod(file, bit.bor(stat.mode, 73))
  vim.notify(
    ok and ("[xe] +x " .. vim.fn.fnamemodify(file, ":t")) or ("[xe] chmod failed: " .. tostring(err)),
    ok and vim.log.levels.INFO or vim.log.levels.ERROR
  )
end, { desc = "Make file executable" })
map("n", "<leader>xm", "<cmd>CleanUp<cr>", { desc = "Lua garbage collect" })
map("n", "<leader>xh", "<cmd>Health<cr>", { desc = "Health summary" })
map("n", "<leader>xH", "<cmd>checkhealth core<cr>", { desc = "Full health check" })
map("n", "<leader>xp", "<cmd>ProjectRoot<cr>", { desc = "LCD to project root" })
map("n", "<leader>xl", "<cmd>Lazy<cr>", { desc = "Lazy plugin manager" })
map("n", "<leader>xn", "<cmd>Mason<cr>", { desc = "Mason package manager" })
map("n", "<leader>xK", "<cmd>KeymapHealth<cr>", { desc = "Show keymap conflicts" })
