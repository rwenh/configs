-- lua/config/keymaps/basics.lua — Basic editing, window and buffer management. Loaded in order by config/keymaps.lua.

local B = require("config.keymaps.base")
local map = B.map

-- ── Basic editing ──────────────────────────────────────────────────────────────
map("n", "<Esc>", "<cmd>nohlsearch<cr>", { noremap = true, silent = true, desc = "Clear search highlight" })

-- ── Window management ─────────────────────────────────────────────────────────
map("n", "<leader>wq", function()
  local save_ok, save_err = pcall(vim.cmd, "write")
  if not save_ok then
    vim.notify(tostring(save_err):gsub("^.*E%d+: ", ""), vim.log.levels.WARN)
    return
  end
  pcall(vim.cmd, "quit")
end, { desc = "Save & Quit" })

map("n", "<leader>ww", function()
  local ok, err = pcall(vim.cmd, "write")
  if not ok then
    vim.notify(tostring(err):gsub("^.*E%d+: ", ""), vim.log.levels.WARN)
  end
end, { desc = "Save" })

map("n", "<leader>qq", "<cmd>q<cr>", { desc = "Quit" })
map("n", "<leader>qa", "<cmd>qa<cr>", { desc = "Quit all" })
map("n", "<leader>sv", "<cmd>vsplit<cr>", { desc = "Vertical split" })
map("n", "<leader>sh", "<cmd>split<cr>", { desc = "Horizontal split" })
map("n", "<leader>se", "<C-w>=", { desc = "Equal splits" })
map("n", "<leader>sx", "<cmd>close<cr>", { desc = "Close split" })

map("n", "<leader>sm", function()
  local win = vim.api.nvim_get_current_win()
  -- expected: the window may have closed
  local ok, maximized = pcall(vim.api.nvim_win_get_var, win, "_maximized")
  if ok and maximized then
    -- expected: the window may have closed
    pcall(vim.api.nvim_win_del_var, win, "_maximized")
    vim.cmd("wincmd =")
  else
    -- expected: the window may have closed
    pcall(vim.api.nvim_win_set_var, win, "_maximized", true)
    vim.cmd("wincmd | wincmd _")
  end
end, { desc = "Maximize / restore split" })

map("n", "<C-Up>", "<cmd>resize +2<cr>", { noremap = true, silent = true, desc = "Increase split height" })
map("n", "<C-Down>", "<cmd>resize -2<cr>", { noremap = true, silent = true, desc = "Decrease split height" })
map("n", "<C-Left>", "<cmd>vertical resize -2<cr>", { noremap = true, silent = true, desc = "Decrease split width" })
map("n", "<C-Right>", "<cmd>vertical resize +2<cr>", { noremap = true, silent = true, desc = "Increase split width" })

-- ── Buffer management ─────────────────────────────────────────────────────────
map("n", "<leader>bn", "<cmd>bnext<cr>", { desc = "Next buffer" })
map("n", "<leader>bp", "<cmd>bprev<cr>", { desc = "Prev buffer" })
map("n", "<leader>bd", "<cmd>bdelete<cr>", { desc = "Delete buffer" })
map("n", "<leader>bo", "<cmd>BufOnly<cr>", { desc = "Delete other buffers" })
map("n", "]b", "<cmd>bnext<cr>", { noremap = true, silent = true, desc = "Next buffer" })
map("n", "[b", "<cmd>bprev<cr>", { noremap = true, silent = true, desc = "Prev buffer" })
