-- lua/config/keymaps/terminal.lua — Terminal. Loaded in order by config/keymaps.lua.

local B = require("config.keymaps.base")
local map = B.map
local flags = B.flags

-- ── Terminal ──────────────────────────────────────────────────────────────────
map("n", "<leader>\\t", "<cmd>ToggleTerm<cr>", { desc = "Terminal" })
map("n", "<leader>\\f", "<cmd>ToggleTerm direction=float<cr>", { desc = "Float terminal" })
map("n", "<leader>\\h", "<cmd>ToggleTerm direction=horizontal<cr>", { desc = "Horizontal terminal" })
map("n", "<leader>\\v", "<cmd>ToggleTerm direction=vertical<cr>", { desc = "Vertical terminal" })

local TUI_PROGRAMS = {
  lazygit = true,
  lazydocker = true,
  htop = true,
  btop = true,
  top = true,
  yazi = true,
  ranger = true,
  lf = true,
  nnn = true,
  k9s = true,
  tig = true,
  fzf = true,
  less = true,
  man = true,
  nvim = true,
  vim = true,
  vi = true,
  mc = true,
  ncdu = true,
  glances = true,
}

local function is_tui_terminal(bufnr)
  local name = vim.api.nvim_buf_get_name(bufnr)
  local cmd = name:match("//%d+:(.*)$") or ""
  local prog = vim.fn.fnamemodify(cmd:match("^%s*(%S+)") or "", ":t")
  if TUI_PROGRAMS[prog] then
    return true
  end
  for _, extra in ipairs(flags.get("terminal_tui_programs") or {}) do
    if prog == extra then
      return true
    end
  end
  return false
end

vim.api.nvim_create_autocmd("TermOpen", {
  group = vim.api.nvim_create_augroup("TerminalEscape", { clear = true }),
  callback = function(e)
    if is_tui_terminal(e.buf) then
      return
    end
    vim.keymap.set("t", "<Esc>", "<C-\\><C-n>", {
      buffer = e.buf,
      noremap = true,
      silent = true,
      desc = "Exit terminal mode",
    })
  end,
  desc = "Buffer-local <Esc> → Normal mode (skipped for full-screen TUIs)",
})
