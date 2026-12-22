-- lua/config/keymaps/debug.lua — Debugger (DAP) and run and test. Loaded in order by config/keymaps.lua.

local B = require("config.keymaps.base")
local map = B.map
local try = B.try
local dap_call = B.dap_call
local dapui_call = B.dapui_call
local widget_call = B.widget_call

-- ── Debug (DAP) ───────────────────────────────────────────────────────────────
-- One table of { lhs, desc, rhs }. Each rhs loads nvim-dap, dap-ui or dap.ui.widgets on first use.
local function dap(method)
  return dap_call(function(d)
    d[method]()
  end)
end

local function conditional_breakpoint(d)
  try("debug", d.set_breakpoint, vim.fn.input("Breakpoint condition: "))
end

local function log_point(d)
  try("debug", d.set_breakpoint, nil, nil, vim.fn.input("Log point message: "))
end

local function toggle_repl(d)
  try("debug", function()
    d.repl.toggle()
  end)
end

local DAP_MAPS = {
  -- function keys
  { "<F5>", "DAP: Continue", dap("continue") },
  { "<F6>", "DAP: Toggle Breakpoint", dap("toggle_breakpoint") },
  { "<F7>", "DAP: Step Into", dap("step_into") },
  { "<F8>", "DAP: Step Over", dap("step_over") },
  { "<F9>", "DAP: Step Out", dap("step_out") },
  { "<F10>", "DAP: Run To Cursor", dap("run_to_cursor") },
  { "<F11>", "DAP: Terminate", dap("terminate") },
  -- leader bindings
  { "<leader>;b", "Toggle breakpoint", dap("toggle_breakpoint") },
  { "<leader>;c", "Continue/Start", dap("continue") },
  { "<leader>;i", "Step into", dap("step_into") },
  { "<leader>;o", "Step over", dap("step_over") },
  { "<leader>;O", "Step out", dap("step_out") },
  { "<leader>;L", "Run last", dap("run_last") },
  { "<leader>;x", "Terminate debug", dap("terminate") },
  { "<leader>;t", "Toggle debug UI", dapui_call(function(u)
    u.toggle()
  end) },
  { "<leader>;h", "Debug hover", widget_call(function(w)
    w.hover()
  end) },
  { "<leader>;p", "Debug preview", widget_call(function(w)
    w.preview()
  end) },
  { "<leader>;B", "Conditional breakpoint", dap_call(conditional_breakpoint) },
  { "<leader>;l", "Log point", dap_call(log_point) },
  { "<leader>;r", "Toggle REPL", dap_call(toggle_repl) },
}
for _, m in ipairs(DAP_MAPS) do
  map("n", m[1], m[3], { desc = m[2] })
end

-- ── Run & test ────────────────────────────────────────────────────────────────
map("n", "<leader>'r", function()
  try("runner", function()
    require("toolchain.runner").run_file()
  end)
end, { desc = "Run file" })
map("x", "<leader>'s", function()
  local s, e = vim.fn.line("v"), vim.fn.line(".")
  if s > e then
    s, e = e, s
  end
  vim.api.nvim_feedkeys(vim.keycode("<Esc>"), "nx", false)
  try("runner", function()
    require("toolchain.runner").run_selection(s, e)
  end)
end, { desc = "Run selection" })
