-- lua/config/keymaps/todo.lua — TODO comments. Loaded in order by config/keymaps.lua.

local B = require("config.keymaps.base")
local map = B.map
local todo_call = B.todo_call

-- ── TODO comments ─────────────────────────────────────────────────────────────
map(
  "n",
  "]t",
  todo_call(function(tc)
    tc.jump_next()
  end),
  { desc = "Next TODO" }
)
map(
  "n",
  "[t",
  todo_call(function(tc)
    tc.jump_prev()
  end),
  { desc = "Previous TODO" }
)
