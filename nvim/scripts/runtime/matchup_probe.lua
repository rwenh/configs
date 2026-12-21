-- scripts/runtime/matchup_probe.lua — check that `%` works through vim-matchup, which replaces matchit.

local here = debug.getinfo(1, "S").source:match("^@(.*/)")
local C = dofile(here .. "common.lua")

vim.cmd("edit " .. vim.fn.fnameescape(here .. "fixtures/matchup/sample.lua"))
vim.wait(2000, function()
  return false
end, 100)

if vim.g.loaded_matchup ~= 1 then
  C.fail("vim-matchup is not loaded")
else
  vim.api.nvim_win_set_cursor(0, { 2, 2 }) -- on 'if'
  vim.cmd("normal %")
  local line = vim.api.nvim_win_get_cursor(0)[1]
  if line == 4 then
    C.pass("% on 'if' jumps to its 'end'")
  else
    C.fail(("%% on 'if' landed on line %d, expected 4"):format(line))
  end

  vim.api.nvim_win_set_cursor(0, { 3, 16 }) -- on '(' of print(
  vim.cmd("normal %")
  local col = vim.api.nvim_win_get_cursor(0)[2]
  if col == 18 then
    C.pass("% on '(' jumps to its ')'")
  else
    C.fail(("%% on '(' landed on column %d, expected 18"):format(col))
  end
end

C.finish()
vim.cmd("qa!")

