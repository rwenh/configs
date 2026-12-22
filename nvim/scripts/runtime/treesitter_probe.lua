-- scripts/runtime/treesitter_probe.lua — check the main-branch treesitter setup end to end: parsers load, a
-- buffer gets highlighting and indent from the config, the text-object and selection keys exist, and selecting
-- and growing a node works.

local here = debug.getinfo(1, "S").source:match("^@(.*/)")
local C = dofile(here .. "common.lua")

vim.cmd("edit " .. vim.fn.fnameescape(here .. "fixtures/treesitter/sample.ts"))
local buf = vim.api.nvim_get_current_buf()

local ts = require("toolchain.treesitter")
if not ts.parser_available("typescript") then
  C.skip("treesitter: the typescript parser is not installed")
  C.finish()
  vim.cmd("qa!")
  return
end

-- The FileType autocmd and the initial enable run on startup. Wait for the highlighter to attach.
vim.wait(5000, function()
  return vim.treesitter.highlighter.active[buf] ~= nil
end, 100)

if vim.treesitter.highlighter.active[buf] then
  C.pass("typescript buffer has treesitter highlighting")
else
  C.fail("typescript buffer has no treesitter highlighting")
end

if vim.bo[buf].indentexpr:find("nvim-treesitter", 1, true) then
  C.pass("typescript indent uses the treesitter indentexpr")
else
  C.fail("typescript indentexpr is not the treesitter one: " .. vim.bo[buf].indentexpr)
end

if vim.fn.maparg("af", "x") ~= "" and vim.fn.maparg("]f", "n") ~= "" then
  C.pass("text-object and move keys are mapped")
else
  C.fail("text-object or move keys are missing")
end

-- Selection: on the 'greet' name, <C-space> selects that node and a second expand must grow the selection.
local function selection()
  local a = vim.fn.getpos("v")
  local b = vim.fn.getpos(".")
  local s, e = a, b
  if a[2] > b[2] or (a[2] == b[2] and a[3] > b[3]) then
    s, e = b, a
  end
  return { s[2], s[3], e[2], e[3] }
end
vim.api.nvim_win_set_cursor(0, { 1, 10 })
require("util.ts_select").init()
local mode_1 = vim.fn.mode()
local first = selection()
require("util.ts_select").expand()
local mode_2 = vim.fn.mode()
local second = selection()
local grew = (second[1] < first[1] or (second[1] == first[1] and second[2] < first[2]))
  or (second[3] > first[3] or (second[3] == first[3] and second[4] > first[4]))
if mode_1 == "v" and mode_2 == "v" and grew then
  C.pass("<C-space> selects a node and expand grows it")
else
  C.fail(
    ("selection failed: modes %s then %s, first %s, second %s"):format(
      mode_1,
      mode_2,
      table.concat(first, ","),
      table.concat(second, ",")
    )
  )
end
vim.cmd("normal! \27")

-- Text objects: `af` (the function text object) selects the whole function greet, lines 1 to 6.
vim.api.nvim_win_set_cursor(0, { 3, 4 })
require("nvim-treesitter-textobjects.select").select_textobject("@function.outer", "textobjects")
local outer = selection()
vim.cmd("normal! \27")
if outer[1] == 1 and outer[3] == 6 then
  C.pass("the function text object selects lines 1 to 6")
else
  C.fail(("function text object selected rows %d to %d, expected 1 to 6"):format(outer[1], outer[3]))
end

-- The toggle disables highlighting for this buffer and re-enables it.
ts.toggle(buf, "typescript")
local off = vim.treesitter.highlighter.active[buf] == nil
ts.toggle(buf, "typescript")
vim.wait(2000, function()
  return vim.treesitter.highlighter.active[buf] ~= nil
end, 100)
if off and vim.treesitter.highlighter.active[buf] then
  C.pass("TSToggle logic turns highlighting off and back on")
else
  C.fail("TSToggle logic did not round-trip")
end

C.finish()
vim.cmd("qa!")
