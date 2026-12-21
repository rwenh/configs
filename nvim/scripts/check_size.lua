-- scripts/check_size.lua — complexity budget: no module under lua/ may grow past MAX_LINES.
--
--   nvim --headless -u NONE -l scripts/check_size.lua
--
-- A module over the budget must be split. If it must stay whole, list it in EXEMPT with the reason.
-- Exits 1 when a module is over budget.

local root = vim.fn.fnamemodify(debug.getinfo(1, "S").source:sub(2), ":p:h:h")

local MAX_LINES = 500
local EXEMPT = {} -- ["lua/relative/path.lua"] = "reason it stays whole"

local files = vim.fn.globpath(root .. "/lua", "**/*.lua", false, true)
local over, largest, largest_name = {}, 0, ""
for _, file in ipairs(files) do
  local rel = file:sub(#root + 2)
  local lines = #vim.fn.readfile(file)
  if lines > largest then
    largest, largest_name = lines, rel
  end
  if lines > MAX_LINES and not EXEMPT[rel] then
    table.insert(over, ("%s has %d lines (budget %d)"):format(rel, lines, MAX_LINES))
  end
end

print(("check_size: %d modules, largest %s at %d lines (budget %d)"):format(#files, largest_name, largest, MAX_LINES))
for _, msg in ipairs(over) do
  print("  " .. msg)
end
if #over > 0 then
  os.exit(1)
end
print("check_size: every module is within budget")

