-- lua/util/fs.lua — filesystem predicates shared by two or more modules.
-- A predicate belongs here only once a second module needs the same definition.

local M = {}

--- True when `p` is an existing, readable regular file. Directories and missing paths are false.
---@param p string
---@return boolean
function M.is_file(p)
  return vim.fn.filereadable(p) == 1
end

return M
