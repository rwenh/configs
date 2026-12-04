-- lua/core/util/limits.lua — single source for size thresholds
--
-- Escape hatch: vim.g.large_file_bytes (number, bytes). Invalid values fall back to the default.

local flags = require("core.flags")
local M = {}

---@return integer
function M.large_file_bytes()
  return math.floor(flags.at_least("large_file_bytes", 1))
end

--- Human label for notifications, e.g. "500 KB".
---@return string
function M.large_file_label()
  local bytes = M.large_file_bytes()
  if bytes >= 1024 * 1024 and bytes % (1024 * 1024) == 0 then
    return string.format("%d MB", bytes / (1024 * 1024))
  end
  return string.format("%d KB", math.floor(bytes / 1024 + 0.5))
end

return M
