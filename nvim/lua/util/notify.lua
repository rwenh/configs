-- lua/util/notify.lua — tagged notices. Every message from this config reads "[tag] text".
--
--   send("java", "text", vim.log.levels.WARN)                  one notice
--   local notify = for_tag("rest", vim.log.levels.WARN)        a function bound to one tag and default level
--
-- The tag names the module that raised the notice, so a message can be traced without reading the code.

local M = {}

--- Show one notice tagged with the module that raised it.
---@param tag   string
---@param msg   string
---@param level integer|nil  a vim.log.levels value; defaults to INFO
function M.send(tag, msg, level)
  vim.notify("[" .. tag .. "] " .. msg, level or vim.log.levels.INFO)
end

--- A function(msg, level) that tags every notice with `tag`. `default` applies when no level is given.
---@param tag     string
---@param default integer|nil
---@return fun(msg: string, level: integer|nil)
function M.for_tag(tag, default)
  return function(msg, level)
    M.send(tag, msg, level or default)
  end
end

--- Call fn(...). A failure is reported as an error under `tag` instead of disappearing, so a user action that
--- fails says so. Returns what pcall returns, so a caller can still branch on the result.
---@param tag string
---@param fn function
---@return boolean ok
---@return any res
function M.try(tag, fn, ...)
  local ok, res = pcall(fn, ...)
  if not ok then
    M.send(tag, tostring(res), vim.log.levels.ERROR)
  end
  return ok, res
end

return M
