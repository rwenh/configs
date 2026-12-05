-- lua/util/project_templates.lua — overseer templates from each project's .overseer.lua.
--
-- One provider serves them. It reads the file of the project it is asked about, through projconf (trust-gated), so a
-- template removed from the file disappears at once, and templates from one project never appear in another.
-- (overseer keeps every registration in a list with no removal, so one provider that always reads the current file
-- is the only way to keep it current.)

local path = require("util.path")
local projconf = require("util.projconf")
local notify = require("util.notify").for_tag("overseer", vim.log.levels.WARN)

local M = {}
local warned = {}

--- Templates declared by `root`/.overseer.lua. Empty when the file is absent, untrusted, or not a list.
---@param root string
---@return table[]
function M.for_root(root)
  local res = projconf.load(root, ".overseer.lua")
  if not res.ok then
    if not res.absent and not warned[root] then
      warned[root] = true
      notify(".overseer.lua not loaded in " .. root .. ": " .. res.reason)
    end
    return {}
  end
  local out = {}
  for _, tmpl in ipairs(res.value) do
    if type(tmpl) == "table" and type(tmpl.name) == "string" then
      out[#out + 1] = tmpl
    end
  end
  return out
end

--- The overseer provider: the templates of the current project, when there is one.
---@return table
function M.provider()
  return {
    name = "project templates (.overseer.lua)",
    generator = function()
      local root = path.find_root()
      if not root or root == "" then
        return {}
      end
      return M.for_root(root)
    end,
  }
end

return M
