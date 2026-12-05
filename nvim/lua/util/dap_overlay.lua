-- lua/util/dap_overlay.lua — per-project debug configurations, laid over each filetype's configurations.
--
-- An overlay replaces a filetype's configurations while a project is current, and remembers what they were. Clearing
-- it restores exactly those, including configurations a language registered outside its defaults (zig does).

local M = {}

--- An overlay bound to one nvim-dap module table.
---@param dap table
---@return table
function M.new(dap)
  local self = { defaults = {}, saved = {}, active = {} }

  --- Record a filetype's default configurations. They show unless an overlay is applied for that filetype.
  ---@param ft      string
  ---@param configs table
  function self.set_default(ft, configs)
    self.defaults[ft] = configs
    if not self.active[ft] then
      dap.configurations[ft] = configs
    end
  end

  --- Show a project's configurations for each filetype it names, keeping what they replace.
  ---@param by_ft table<string, any>
  ---@return string[] the filetypes the overlay now shows
  function self.apply(by_ft)
    local names = {}
    for ft, configs in pairs(by_ft) do
      if type(configs) == "table" then
        if not self.active[ft] then
          self.saved[ft] = dap.configurations[ft]
          self.active[ft] = true
        end
        dap.configurations[ft] = configs
        names[#names + 1] = tostring(ft)
      end
    end
    table.sort(names)
    return names
  end

  --- Put back what the overlay replaced.
  function self.clear()
    for ft in pairs(self.active) do
      dap.configurations[ft] = self.saved[ft]
    end
    self.active, self.saved = {}, {}
  end

  return self
end

return M
