-- lua/util/dap_overlay.lua — per-project debug configurations, laid over each filetype's configurations.
--
-- An overlay replaces a filetype's configurations while a project is current, and remembers what they were. Clearing
-- it restores exactly those, including configurations a language registered outside its defaults (zig does).
-- sync() decides when a project is loaded again, so the caller can run it on every buffer entry.

local M = {}

--- An overlay bound to one nvim-dap module table.
---@param dap table
---@return table
function M.new(dap)
  local self = { defaults = {}, saved = {}, active = {} }
  local last = { root = nil, sig = nil } -- the project and overlay file the overlay was last synced to

  --- Record a filetype's default configurations. They show unless an overlay is applied for that filetype.
  ---@param ft      string
  ---@param configs table
  function self.set_default(ft, configs)
    self.defaults[ft] = configs
    if self.active[ft] then
      -- The overlay is shown, so this default waits: it is what shows once the overlay clears.
      self.saved[ft] = configs
    else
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

  --- Make the overlay match a project. `root` is the project root, or nil; `sig` identifies its overlay file, or nil
  --- when there is none; `load(root)` returns a projconf result. The file is loaded again only when root or sig changes.
  --- Returns "unchanged"; "cleared" (no project, or no overlay file); "rejected", reason (the file was not used);
  --- or "applied", filetypes (the ones the overlay now shows).
  ---@param root string|nil
  ---@param sig  string|nil
  ---@param load fun(root: string): table
  ---@return string status
  ---@return any    detail
  function self.sync(root, sig, load)
    if root == last.root and sig == last.sig then
      return "unchanged"
    end
    last.root, last.sig = root, sig
    self.clear()
    if not root then
      return "cleared"
    end
    local res = load(root)
    if not res.ok then
      if res.absent then
        return "cleared"
      end
      return "rejected", res.reason
    end
    return "applied", self.apply(res.value)
  end

  return self
end

return M
