-- lua/lang/scripting/lua.lua — Lua: run a file or a selection with this Neovim's own runtime, so vim.* resolves.
local rt = require("toolchain.runner")
rt.register("lua", {
  ext = "lua",
  run = function(file)
    return rt.sq(vim.v.progpath) .. " -l " .. rt.sq(file)
  end,
  selection = function()
    return rt.sq(vim.v.progpath) .. " -l"
  end,
})

return {}
