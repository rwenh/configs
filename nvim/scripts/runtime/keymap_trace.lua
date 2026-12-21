-- luacheck: globals KM
-- scripts/runtime/keymap_trace.lua — open one file per supported filetype, then check that no mapping in
-- the same scope (global, or one filetype's buffers) is set from two different config files. Plugin-internal
-- registrations and lazy.nvim stubs are reported as information, not as conflicts. Run via keymap_hook.lua.

local here = debug.getinfo(1, "S").source:match("^@(.*/)")
local C = dofile(here .. "common.lua")

local exts = {
  "py",
  "js",
  "ts",
  "go",
  "rs",
  "c",
  "cpp",
  "java",
  "kt",
  "rb",
  "ex",
  "exs",
  "zig",
  "lua",
  "sh",
  "md",
  "html",
  "css",
  "scss",
  "sql",
  "cob",
  "vhd",
  "f90",
  "json",
  "yaml",
  "toml",
  "jl",
  "nim",
  "http",
}
local dir = vim.fn.tempname()
vim.fn.mkdir(dir, "p")
vim.wait(2000, function()
  return false
end, 50)
for _, e in ipairs(exts) do
  local file = dir .. "/t." .. e
  vim.fn.writefile({ "x" }, file)
  pcall(vim.cmd, "edit " .. vim.fn.fnameescape(file))
  vim.wait(350, function()
    return false
  end, 50)
end

local groups, order = {}, {}
for _, r in ipairs(KM.recs) do
  local key = r.scope .. "|" .. r.mode .. "|" .. r.lhs
  if not groups[key] then
    groups[key] = { scope = r.scope, mode = r.mode, lhs = r.lhs, ats = {} }
    table.insert(order, key)
  end
  groups[key].ats[r.at] = true
end

local conflicts = {}
for _, key in ipairs(order) do
  local g = groups[key]
  local config_files = {}
  for at in pairs(g.ats) do
    if at:match("^lua/") and not at:match("^lua/core/lazy%.lua:") then
      config_files[at:match("^[^:]+")] = true
    end
  end
  local n = vim.tbl_count(config_files)
  if n > 1 then
    local names = vim.tbl_keys(config_files)
    table.sort(names)
    table.insert(conflicts, ("%s mode=%s lhs=%s set from %s"):format(g.scope, g.mode, g.lhs, table.concat(names, ", ")))
  end
end

-- lazy.nvim: the same mode and lhs declared by two different plugins is a real conflict.
local lazy_owner, lazy_conflicts = {}, {}
local ok, lc = pcall(require, "lazy.core.config")
if ok then
  for name, plugin in pairs(lc.plugins) do
    for _, k in ipairs(plugin.keys or {}) do
      local lhs = k.lhs or k[1]
      for _, m in ipairs(type(k.mode or "n") == "table" and k.mode or { k.mode or "n" }) do
        local key = m .. " " .. lhs
        lazy_owner[key] = lazy_owner[key] or {}
        table.insert(lazy_owner[key], name)
      end
    end
  end
  for key, names in pairs(lazy_owner) do
    if #names > 1 then
      table.insert(lazy_conflicts, ("lazy keys %s declared by %s"):format(key, table.concat(names, ", ")))
    end
  end
end

C.info(("traced %d registrations across %d distinct mappings"):format(#KM.recs, #order))
if #conflicts == 0 then
  C.pass("no mapping is set from two different config files in the same scope")
else
  for _, c in ipairs(conflicts) do
    C.fail(c)
  end
end
if #lazy_conflicts == 0 then
  C.pass("no lazy.nvim key is declared by two plugins")
else
  for _, c in ipairs(lazy_conflicts) do
    C.fail(c)
  end
end

C.finish()
vim.cmd("qa!")
