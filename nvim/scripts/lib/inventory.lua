-- scripts/lib/inventory.lua — the plugin inventory, read from the spec registry.
--
-- One reader for gen_docs (MANIFEST tables) and check_docs (lock agreement), so the two cannot disagree about
-- what a spec declares. Loading a spec module runs its file-scope code, so that code must not depend on editor
-- state (buffers, loaded plugins). Loaded with dofile() by the scripts; it has no require path of its own.

local M = {}

local TRIGGER_KEYS = { "event", "cmd", "ft", "keys" }

local function short(repo)
  return repo:match("[^/]+$")
end

--- Every module the plugin registry imports, in registry order.
---@return string[]
function M.spec_modules()
  local ok, registry = pcall(require, "plugins.specs")
  if not ok then
    error("cannot load the spec registry: " .. tostring(registry), 0)
  end
  local mods, seen = {}, {}
  for _, e in ipairs(registry) do
    if type(e) == "table" and type(e.import) == "string" and not seen[e.import] then
      seen[e.import] = true
      table.insert(mods, e.import)
    end
  end
  return mods
end

--- Plugins declared by specs, and the dependencies that no spec declares directly.
--- A record is { name, repo, phase, spec, triggers, gated }.
---@return table<string, table> top   plugins, keyed by lazy name
---@return table<string, table> deps  dependencies, keyed by lazy name
function M.collect()
  local top, dep_repo = {}, {}
  for _, m in ipairs(M.spec_modules()) do
    local phase = m:match("^plugins%.specs%.lang%.") and "lang" or "core"
    local label = m:gsub("^plugins%.specs%.", ""):gsub("%.", "/")
    local ok, entries = pcall(require, m)
    if not ok then
      error("cannot load " .. m .. ": " .. tostring(entries), 0)
    end
    for _, e in ipairs(entries) do
      if type(e) == "table" and type(e[1]) == "string" then
        -- lazy names a plugin by its `name` field when one is given (the colorschemes), else by repo basename
        local name = e.name or short(e[1])
        local rec = top[name]
        if not rec then
          rec = { name = name, repo = e[1], phase = phase, spec = label, triggers = {}, gated = e.cond ~= nil }
          top[name] = rec
        else
          rec.gated = rec.gated and e.cond ~= nil
          if phase == "core" and rec.phase == "lang" then
            rec.phase, rec.spec = "core", label
          end
        end
        if e.lazy == false then
          rec.triggers.startup = true
        end
        for _, k in ipairs(TRIGGER_KEYS) do
          if e[k] ~= nil then
            rec.triggers[k] = true
          end
        end
        local deps_field = e.dependencies
        local deps_list = type(deps_field) == "string" and { deps_field } or deps_field or {}
        for _, d in ipairs(deps_list) do
          local dn = type(d) == "string" and d or (type(d) == "table" and d[1])
          if type(dn) == "string" then
            dep_repo[short(dn)] = dn
          end
        end
      end
    end
  end
  local deps = {}
  for name, repo in pairs(dep_repo) do
    if not top[name] then
      deps[name] =
        { name = name, repo = repo, phase = "dep", spec = "—", triggers = { ["on-require"] = true }, gated = false }
    end
  end
  return top, deps
end

--- Every name a lock file must agree with: each plugin and each dependency.
---@return table<string, true>
function M.names()
  local top, deps = M.collect()
  local set = {}
  for name in pairs(top) do
    set[name] = true
  end
  for name in pairs(deps) do
    set[name] = true
  end
  return set
end

return M
