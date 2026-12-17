-- lua/core/reload.lua — real module hot-swap (:Reload)
--
-- `:luafile module.lua` does NOT hot-swap a module: it re-runs the file but throws
-- away its return value, so every require() caller keeps the OLD table. A real
-- reload clears package.loaded[name] and requires it again. This does that
-- atomically: if any module fails to load, every module is rolled back.

local M = {}

local RESTART_ONLY = {
  ["core.bootstrap"] = "leader keys / lazy.nvim bootstrap must precede plugin loading",
  ["config.options"] = "some options only take effect before plugins load",
  ["core.lazy"] = "lazy.nvim setup runs once at startup",
  ["config.theme"] = "a reload resets the active theme and its day/night timer",
  ["util.cache"] = "cache instances register with this module's DirChanged handler; a reload orphans them",
}

local ROOT = vim.fn.fnamemodify(debug.getinfo(1, "S").source:sub(2), ":p:h:h:h")

--- Files that keep a module-level reference to `mod`, read from the repository. Such a file holds the table
--- from load time, so reloading `mod` alone would leave it running the old code.
---@param mod string
---@return string[] files  repository-relative paths
function M.users_of(mod)
  local pattern = "^local%s+[%w_]+%s*=%s*require%s*%(%s*[\"']" .. mod:gsub("%.", "%%.") .. "[\"']%s*%)"
  local hits = {}
  for _, path in ipairs(vim.fn.globpath(ROOT .. "/lua", "**/*.lua", false, true)) do
    local ok, lines = pcall(vim.fn.readfile, path)
    if ok then
      for _, line in ipairs(lines) do
        if line:match(pattern) then
          hits[#hits + 1] = path:sub(#ROOT + 2)
          break
        end
      end
    end
  end
  table.sort(hits)
  return hits
end

-- Post-reload hooks for modules whose effect is a side-effect of calling them.
local AFTER = {
  ["config.highlights"] = function(m)
    if m.apply then
      m.apply()
    end
  end,
}

local notify = require("util.notify").for_tag("reload", vim.log.levels.INFO)
local send_notice = require("util.notify").send

---@param name  string   module name, or "prefix.*" for a whole subtree
---@param force boolean? bypass the restart-only / plugin-spec guards
---@return boolean ok
function M.reload(name, force)
  name = type(name) == "string" and vim.trim(name) or ""
  if name == "" then
    notify("usage: :Reload util.runner  |  :Reload util.*", vim.log.levels.WARN)
    return false
  end

  local wildcard = name:sub(-2) == ".*"
  local base = wildcard and name:sub(1, -3) or name

  if not force then
    if base == "plugins" or vim.startswith(base, "plugins.") then
      notify(
        "plugin specs hold lazy.nvim state — use :Lazy reload <plugin> (or :Reload! to force)",
        vim.log.levels.WARN
      )
      return false
    end
  end

  local targets = {}
  if wildcard then
    for k in pairs(package.loaded) do
      if k == base or vim.startswith(k, base .. ".") then
        table.insert(targets, k)
      end
    end
    table.sort(targets)
  else
    targets = { base }
  end
  if #targets == 0 then
    notify("no loaded modules match '" .. name .. "'", vim.log.levels.WARN)
    return false
  end

  -- Refuse the whole request if any target would leave stale code in use. Hot-swap is safe only for
  -- modules that nothing holds from load time and that keep no state a reload would reset.
  if not force then
    local blocked = {}
    for _, t in ipairs(targets) do
      if RESTART_ONLY[t] then
        blocked[#blocked + 1] = t .. ": " .. RESTART_ONLY[t]
      else
        local users = M.users_of(t)
        if #users > 0 then
          blocked[#blocked + 1] = t .. ": still required at load time by " .. table.concat(users, ", ")
        end
      end
    end
    if #blocked > 0 then
      notify(
        "not reloaded (restart to apply, or :Reload! to force):\n  " .. table.concat(blocked, "\n  "),
        vim.log.levels.WARN
      )
      return false
    end
  end

  local old = {}
  for _, t in ipairs(targets) do
    old[t] = package.loaded[t]
    package.loaded[t] = nil
  end

  local loaded, failure = {}, nil
  for _, t in ipairs(targets) do
    local ok, res = pcall(require, t)
    if not ok then
      failure = { mod = t, err = res }
      break
    end
    table.insert(loaded, t)
  end

  if failure then
    for t, m in pairs(old) do
      package.loaded[t] = m
    end -- atomic rollback
    notify(
      string.format("%s failed — rolled back %d module(s):\n%s", failure.mod, #targets, tostring(failure.err)),
      vim.log.levels.ERROR
    )
    return false
  end

  local failed = {}
  for _, t in ipairs(loaded) do
    local hook = AFTER[t]
    if hook then
      local ok, err = pcall(hook, package.loaded[t])
      if not ok then
        failed[#failed + 1] = t .. " (" .. tostring(err) .. ")"
      end
    end
  end
  notify(string.format("reloaded %d module(s): %s", #loaded, table.concat(loaded, ", ")))
  if #failed > 0 then
    send_notice("reload", "after-reload hook failed for " .. table.concat(failed, "; "), vim.log.levels.ERROR)
  end
  return true
end

--- Completion for :Reload
---@param lead string
---@return string[]
function M.complete(lead)
  local seen, out = {}, {}
  local function add(s)
    if not seen[s] and vim.startswith(s, lead or "") then
      seen[s] = true
      table.insert(out, s)
    end
  end
  for k in pairs(package.loaded) do
    if
      type(k) == "string"
      and (
        vim.startswith(k, "core.")
        or vim.startswith(k, "util.")
        or vim.startswith(k, "config.")
        or vim.startswith(k, "toolchain.")
      )
    then
      add(k)
      local parent = k:match("^(.*)%.[^.]+$")
      if parent then
        add(parent .. ".*")
      end
    end
  end
  table.sort(out)
  return out
end

return M
