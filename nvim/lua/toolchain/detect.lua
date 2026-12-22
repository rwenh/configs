-- lua/toolchain/detect.lua — executable presence guards and version detection
--
-- Version cache keyed by resolved executable path, the async probe, and one clear function.

local M = {}

-- ── Version cache ─────────────────────────────────────────────────────────────
local _version_cache = {}

local NOT_INSTALLED = false

---@param bin string  name or path
---@return string     resolved executable path, or bin itself when it is not on PATH
local function resolve(bin)
  local p = vim.fn.exepath(bin)
  return (p ~= "" and p) or bin
end

-- ── Synchronous guards ────────────────────────────────────────────────────────

---@param name  string   binary name (e.g. "gcc", "python3", "ghdl")
---@param hint  string?  optional install hint — shown after "not found" message
---@return boolean
function M.require_bin(name, hint)
  if vim.fn.executable(name) == 1 then
    return true
  end
  local msg = string.format("[exec] '%s' not found.", name)
  if hint and hint ~= "" then
    msg = msg .. "\nInstall: " .. hint
  end
  vim.notify(msg, vim.log.levels.ERROR)
  return false
end

--- Clear the shared version cache (call after :MasonUpdate or tool upgrades).
function M.clear_version_cache()
  _version_cache = {}
end

-- ── Async version detection (vim.system on Nvim 0.10+) ───────────────────────
--
-- Usage:
--   exec.version_async("node", { "node", "--version" }, function(ver)
--     if ver then vim.notify("Node: " .. ver) end
--   end)
--
---@param bin      string    binary name (checked with executable() first)
---@param cmd      string[]  argv table (e.g. { "node", "--version" })
---@param callback fun(ver: string|nil)  called on the main loop
---@param pattern  string?   Lua pattern to extract version (default: "%d+%.%d+%.?%d*")
function M.version_async(bin, cmd, callback, pattern)
  if type(callback) ~= "function" then
    return
  end

  local key = resolve(bin)
  local cached = _version_cache[key]
  if cached ~= nil then
    vim.schedule(function()
      callback(cached ~= NOT_INSTALLED and cached or nil)
    end)
    return
  end

  if vim.fn.executable(bin) ~= 1 then
    _version_cache[key] = NOT_INSTALLED
    vim.schedule(function()
      callback(nil)
    end)
    return
  end

  vim.system(cmd, { text = true }, function(result)
    local ver = "installed"
    if result.code == 0 and result.stdout and result.stdout ~= "" then
      local first = vim.trim(result.stdout:match("([^\n]+)") or "")
      ver = first:match(pattern or "%d+%.%d+%.?%d*") or "installed"
    end
    _version_cache[key] = ver
    vim.schedule(function()
      callback(ver)
    end)
  end)
end

-- ── Build-flag sanitiser ──────────────────────────────────────────────────────

--- Allow-list sanitiser for user-supplied compiler flags that end up inside a
--- shell string (vim.g.c_build_flags and friends). Anything outside
--- [A-Za-z0-9 - . _ = / + : , @] is dropped — including `#`, `*`, `~`, braces and
--- every quote/redirect/substitution character the old deny-list missed.
---@param flags string?
---@return string sanitized
---@return boolean changed
function M.sanitize_build_flags(flags)
  local raw = tostring(flags or "")
  local clean = raw:gsub("[^%w %-%._=/+:,@]", "")
  return clean, clean ~= raw
end
-- ── TypeScript server ─────────────────────────────────────────────────────────

--- Path to tsserver.js for typescript-tools: the project's own install first, then a global one.
--- The TypeScript 7 npm package (native port) does not ship tsserver.js, so this is nil after a fresh install of it.
---@param root string
---@return string|nil path
function M.tsserver_path(root)
  local local_copy = root .. "/node_modules/typescript/lib/tsserver.js"
  if vim.uv.fs_stat(local_copy) then
    return local_copy
  end
  for _, bin in ipairs({ "tsserver", "tsc" }) do
    local exe = vim.fn.exepath(bin)
    if exe ~= "" then
      -- <prefix>/bin/tsc sits beside <prefix>/lib/tsserver.js; resolve first so npm's symlinks are followed.
      local prefix = vim.fn.fnamemodify(vim.fn.resolve(exe), ":h:h")
      local global = prefix .. "/lib/tsserver.js"
      if vim.uv.fs_stat(global) then
        return global
      end
    end
  end
  return nil
end

return M
