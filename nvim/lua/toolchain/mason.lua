-- lua/toolchain/mason.lua — Mason path resolution helpers
--

local send_notice = require("util.notify").send
local M = {}

local detect = require("toolchain.detect")

local function normalize(p)
  local n = vim.fn.exepath(p)
  if n ~= "" then
    return n
  end
  return vim.fn.stdpath("data") .. "/mason/bin/" .. p
end

---@param name string
---@return string
function M.bin(name)
  return normalize(name)
end

---@param rel string
---@return string
function M.pkg(rel)
  return vim.fn.stdpath("data") .. "/mason/packages/" .. rel
end

---@return string
function M.packages_root()
  return vim.fn.stdpath("data") .. "/mason/packages"
end

---@param name string
---@return boolean
function M.bin_ok(name)
  local p = M.bin(name)
  return vim.fn.executable(p) == 1
end

-- ── js-debug-adapter path resolution ──────────────────────────────────────────
--
local JS_DEBUG_CANDIDATES = {
  "js-debug-adapter/js-debug/src/dapDebugServer.js", -- current Mason layout
  "js-debug-adapter/extension/src/dapDebugServer.js", -- some older builds
  "js-debug-adapter/out/src/dapDebugServer.js", -- compiled variants
  "js-debug-adapter/dist/src/dapDebugServer.js",
}

---@return string|nil  absolute path to dapDebugServer.js, or nil if not found in any known layout
---@return boolean?     true if the found path was NOT the primary/expected layout
function M.js_debug_script()
  for i, rel in ipairs(JS_DEBUG_CANDIDATES) do
    local path = M.pkg(rel)
    if vim.fn.filereadable(path) == 1 then
      return path, (i ~= 1)
    end
  end
  return nil
end

--- Clear the shared version cache (call after :MasonUpdate or tool upgrades).
function M.clear_version_cache()
  detect.clear_version_cache()
end

local function register_registry_hooks()
  local ok_registry, registry = pcall(require, "mason-registry")
  if not ok_registry then
    return false
  end

  local function clear_and_notify(reason)
    return function()
      M.clear_version_cache()
      send_notice("mason", "Version cache cleared " .. reason .. ".", vim.log.levels.DEBUG)
    end
  end

  registry:on("update:success", clear_and_notify("after :MasonUpdate"))
  registry:on("package:install:success", clear_and_notify("after a package install"))
  registry:on("package:uninstall:success", clear_and_notify("after a package uninstall"))
  return true
end

if not register_registry_hooks() then
  vim.api.nvim_create_autocmd("User", {
    pattern = "LazyDone",
    once = true,
    group = vim.api.nvim_create_augroup("MasonVersionCacheClear", { clear = true }),
    callback = function()
      if not register_registry_hooks() then
        send_notice(
          "mason",
          "mason-registry still not available after LazyDone -- "
            .. "version cache will not auto-clear after installs/updates. Call "
            .. "call clear_version_cache() in util.mason manually if a "
            .. "version looks stale.",
          vim.log.levels.DEBUG
        )
      end
    end,
    desc = "Retry hooking mason-registry's events once plugins have finished loading",
  })
end

return M
