-- lua/util/projconf.lua — trust-gated loader for per-project Lua files
--
-- One loader for the per-project Lua files (.lspconfig.lua, .nvim-dap.lua, .overseer.lua). Each file runs
-- through vim.secure, so the user is asked once per content hash, and the result must pass a shape check.
-- The outcome is cached against the file signature:
--   * a valid file, trusted or declined, is kept until the file changes or :ProjConfRecheck runs;
--   * a declined file is not asked about again on every :cd, which was the old behaviour.
-- The outcome is cached against the file signature and the trust database's signature:
--   * a valid file, trusted or declined, is kept until the file changes, the trust database changes
--     (:trust, or a decision made at the prompt), or :ProjConfRecheck runs;
--   * a declined file is not asked about again on every :cd, which was the old behaviour;
--   * a decision made after a decline takes effect on the next load, because :trust rewrites the database.
-- Nothing is read when vim.g.disable_project_configs is set.
--
-- The cache is keyed by file path, so each file is always loaded with the same validator.
-- Callers decide what to tell the user: load() never notifies.

local cache = require("util.cache")
local secure = require("util.secure")

local M = {}

local OK_TTL = math.huge

local _store = cache.new({ name = "projconf", ttl = OK_TTL, on_dirchange = false })

---@class ProjConf
---@field ok     boolean  true when `value` is set and passed validation
---@field absent boolean  nothing to load: no file, or project configs are disabled
---@field value  any      the validated result, when ok
---@field reason string?  why the file was not used, when neither ok nor absent

local ABSENT = { ok = false, absent = true }

--- Signature of Neovim's trust database. :trust rewrites it, so a decision made after a decline changes it.
---@return string
local function trust_sig()
  return cache.file_sig(vim.fn.stdpath("state") .. "/trust")
end

--- Default shape check: the file must return a table.
---@param v any
---@return boolean ok
---@return string? reason
local function must_be_table(v)
  if type(v) == "table" then
    return true
  end
  return false, "returns " .. type(v) .. " instead of a table"
end

---@param file     string
---@param validate fun(v: any): boolean, string?
---@return ProjConf
local function evaluate(file, validate)
  local ok, value = secure.load(file)
  if not ok then
    return { ok = false, absent = false, reason = tostring(value) }
  end
  local vok, why = validate(value)
  if not vok then
    return { ok = false, absent = false, reason = why or "failed validation" }
  end
  return { ok = true, absent = false, value = value }
end

--- Load `<root>/<name>` through the trust gate. Never raises.
---@param root     string
---@param name     string
---@param validate (fun(v: any): boolean, string?)?  defaults to "must be a table"
---@return ProjConf
function M.load(root, name, validate)
  if not secure.enabled() then
    return ABSENT
  end
  local file = root .. "/" .. name
  local file_sig = cache.file_sig(file)
  if file_sig == "absent" then
    return ABSENT
  end
  local sig = file_sig .. "|" .. trust_sig()
  local hit, res = _store:lookup(file, sig)
  if hit then
    return res
  end
  res = evaluate(file, validate or must_be_table)
  _store:set(file, res, sig)
  return res
end

--- Forget every decision, so each project file is asked about again on next use.
function M.recheck()
  _store:clear_all()
end

return M
