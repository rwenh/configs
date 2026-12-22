-- lua/core/flags.lua — registry of every user-facing escape hatch (vim.g.*)
--
-- Set flags at the TOP of init.lua, before require("core.bootstrap").
-- Add a flag here before any code reads it. Read with flags.get(name), write with flags.set(name, value).
-- Add a flag to its registry part (core/flags_core.lua or core/flags_project.lua) before any code reads it. Read with flags.get(name), write with flags.set(name, value).
-- Code never touches vim.g.<name> directly; scripts/check_graph.lua enforces that.
-- Add a flag to its registry part (core/flags_core.lua or core/flags_project.lua) before any code reads it.
-- Read with flags.get(name), write with flags.set(name, value). Code never touches vim.g.<name> directly;
-- scripts/check_graph.lua enforces that.

local send_notice = require("util.notify").send
local M = {}

---@class FlagSpec
---@field name    string
---@field type    "boolean"|"number"|"string"|"table"
---@field default string   human-readable default (docs only)
---@field effect  string
---@field group   string

M.groups = {
  "Core display & behaviour",
  "LSP & formatting",
  "DAP & testing",
  "Task runner & workflow",
  "Project root & paths",
  "UI extras",
  "Language-specific",
}

---@type FlagSpec[]
M.list = {}
for _, part in ipairs({ require("core.flags_core"), require("core.flags_project") }) do
  for _, spec in ipairs(part) do
    M.list[#M.list + 1] = spec
  end
end

---@type table<string, FlagSpec>
M.by_name = {}
for _, f in ipairs(M.list) do
  M.by_name[f.name] = f
end

-- The default column is a Lua expression ("3000", "nil", '"build"', "{}"). It is evaluated once per flag, so the
-- registry is the only place a default is written.
local _defaults = {}

---@param spec FlagSpec
---@return any
local function default_of(spec)
  local cached = _defaults[spec.name]
  if cached == nil then
    local value
    if spec.default ~= "nil" then
      local chunk, err = load("return " .. spec.default, "=flags:" .. spec.name)
      assert(chunk, err)
      value = chunk()
    end
    cached = { value = value }
    _defaults[spec.name] = cached
  end
  return cached.value
end

--- A copy, so a caller that edits a default table cannot change the next read.
---@param value any
---@return any
local function copy(value)
  if type(value) == "table" then
    return vim.deepcopy(value)
  end
  return value
end

local _unregistered_reported = {}

---@param name string
---@param api  string
---@return FlagSpec|nil
local function spec_for(name, api)
  local spec = M.by_name[name]
  if not spec and not _unregistered_reported[name] then
    _unregistered_reported[name] = true
    vim.schedule(function()
      send_notice("flags", ("%s('%s'): not registered in core/flags.lua"):format(api, name), vim.log.levels.WARN)
    end)
  end
  return spec
end

--- How a value shows in a notice: strings quoted and cut short, tables as a word, anything else as tostring.
---@param v any
---@return string
local function show(v)
  if type(v) == "string" then
    local s = #v > 40 and (v:sub(1, 40) .. "...") or v
    return ('"%s"'):format(s)
  end
  if type(v) == "table" then
    return "a table"
  end
  return tostring(v)
end

--- One line that names the flag, the value that was set, the type it should have, and the default in use.
---@param spec FlagSpec
---@param v    any
---@return string
local function issue_text(spec, v)
  local default = M.default(spec.name)
  local shown_default = type(default) == "table" and vim.inspect(default):gsub("%s+", " ") or show(default)
  return ("vim.g.%s is %s (%s), expected %s. Using the default: %s."):format(
    spec.name,
    show(v),
    type(v),
    spec.type,
    shown_default
  )
end

-- One warning per distinct wrong value, so a bad setting is reported once and not on every read.
local _mistyped_reported = {}

--- An escape hatch's value: what the user set, or the registry default when it is unset.
--- A value of the wrong type falls back to the default, and a warning names the flag and the value.
---@param name string
---@return any
function M.get(name)
  local spec = spec_for(name, "get")
  if not spec then
    return nil
  end
  local v = vim.g[name]
  if v == nil then
    return copy(default_of(spec))
  end
  if type(v) == spec.type then
    return v
  end
  local text = issue_text(spec, v)
  if not _mistyped_reported[text] then
    _mistyped_reported[text] = true
    vim.schedule(function()
      send_notice("flags", text, vim.log.levels.WARN)
    end)
  end
  return copy(default_of(spec))
end

--- Whether the user has set this escape hatch, to any value.
---@param name string
---@return boolean
function M.is_set(name)
  return vim.g[name] ~= nil
end

--- The registry default, as a copy.
---@param name string
---@return any
function M.default(name)
  local spec = spec_for(name, "default")
  if not spec then
    return nil
  end
  return copy(default_of(spec))
end

--- The value when it is a number at least `min`, otherwise the registry default.
---@param name string
---@param min  number
---@return any
function M.at_least(name, min)
  local v = M.get(name)
  if type(v) == "number" and v >= min then
    return v
  end
  return M.default(name)
end

--- `at_least`, floored to an integer.
---@param name string
---@param min  number
---@return integer
function M.int_at_least(name, min)
  return math.floor(M.at_least(name, min))
end

--- Write an escape hatch at runtime. `nil` clears it. Unregistered names and wrong types are errors.
---@param name  string
---@param value any
function M.set(name, value)
  local spec = M.by_name[name]
  if not spec then
    error(("flags.set: '%s' is not registered in core/flags.lua"):format(name), 2)
  end
  if value ~= nil and type(value) ~= spec.type then
    error(("flags.set: vim.g.%s must be a %s, got %s"):format(name, spec.type, type(value)), 2)
  end
  vim.g[name] = value
end

--- Every wrong-typed escape hatch, one line each. Empty when the configuration is clean.
---@return string[] issues
function M.type_issues()
  local issues = {}
  for _, f in ipairs(M.list) do
    local v = vim.g[f.name]
    if v ~= nil and type(v) ~= f.type then
      issues[#issues + 1] = issue_text(f, v)
    end
  end
  return issues
end

--- The startup notice for wrong-typed escape hatches. Returns the lines it showed (empty when clean).
---@return string[]
function M.report()
  local issues = M.type_issues()
  if #issues > 0 then
    send_notice(
      "flags",
      "Escape hatches with the wrong type use their defaults:\n" .. table.concat(issues, "\n"),
      vim.log.levels.WARN
    )
  end
  return issues
end

return M
