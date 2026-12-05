-- scripts/check_graph.lua — structural checks that stylua and the parser cannot see.
--
--   nvim --headless -u NONE -l scripts/check_graph.lua
--
-- 1. Every require of a local module (core.*, plugins.*, lang.*) resolves to a file.
-- 2. Every spec file under lua/plugins is imported by the plugin registry (registry.lua), and every registry import exists.
--    An unregistered language file is never loaded, so nothing else would notice.
-- 3. Escape hatches go through core/flags.lua. Code under lua/ never reads or writes vim.g.<flag> directly, never
--    aliases vim.g, and flags.get takes a name only. Comments and strings are not code, so they may name a flag.
-- 4. Every vim.g name used in code is registered (or is a plugin or Neovim name), and every registered flag is read.
-- 5. Dependency direction: core <- lang <- plugins. core/lazy.lua loads the registry and is exempt.
-- Exits 1 when any check fails.

local root = vim.fn.fnamemodify(debug.getinfo(1, "S").source:sub(2), ":p:h:h")
local failures = {}

local function fail(msg)
  failures[#failures + 1] = msg
end

local function read(p)
  local f = io.open(p, "r")
  if not f then
    return nil
  end
  local s = f:read("*a")
  f:close()
  return s
end

local function rel(p)
  return p:sub(#root + 2)
end

local function exists(p)
  return vim.uv.fs_stat(p) ~= nil
end

--- The text with comments removed and string contents blanked (the quotes stay), so only code remains.
local function code_only(text)
  local out, i, n = {}, 1, #text
  while i <= n do
    local c = text:sub(i, i)
    if text:sub(i, i + 1) == "--" then
      i = text:find("\n", i, true) or (n + 1)
    elseif c == '"' or c == "'" then
      out[#out + 1] = c
      i = i + 1
      while i <= n do
        local d = text:sub(i, i)
        if d == "\\" then
          i = i + 2
        elseif d == c or d == "\n" then
          break
        else
          i = i + 1
        end
      end
      out[#out + 1] = c
      if text:sub(i, i) == c then
        i = i + 1
      end
    else
      out[#out + 1] = c
      i = i + 1
    end
  end
  return table.concat(out)
end

--- The text with comments removed and strings kept, so the names passed to flags.* stay visible.
local function no_comments(text)
  local out, i, n = {}, 1, #text
  while i <= n do
    local c = text:sub(i, i)
    if text:sub(i, i + 1) == "--" then
      i = text:find("\n", i, true) or (n + 1)
    elseif c == '"' or c == "'" then
      local j = i + 1
      while j <= n do
        local d = text:sub(j, j)
        if d == "\\" then
          j = j + 2
        elseif d == c or d == "\n" then
          break
        else
          j = j + 1
        end
      end
      out[#out + 1] = text:sub(i, j)
      i = j + 1
    else
      out[#out + 1] = c
      i = i + 1
    end
  end
  return table.concat(out)
end

-- Every Lua file the repository ships, with its text.
local files = {}
for _, p in ipairs(vim.fn.globpath(root, "**/*.lua", false, true)) do
  if not p:find("/%.git/") then
    files[#files + 1] = { path = p, text = read(p) or "" }
  end
end

local LOCAL = { core = true, util = true, plugins = true, lang = true }

local function module_file(mod)
  local stem = root .. "/lua/" .. mod:gsub("%.", "/")
  if exists(stem .. ".lua") then
    return stem .. ".lua"
  end
  if exists(stem .. "/init.lua") then
    return stem .. "/init.lua"
  end
  return nil
end

-- ── 1. requires resolve ───────────────────────────────────────────────────────

for _, f in ipairs(files) do
  for mod in f.text:gmatch("require%s*[%(,]?%s*[\"']([%w_%.%-]+)[\"']") do
    local first = mod:match("^([^%.]+)")
    -- A name ending in "." or "_" is built at run time (a prefix plus a computed name), so it cannot be checked here.
    if LOCAL[first] and mod:sub(-1) ~= "." and mod:sub(-1) ~= "_" and not module_file(mod) then
      fail(("require(%q) in %s does not resolve to a file"):format(mod, rel(f.path)))
    end
  end
end

-- ── 2. spec files and the registry agree ──────────────────────────────────────

local registry = read(root .. "/lua/plugins/registry.lua") or ""
local imported = {}
for m in registry:gmatch('import%s*=%s*"([%w_%.]+)"') do
  imported[m] = true
  if not module_file(m) then
    fail(("registry imports %s, which has no file"):format(m))
  end
end

for _, p in ipairs(vim.fn.globpath(root .. "/lua/plugins", "**/*.lua", false, true)) do
  local mod = rel(p):gsub("^lua/", ""):gsub("%.lua$", ""):gsub("/", ".")
  if mod ~= "plugins.registry" and mod ~= "plugins.lang_shared" and not imported[mod] then
    fail(("%s is never imported by plugins/registry.lua, so it is never loaded"):format(rel(p)))
  end
end

-- ── 3 and 4. escape hatches go through core/flags.lua ─────────────────────────

local flags_text = read(root .. "/lua/core/flags.lua") or ""
local registered = {}
for name in flags_text:gmatch('name%s*=%s*"([%w_]+)"') do
  registered[name] = true
end

-- Names owned by plugins, by Neovim, or by this config's internals. They are not escape hatches.
local EXTERNAL_EXACT =
  { mapleader = true, maplocalleader = true, db = true, rustaceanvim = true, neovide = true, goneovim = true }
local EXTERNAL_PREFIX = {
  "loaded_",
  "_",
  "nvim_ide_",
  "nvim_session_",
  "user_emmet_",
  "matchup_",
  "tmux_navigator_",
  "undotree_",
  "gruvbox_material_",
  "vim_markdown_",
  "db_ui_",
}

local function external(name)
  if EXTERNAL_EXACT[name] then
    return true
  end
  for _, p in ipairs(EXTERNAL_PREFIX) do
    if name:sub(1, #p) == p then
      return true
    end
  end
  return false
end

local read_anywhere = {}
for _, f in ipairs(files) do
  local r = rel(f.path)
  local is_flags = r == "lua/core/flags.lua"
  if r:sub(1, 4) == "lua/" and not is_flags then
    local code = code_only(f.text)
    for line in code:gmatch("[^\n]+") do
      if line:find("=%s*vim%.g%s*$") then
        fail(("%s aliases vim.g; read escape hatches through core/flags.lua"):format(r))
      end
    end
    for name in code:gmatch("vim%.g%.([%a_][%w_]*)") do
      if registered[name] then
        fail(("%s touches vim.g.%s directly; read it with flags.get and write it with flags.set"):format(r, name))
      elseif not external(name) then
        fail(("vim.g.%s is used in %s but not registered in core/flags.lua"):format(name, r))
      end
    end
    if code:find('flags%.get%(""%s*,') then
      fail(("%s passes a default to flags.get; defaults live in the registry"):format(r))
    end
  end
  if not r:find("^tests/") then
    for name in no_comments(f.text):gmatch('flags%.%a+%(%s*"([%w_]+)"') do
      if not registered[name] then
        fail(("%s names an unregistered flag: %s"):format(r, name))
      end
    end
  end
  if not is_flags then
    for name in pairs(registered) do
      if no_comments(f.text):find('"' .. name .. '"', 1, true) then
        read_anywhere[name] = true
      end
    end
  end
end

for name in pairs(registered) do
  if not read_anywhere[name] then
    fail(("flag %s is registered in core/flags.lua but nothing reads it"):format(name))
  end
end

-- ── 5. dependency direction ───────────────────────────────────────────────────
-- core/ owns shared behaviour and must not know a language or a plugin spec. lang/ holds per-language helpers
-- and may use core/ only. core/lazy.lua is the one core file that loads the registry: the composition point.
local DIRECTION = {
  { from = "lua/core/", forbid = { "^lang%.", "^plugins%." }, except = { ["lua/core/lazy.lua"] = true } },
  { from = "lua/util/", forbid = { "^lang%.", "^plugins%." } },
  { from = "lua/lang/", forbid = { "^plugins%." } },
}
for _, f in ipairs(files) do
  local p = rel(f.path)
  for _, rule in ipairs(DIRECTION) do
    if p:sub(1, #rule.from) == rule.from and not (rule.except and rule.except[p]) then
      for mod in f.text:gmatch("require%s*[%(,]?%s*[\"']([%w_%.%-]+)[\"']") do
        for _, pat in ipairs(rule.forbid) do
          if mod:match(pat) then
            fail(("%s requires %s, which breaks the dependency direction core <- lang <- plugins"):format(p, mod))
          end
        end
      end
    end
  end
end

-- ── report ────────────────────────────────────────────────────────────────────

if #failures > 0 then
  table.sort(failures)
  print(("check_graph: %d problem(s)"):format(#failures))
  for _, msg in ipairs(failures) do
    print("  " .. msg)
  end
  os.exit(1)
end
print(
  "check_graph: requires resolve, registry is complete, escape hatches go through core/flags.lua, dependency direction holds"
)
