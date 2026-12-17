-- scripts/check_graph.lua — structural checks that stylua and the parser cannot see.
--
--   nvim --headless -u NONE -l scripts/check_graph.lua
--
-- 1. Every require of a local module (core.*, plugins.*, lang.*) resolves to a file.
-- 2. Every spec file under lua/plugins and lua/lang (helpers excluded) is imported by the plugin registry (registry.lua), and every registry import exists.
--    An unregistered language file is never loaded, so nothing else would notice.
-- 3. Escape hatches go through core/flags.lua. Code under lua/ never reads or writes vim.g.<flag> directly, never
--    aliases vim.g, and flags.get takes a name only. Comments and strings are not code, so they may name a flag.
-- 4. Every vim.g name used in code is registered (or is a plugin or Neovim name), and every registered flag is read.
-- 5. Layer edges and cycles: core, util, lang and plugins may require only the edges declared in scripts/check_graph.lua.
-- 6. Paths in headers and docs: every lua/ file names its own path on line 1, and every repo path named in a
--    comment or a markdown file resolves to a file. Paths outside the local layers belong to other projects.
-- 7. Every pcall in lua/ reports its failure, or carries `-- expected: <reason>` on its line or in the two lines above.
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

local LOCAL = { core = true, config = true, toolchain = true, util = true, plugins = true, lang = true }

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

for _, p in
  ipairs(
    vim.list_extend(
      vim.fn.globpath(root .. "/lua/plugins", "**/*.lua", false, true),
      vim.fn.globpath(root .. "/lua/lang", "**/*.lua", false, true)
    )
  )
do
  local mod = rel(p):gsub("^lua/", ""):gsub("%.lua$", ""):gsub("/", ".")
  if mod ~= "plugins.registry" and mod ~= "lang.shared" and not mod:match("_helpers$") and not imported[mod] then
    fail(("%s is never imported by plugins/registry.lua, so it is never loaded"):format(rel(p)))
  end
end

-- ── 3 and 4. escape hatches go through core/flags.lua ─────────────────────────
-- The registry is core/flags.lua plus its parts (core/flags_*.lua). Entries are read from the text of every part.
local function is_registry_file(r)
  return r == "lua/core/flags.lua" or r:match("^lua/core/flags_[%w_]+%.lua$") ~= nil
end
local registered = {}
for _, f in ipairs(files) do
  if is_registry_file(rel(f.path)) then
    for name in f.text:gmatch('name%s*=%s*"([%w_]+)"') do
      registered[name] = true
    end
  end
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
    -- A registry part only declares entries; it is not a reader, so its entries do not count as a use of a flag.
  local is_part = r:match("^lua/core/flags_[%w_]+%.lua$") ~= nil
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
  if not is_flags and not is_part then
    for name in pairs(registered) do
      if no_comments(f.text):find('"' .. name .. '"', 1, true) then
        read_anywhere[name] = true
      end
    end
  end
end

for name in pairs(registered) do
  if not read_anywhere[name] then
    fail(("flag %s is registered in the flag registry but nothing reads it"):format(name))
  end
end

-- ── 5. layer edges and cycles ──────────────────────────────────────────────────
-- Every module belongs to a layer by its name: core.*, config.*, toolchain.*, util.*, lang.*, plugins.*. A require may
-- follow only the edges below, and modules may not require each other in a cycle. tests/ and scripts/ are tooling, not
-- product: they may require anything.
local LAYER_EDGES = {
  core = { util = true, toolchain = true, config = "public" },
  config = { util = true, toolchain = true, core = "public" },
  toolchain = { util = true, core = "public" },
  util = { core = "public" },
  lang = { util = true, toolchain = true, core = "public" },
  plugins = { util = true, toolchain = true, lang = true, config = "public", core = "public" },
}
-- The modules that may be required across layers. flags is a leaf registry, reload is what :Reload runs, and theme and
-- dashboard are what the bootstrap and plugin specs read. Everything else in core and config is internal to its layer.
local PUBLIC = { ["core.flags"] = true, ["core.reload"] = true, ["config.theme"] = true, ["config.dashboard"] = true }
-- Core may load the plugin registry, and that is the only plugin module core may reach: the plugin manager entry point.
local COMPOSITION = { ["core.lazy"] = { ["plugins.registry"] = true } }
local LAYERS = { "core", "config", "toolchain", "util", "lang", "plugins" }

local function layer_of(mod)
  for _, layer in ipairs(LAYERS) do
    if mod == layer or mod:sub(1, #layer + 1) == layer .. "." then
      return layer
    end
  end
  return nil
end

local function allowed(from, to)
  if COMPOSITION[from] and COMPOSITION[from][to] then
    return true
  end
  local lf, lt = layer_of(from), layer_of(to)
  if lf == lt then
    return true
  end
  local edge = LAYER_EDGES[lf][lt]
  if edge == "public" then
    return PUBLIC[to] == true
  end
  return edge == true
end

local graph, scanned = {}, {}
for _, f in ipairs(files) do
  local mod = rel(f.path):match("^lua/(.+)%.lua$")
  if mod then
    mod = mod:gsub("/", ".")
    scanned[mod] = true
    graph[mod] = graph[mod] or {}
    for to in no_comments(f.text):gmatch("require%s*[%(,]?%s*[\"']([%w_%.%-]+)[\"']") do
      if layer_of(to) and to:sub(-1) ~= "." then
        graph[mod][to] = true
        if not allowed(mod, to) then
          fail(
            ("%s requires %s: the %s layer may not depend on the %s layer%s"):format(
              mod,
              to,
              layer_of(mod),
              layer_of(to),
              not PUBLIC[to] and " (only PUBLIC modules cross layers)" or ""
            )
          )
        end
      end
    end
  end
end

-- A cycle makes load order depend on which module is reached first, so none are allowed.
local state, found = {}, nil
local function visit(m, trail)
  state[m] = "open"
  trail[#trail + 1] = m
  local succ = {}
  for to in pairs(graph[m] or {}) do
    if scanned[to] then
      succ[#succ + 1] = to
    end
  end
  table.sort(succ)
  for _, to in ipairs(succ) do
    if state[to] == "open" then
      found = {}
      local started = false
      for _, t in ipairs(trail) do
        if t == to then
          started = true
        end
        if started then
          found[#found + 1] = t
        end
      end
      found[#found + 1] = to
      return
    elseif not state[to] then
      visit(to, trail)
      if found then
        return
      end
    end
  end
  state[m] = "done"
  trail[#trail] = nil
end
for m in pairs(scanned) do
  if not found and not state[m] then
    visit(m, {})
  end
end
if found then
  fail("require cycle: " .. table.concat(found, " -> "))
end
-- ── 6. paths named in headers and docs ───────────────────────────────────────

-- A path names a file under one of the local layers. Other lua/ paths (lazy.nvim's own lua/lazy/init.lua, a
-- plugin's runtime path) belong to other projects and are not checked.
local function local_path(p)
  local layer = p:match("^lua/([^/]+)/")
  return layer ~= nil and LOCAL[layer] == true
end

-- Every lua/ file names its own path on line 1, so a moved file cannot keep announcing its old location.
for _, f in ipairs(files) do
  local rp = rel(f.path)
  if rp:sub(1, 4) == "lua/" then
    local named = f.text:match("^%-%- (lua/[%w_%-/]+%.lua)")
    if named and named ~= rp then
      fail(("%s names %s on line 1, which is not its own path"):format(rp, named))
    end
  end
end

-- Every repo path named in a comment or a markdown file resolves to a file.
local sources = {}
for _, f in ipairs(files) do
  sources[#sources + 1] = { path = rel(f.path), text = f.text }
end
for _, p in ipairs(vim.fn.globpath(root, "*.md", false, true)) do
  sources[#sources + 1] = { path = rel(p), text = read(p) or "" }
end
for _, s in ipairs(sources) do
  for p in s.text:gmatch("lua/[%w_%-/]+%.lua") do
    if local_path(p) and not exists(root .. "/" .. p) then
      fail(("%s names %s, which does not exist"):format(s.path, p))
    end
  end
end

-- ── 7. every pcall reports its failure, or says why it may fail silently ───────

-- A pcall is accounted for when one of these appears within 25 lines of it (the call and the 24 after it), or when a
-- `-- expected: <reason>` comment sits on its line or in the two lines above. `return pcall(` hands its result to the
-- caller, which decides, so it is not checked here.
local REPORTS = { "send_notice", "vim.notify", ".send(", "notify(", "vim.health", "report(", "failed[" }
for _, f in ipairs(files) do
  local r = rel(f.path)
  if r:sub(1, 4) == "lua/" then
    local lines = {}
    for l in (f.text .. "\n"):gmatch("([^\n]*)\n") do
      lines[#lines + 1] = l
    end
    for i, l in ipairs(lines) do
      if l:find("pcall(", 1, true) and not l:match("^%s*%-%-") and not l:find("return pcall(", 1, true) then
        local window = table.concat(lines, "\n", i, math.min(i + 24, #lines))
        local reported = false
        for _, pat in ipairs(REPORTS) do
          if window:find(pat, 1, true) then
            reported = true
            break
          end
        end
        local explained = l:find("-- expected:", 1, true) ~= nil
        for k = math.max(1, i - 2), i - 1 do
          if lines[k]:find("-- expected:", 1, true) then
            explained = true
          end
        end
        if not reported and not explained then
          fail(
            ("%s:%d: a pcall whose failure is neither reported nor explained (add `-- expected: <reason>`)"):format(
              r,
              i
            )
          )
        end
      end
    end
  end
end

-- ── report ────────────────────────────────────────────────────────────────────

-- io.stdout, not print(): headless print() wraps at the 80-column screen and overwrites the wrapped part of a
-- long message, so a long finding could vanish from the report while the count still include
if #failures > 0 then
  table.sort(failures)
  io.stdout:write(("check_graph: %d problem(s)\n"):format(#failures))
  for _, msg in ipairs(failures) do
    io.stdout:write("  " .. msg .. "\n")
  end
  os.exit(1)
end
io.stdout:write(
  "check_graph: requires resolve, registry is complete, escape hatches go through core/flags.lua, layer edges and cycles hold\n"
)
