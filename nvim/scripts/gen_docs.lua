-- scripts/gen_docs.lua — regenerate the code-derived tables in MANIFEST.md so they cannot drift.
--
--   write: nvim --headless -u NONE "+luafile scripts/gen_docs.lua"
--   check: GEN_DOCS=check nvim --headless -u NONE "+luafile scripts/gen_docs.lua"   (exit 1 if stale)
--
-- Reads the flag registry (core/flags.lua and its parts) for escape hatches and the plugin inventory (scripts/lib/inventory.lua) for plugins.
-- It does not call lazy.nvim, install anything, or touch the network. Loading a spec module runs its file-scope
-- code, so that code must not depend on editor state (buffers, loaded plugins).
-- Versions come from lazy-lock.json and are not part of these tables.
--
-- Regions in MANIFEST.md, between <!-- BEGIN GENERATED:name --> and <!-- END GENERATED:name -->:
--   flags    every escape hatch in the flag registry (lua/core/flags.lua and its parts)
--   plugins  every plugin spec, grouped by phase, with its lazy.nvim trigger
--   modules  every Lua module with the purpose on its first line; a module without one fails the check
--
-- Only MANIFEST.md is written. README, KEYMAPS and CHANGELOG are maintained by hand.

local root = vim.fn.fnamemodify(debug.getinfo(1, "S").source:sub(2), ":p:h:h")
vim.opt.rtp:prepend(root)
local inv = dofile(root .. "/scripts/lib/inventory.lua")
local target = root .. "/MANIFEST.md"
local check_only = vim.env.GEN_DOCS == "check"

local function fail(msg)
  io.stderr:write("gen_docs: " .. msg .. "\n")
  vim.cmd("cquit 2")
end

local function esc(s)
  return (tostring(s):gsub("|", "\\|"):gsub("\n", " "))
end

local TRIGGER_KEYS = { "event", "cmd", "ft", "keys" }

-- ── Flags ─────────────────────────────────────────────────────────────────────

local function render_flags()
  local flags = require("core.flags")
  local out =
    { ('%d flags — set at the top of `init.lua`, before `require("core.bootstrap")`.'):format(#flags.list), "" }
  for _, group in ipairs(flags.groups) do
    table.insert(out, "**" .. group .. "**")
    table.insert(out, "")
    table.insert(out, "| Flag | Type | Default | Effect |")
    table.insert(out, "|------|------|---------|--------|")
    for _, f in ipairs(flags.list) do
      if f.group == group then
        table.insert(out, ("| `vim.g.%s` | %s | `%s` | %s |"):format(f.name, f.type, esc(f.default), esc(f.effect)))
      end
    end
    table.insert(out, "")
  end
  return table.concat(out, "\n")
end

-- ── Plugins ───────────────────────────────────────────────────────────────────

local function render_trigger(triggers, gated)
  local parts = {}
  if triggers.startup then
    parts = { "startup" }
  else
    for _, k in ipairs(TRIGGER_KEYS) do
      if triggers[k] then
        table.insert(parts, k)
      end
    end
    if #parts == 0 then
      parts = { "on-require" }
    end
  end
  local s = table.concat(parts, "+")
  if gated then
    s = s .. " (gated)"
  end
  return s
end

local function render_plugins()
  local top, deps = inv.collect()
  local groups = { core = {}, lang = {}, dep = {} }
  for _, rec in pairs(top) do
    table.insert(groups[rec.phase], rec)
  end
  for _, rec in pairs(deps) do
    table.insert(groups.dep, rec)
  end
  local titles = {
    { "core", "Core (Waves 1–2): UI, editor, completion, LSP, treesitter, git, DAP, test, workflow" },
    { "lang", "Languages (Wave 3): per-language specs" },
    { "dep", "Dependencies (pulled in by the plugins above)" },
  }
  local total = 0
  for _ in pairs(top) do
    total = total + 1
  end
  for _ in pairs(deps) do
    total = total + 1
  end
  local out = {}
  for _, t in ipairs(titles) do
    local rows = groups[t[1]]
    table.sort(rows, function(a, b)
      return a.name < b.name
    end)
    table.insert(out, ("**%s** — %d"):format(t[2], #rows))
    table.insert(out, "")
    table.insert(out, "| Plugin | Repo | Spec | Loads on |")
    table.insert(out, "|--------|------|------|----------|")
    for _, r in ipairs(rows) do
      table.insert(
        out,
        ("| %s | `%s` | %s | %s |"):format(esc(r.name), esc(r.repo), r.spec, render_trigger(r.triggers, r.gated))
      )
    end
    table.insert(out, "")
  end
  table.insert(
    out,
    1,
    ("%d plugins. `Loads on` = lazy.nvim trigger (startup / event / cmd / ft / keys / on-require); `gated` = installed only when its `cond` holds. lazy.nvim itself is installed by core/bootstrap.lua and is not listed."):format(
      total
    )
  )
  table.insert(out, 2, "")
  return table.concat(out, "\n")
end

-- ── Write or check ────────────────────────────────────────────────────────────

local function read(p)
  local f = io.open(p, "r")
  if not f then
    return nil
  end
  local s = f:read("*a")
  f:close()
  return s
end

-- One row per Lua module: its path and the purpose on line 1 (`-- lua/path.lua — purpose`).
local PURPOSE_MAX = 110
local function render_modules()
  local rows = { "| Module | Purpose |", "|---|---|" }
  local files = vim.fn.globpath(root .. "/lua", "**/*.lua", false, true)
  table.sort(files)
  for _, f in ipairs(files) do
    local rel = f:sub(#root + 2)
    local first = (read(f) or ""):match("^[^\n]*") or ""
    local purpose = first:match("^%-%- lua/%S+%.lua — (.+)$")
    if not purpose then
      fail(rel .. " has no purpose on line 1 (expected: -- " .. rel .. " — purpose)")
    end
    if #purpose > PURPOSE_MAX then
      fail(rel .. " has a purpose of " .. #purpose .. " characters; the limit is " .. PURPOSE_MAX)
    end
    rows[#rows + 1] = ("| `%s` | %s |"):format(rel, esc(purpose))
  end
  return table.concat(rows, "\n")
end

local function replace_region(text, name, body)
  local b, e = ("<!-- BEGIN GENERATED:%s -->"):format(name), ("<!-- END GENERATED:%s -->"):format(name)
  local i, j = text:find(b, 1, true), text:find(e, 1, true)
  if not i or not j or j < i then
    return nil, "markers for '" .. name .. "' not found in MANIFEST.md"
  end
  return text:sub(1, i + #b - 1) .. "\n" .. body .. "\n" .. text:sub(j)
end

local function main()
  local text = read(target)
  if not text then
    fail("cannot read " .. target)
  end

  local new = text
  for _, item in ipairs({
    { "flags", render_flags() },
    { "plugins", render_plugins() },
    { "modules", render_modules() },
  }) do
    local replaced, why = replace_region(new, item[1], item[2])
    if not replaced then
      fail(why)
    end
    new = replaced
  end

  if check_only then
    if new == text then
      print("gen_docs: MANIFEST.md generated sections are up to date")
      return 0
    end
    print("gen_docs: STALE: MANIFEST.md (run scripts/gen_docs.lua)")
    return 1
  end
  local f = assert(io.open(target, "w"))
  f:write(new)
  f:close()
  print("gen_docs: MANIFEST.md updated")
  return 0
end

-- Any error must end the process: a headless editor otherwise waits forever after an error in +luafile.
local ok, code = pcall(main)
if not ok then
  io.stderr:write("gen_docs: " .. tostring(code) .. "\n")
  vim.cmd("cquit 2")
end
vim.cmd(code == 0 and "qa!" or ("cquit " .. tostring(code)))
