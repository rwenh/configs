-- lua/util/snippets.lua — LuaSnip snippet factory helpers

local send_notice = require("util.notify").send
local M = {}

-- ── M.ref ─────────────────────────────────────────────────────────────────────
--
---@param  n       integer   insert_node index to mirror
---@param  default string?   fallback when node n is empty (defaults to "")
---@return table|nil         valid LuaSnip node, or nil if LuaSnip unavailable
function M.ref(n, default)
  local ok, ls = pcall(require, "luasnip")
  if not ok then
    send_notice(
      "snippets",
      "M.ref(): LuaSnip unavailable — returning nil.\n"
        .. "M.ref() must only be called from a factory passed to M.load().",
      vim.log.levels.DEBUG
    )
    return nil
  end
  return ls.function_node(function(args)
    local val = args[1] and args[1][1]
    return (val and val ~= "") and val or (default or "")
  end, { n })
end

-- ── M.load ────────────────────────────────────────────────────────────────────
--
-- Load snippets for *ft* using a factory function.
-- The factory receives five arguments: (s, t, i, f, ref)
--
---@param ft      string    Neovim filetype
---@param factory function  (s, t, i, f, ref) → snippet list
---@param id      string?   stable id; a repeat load with the same (ft, id) REPLACES, never duplicates
function M.load(ft, factory, id)
  local ok, ls = pcall(require, "luasnip")
  if not ok then
    send_notice("snippets", string.format("LuaSnip not available — %s snippets skipped", ft), vim.log.levels.DEBUG)
    return
  end

  if type(factory) ~= "function" then
    vim.notify(
      string.format("[snippets] factory for '%s' must be a function, got %s", ft, type(factory)),
      vim.log.levels.WARN
    )
    return
  end

  local ok_factory, snippets = pcall(factory, ls.snippet, ls.text_node, ls.insert_node, ls.function_node, M.ref)

  if not ok_factory then
    send_notice("snippets", string.format("factory error for '%s': %s", ft, tostring(snippets)), vim.log.levels.WARN)
    return
  end

  if type(snippets) ~= "table" then
    vim.notify(
      string.format("[snippets] factory for '%s' returned %s, expected table", ft, type(snippets)),
      vim.log.levels.WARN
    )
    return
  end

  local clean_snippets = vim.tbl_filter(function(s)
    return s ~= nil
  end, snippets)

  -- `key` makes add_snippets idempotent: reloads/hot-swaps replace, not duplicate.
  local key = "nvim-ide:" .. ft .. ":" .. (id or "default")
  local ok_add, err = pcall(ls.add_snippets, ft, clean_snippets, { key = key })
  if not ok_add then
    send_notice("snippets", string.format("add_snippets failed for '%s': %s", ft, tostring(err)), vim.log.levels.WARN)
  end
end

-- ── Deferred registration ─────────────────────────────────────────────────────
--
-- lazy.nvim keeps only ONE `config` per plugin (last spec wins), so per-language
-- `{ "L3MON4D3/LuaSnip", config = ... }` specs overwrite each other. Lang files
-- call M.register() at file scope instead; completion.lua owns the single
-- LuaSnip config, which calls M.flush().
local _pending = {}
local _flushed = false

---@param ft      string
---@param factory function  (s, t, i, f, ref) → snippet list
---@param id      string?
function M.register(ft, factory, id)
  if type(ft) ~= "string" or ft == "" or type(factory) ~= "function" then
    send_notice("snippets", "register(ft: string, factory: function[, id])", vim.log.levels.WARN)
    return
  end
  id = id or "default"
  _pending[ft .. "\0" .. id] = { ft = ft, factory = factory, id = id }
  if _flushed then
    M.load(ft, factory, id)
  end -- LuaSnip already up: load now
end

--- Load everything queued so far. Idempotent (keyed add_snippets).
function M.flush()
  _flushed = true
  for _, e in pairs(_pending) do
    M.load(e.ft, e.factory, e.id)
  end
end

return M
