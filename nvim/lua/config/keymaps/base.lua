-- lua/config/keymaps/base.lua — shared helpers for the keymap areas: conflict tracking, the
-- lazy-call wrappers, :KeymapHealth and the post-plugin conflict report. Loaded first by config/keymaps.lua.

-- lua/config/keymaps.lua — global keymaps
--

local send_notice = require("util.notify").send
local flags = require("core.flags")
local try = require("util.notify").try
local function lazy(mod, tag)
  return function(fn)
    return function()
      local ok, m = pcall(require, mod)
      if not ok then
        vim.notify(tag .. " not loaded", vim.log.levels.WARN)
        return
      end
      local ok2, err = pcall(fn, m)
      if not ok2 then
        vim.notify(tag .. " " .. tostring(err), vim.log.levels.WARN)
      end
    end
  end
end

local dap_call = lazy("dap", "[dap] nvim-dap")
local dapui_call = lazy("dapui", "[dap] nvim-dap-ui")
local widget_call = lazy("dap.ui.widgets", "[dap] nvim-dap")
local spectre_call = lazy("spectre", "[spectre] not loaded")
local harpoon_call = lazy("harpoon", "[harpoon] not loaded")
local todo_call = lazy("todo-comments", "[todo-comments]")
local flash_call = lazy("flash", "[flash] not loaded")
local focus_call = lazy("config.focus", "[focus]")

-- ── Conflict tracking (registration-time, not a post-hoc scan) ────────────────
--
local _conflict_log = {}

-- Neovim maps these by default; this config rebinds them on purpose (see KEYMAPS.md), so they are not conflicts.
local INTENDED_REBINDS = { ["]b"] = true, ["[b"] = true, ["]t"] = true, ["[t"] = true }

local function record_conflict_if_any(mode, lhs, rhs, desc)
  if INTENDED_REBINDS[lhs] then
    return
  end
  local modes = type(mode) == "table" and mode or { mode }
  for _, m in ipairs(modes) do
    local existing = vim.fn.maparg(lhs, m, false, true)
    if existing and existing.lhs and existing.buffer == 0 then
      local is_same
      if existing.callback and type(rhs) == "function" then
        is_same = (existing.callback == rhs)
      elseif not existing.callback and type(rhs) ~= "function" then
        is_same = (existing.rhs == tostring(rhs))
      else
        is_same = false
      end
      if not is_same and desc and existing.desc == desc then
        is_same = true
      end
      if not is_same then
        table.insert(_conflict_log, {
          mode = m,
          lhs = lhs,
          existing_desc = existing.desc and existing.desc ~= "" and existing.desc or "(no description)",
          new_desc = desc or "(no description)",
        })
      end
    end
  end
end

local _registered = {} -- { mode, lhs, desc } for every global map this module sets

local function map(mode, lhs, rhs, opts)
  record_conflict_if_any(mode, lhs, rhs, opts and opts.desc)
  vim.keymap.set(mode, lhs, rhs, opts)
  local desc = opts and opts.desc
  for _, m in ipairs(type(mode) == "table" and mode or { mode }) do
    _registered[#_registered + 1] = { mode = m, lhs = lhs, desc = desc }
  end
end

--- Core maps that something else has replaced since this module set them. Run after plugins load, so
--- plugin keys are included; the registration-time log above cannot see them.
---@return { mode: string, lhs: string, desc: string?, now: string }[]
local function overwritten()
  local out = {}
  for _, r in ipairs(_registered) do
    local now = vim.fn.maparg(r.lhs, r.mode, false, true)
    if now and now.lhs and now.buffer == 0 and now.desc ~= r.desc then
      out[#out + 1] = { mode = r.mode, lhs = r.lhs, desc = r.desc, now = now.desc or "(no description)" }
    end
  end
  return out
end

vim.api.nvim_create_user_command("KeymapHealth", function()
  local lines = {}
  if #_conflict_log > 0 then
    lines[#lines + 1] = string.format("[keymaps] %d conflict(s) seen while registering core keymaps:", #_conflict_log)
    for _, c in ipairs(_conflict_log) do
      lines[#lines + 1] =
        string.format("  mode=%-2s lhs=%-15s %q overwrote %q", c.mode, c.lhs, c.new_desc, c.existing_desc)
    end
  end
  local replaced = overwritten()
  if #replaced > 0 then
    lines[#lines + 1] = string.format("[keymaps] %d core keymap(s) replaced after registration:", #replaced)
    for _, o in ipairs(replaced) do
      lines[#lines + 1] = string.format("  mode=%-2s lhs=%-15s core %q, now %q", o.mode, o.lhs, o.desc or "", o.now)
    end
  end
  if #lines == 0 then
    send_notice("keymaps", "No conflicts: every core keymap is still the one this config set.", vim.log.levels.INFO)
    return
  end
  vim.notify(table.concat(lines, "\n"), vim.log.levels.WARN)
end, { desc = "Show core keymaps that conflicted or were replaced" })

-- Once plugins have loaded, say so if a plugin replaced a core map. Silent when there is none.
vim.api.nvim_create_autocmd("User", {
  pattern = "LazyDone",
  once = true,
  callback = function()
    local n = #overwritten()
    if n > 0 then
      send_notice(
        "keymaps",
        ("%d core keymap(s) replaced by plugins; run :KeymapHealth"):format(n),
        vim.log.levels.WARN
      )
    end
  end,
  desc = "Report core keymaps that a plugin replaced",
})

return {
  map = map,
  lazy = lazy,
  send_notice = send_notice,
  flags = flags,
  try = try,
  dap_call = dap_call,
  dapui_call = dapui_call,
  widget_call = widget_call,
  spectre_call = spectre_call,
  harpoon_call = harpoon_call,
  todo_call = todo_call,
  flash_call = flash_call,
  focus_call = focus_call,
}
