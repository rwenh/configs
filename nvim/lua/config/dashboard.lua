-- lua/config/dashboard.lua — the start screen: its header, its quote, and :DashboardReload.
--
-- The snacks.nvim spec (plugins/ui.lua) calls build_header(); this module owns the rest.

-- ── Header ────────────────────────────────────────────────────────────────
local send_notice = require("util.notify").send
local M = {}
local _custom_header = nil

---@param lines string|string[]
function M.set_header(lines)
  if type(lines) == "table" then
    _custom_header = table.concat(lines, "\n")
  elseif type(lines) == "string" then
    _custom_header = lines
  else
    send_notice("ui", "M.set_header(): expected string or string[]", vim.log.levels.WARN)
    return
  end
end

function M.reload_dashboard()
  if vim.bo.filetype ~= "snacks_dashboard" then
    send_notice("ui", "Not currently viewing the dashboard — nothing to reload", vim.log.levels.INFO)
    return
  end

  local ok, snacks = pcall(require, "snacks")
  if not ok then
    send_notice("ui", "snacks.nvim not loaded — dashboard reload unavailable", vim.log.levels.WARN)
    return
  end

  local reload_ok = pcall(function()
    vim.cmd("enew")
    snacks.dashboard.open({ preset = { header = M.build_header() } })
  end)

  if reload_ok then
    send_notice("ui", "Dashboard reloaded", vim.log.levels.INFO)
  else
    send_notice("ui", "snacks.dashboard.open() failed while reloading", vim.log.levels.WARN)
  end
end

function M.build_header()
  if _custom_header then
    -- expected: the plugin may not be installed
    local ok, Q = pcall(require, "util.quotes")
    if ok then
      local q = Q.session()
      local fmt = Q.formatted(q)
      local indented = vim.tbl_map(function(l)
        return "  " .. l
      end, vim.split(fmt, "\n", { plain = true }))
      return _custom_header .. "\n\n" .. table.concat(indented, "\n")
    end
    return _custom_header
  end

  local ver = tostring(vim.g.nvim_ide_version or "?")
  local logo = {
    "╔══════════════════════════════════════════════════════════════╗",
    "║  ███╗   ██╗██╗   ██╗██╗███╗   ███╗ ██╗██████╗ ███████╗     ║",
    "║  ████╗  ██║██║   ██║██║████╗ ████║ ██║██╔══██╗██╔════╝     ║",
    "║  ██╔██╗ ██║██║   ██║██║██╔████╔██║ ██║██║  ██║█████╗       ║",
    "║  ██║╚██╗██║╚██╗ ██╔╝██║██║╚██╔╝██║ ██║██║  ██║██╔══╝       ║",
    "║  ██║ ╚████║ ╚████╔╝ ██║██║ ╚═╝ ██║ ██║██████╔╝███████╗     ║",
    "║  ╚═╝  ╚═══╝  ╚═══╝  ╚═╝╚═╝     ╚═╝ ╚═╝╚═════╝ ╚══════╝    ║",
    "║                                                              ║",
    string.format("║  [ LSP ]  [ DAP ]  [ TREESITTER ]  [ 20+ LANGS ]  v%-5s║", ver),
    "╚══════════════════════════════════════════════════════════════╝",
  }
  local header = table.concat(logo, "\n")
  -- expected: the plugin may not be installed
  local ok, Q = pcall(require, "util.quotes")
  if ok then
    local q = Q.session()
    local fmt = Q.formatted(q)
    local indented = vim.tbl_map(function(l)
      return "  " .. l
    end, vim.split(fmt, "\n", { plain = true }))
    header = header .. "\n\n" .. table.concat(indented, "\n")
  end
  return header
end

vim.api.nvim_create_user_command("DashboardReload", function()
  M.reload_dashboard()
end, { desc = "Hot-reload the snacks dashboard with current header" })

return M
