-- lua/config/commands.lua — user commands
--

local send_notice = require("util.notify").send
local try = require("util.notify").try
local cmd = vim.api.nvim_create_user_command

local flags = require("core.flags")
local MASON_PACKAGES = require("toolchain.packages")

local function copy_path(expand_fmt, label)
  return function()
    local p = vim.fn.expand(expand_fmt)
    if p == "" then
      vim.notify("[" .. label .. "] no file path available", vim.log.levels.WARN)
      return
    end
    try(label, function()
      vim.fn.setreg("+", p)
      vim.notify("[" .. label .. "] copied: " .. p)
    end)
  end
end

local function make_toggle(wo_key, display_name)
  return function()
    try(display_name, function()
      vim.wo[wo_key] = not vim.wo[wo_key]
      vim.notify(display_name .. ": " .. (vim.wo[wo_key] and "on" or "off"))
    end)
  end
end

-- ── :Health ───────────────────────────────────────────────────────────────────
cmd("Health", function()
  local ok_ver, version = pcall(vim.version)
  local ok_os, os_info = pcall(vim.uv.os_uname)
  local ok_lsp, clients = pcall(vim.lsp.get_clients)
  local ok_mem, mem = pcall(function()
    return collectgarbage("count") / 1024
  end)
  local lines = {
    "=== Neovim Health ===",
    string.format(
      "%-12s: %s",
      "nvim",
      ok_ver and string.format("v%d.%d.%d", version.major, version.minor, version.patch) or "unknown"
    ),
    string.format("%-12s: %s", "os", ok_os and os_info.sysname or "unknown"),
    string.format(
      "%-12s: %s",
      "lsp",
      ok_lsp and (#clients > 0 and string.format("%d active", #clients) or "none") or "unknown"
    ),
    string.format("%-12s: %s", "memory", ok_mem and string.format("%.1fMB", mem) or "unknown"),
    string.format("%-12s: %s", "ide ver", tostring(vim.g.nvim_ide_version or "unknown")),
    "",
    "Full check: :checkhealth core",
  }
  vim.notify(table.concat(lines, "\n"), vim.log.levels.INFO)
end, { desc = "Show health status (full: :checkhealth core)" })

-- ── :Format ───────────────────────────────────────────────────────────────────
--
cmd("Format", function(opts)
  local fmt = require("util.format")
  if opts.range > 0 then
    fmt.run({ line1 = opts.line1, line2 = opts.line2 })
  else
    fmt.run({})
  end
end, { range = true, desc = "Format file or range" })

-- ── :Reload ───────────────────────────────────────────────────────────────────
-- Real module hot-swap (clears package.loaded, re-requires, atomic rollback).
-- :luafile does NOT do this — it discards the module's return value.
cmd("Reload", function(opts)
  require("core.reload").reload(opts.args, opts.bang)
end, {
  nargs = 1,
  bang = true,
  complete = function(lead)
    return require("core.reload").complete(lead)
  end,
  desc = "Hot-swap a module: :Reload util.runner | :Reload util.*",
})

-- ── :ProjectRoot ──────────────────────────────────────────────────────────────
cmd("ProjectRoot", function()
  local ok, path_util = pcall(require, "util.path")
  if not ok then
    vim.notify("path.lua not available", vim.log.levels.ERROR)
    return
  end
  local root = path_util.find_root()
  if not root then
    vim.notify("Could not determine project root", vim.log.levels.WARN)
    return
  end
  try("ProjectRoot", function()
    vim.cmd.lcd(root)
    vim.notify("Project root: " .. root)
  end)
end, { desc = "LCD to project root (window-local)" })

cmd("CopyPath", copy_path("%:p", "CopyPath"), { desc = "Copy absolute file path" })
cmd("CopyRelPath", copy_path("%:.", "CopyRelPath"), { desc = "Copy relative file path" })

-- ── :ProjConfRecheck ──────────────────────────────────────────────────────────
cmd("ProjConfRecheck", function()
  require("util.projconf").recheck()
  require("util.dburl").recheck()
  send_notice("projconf", "project files will be checked again on next use (run :trust first if you changed one)")
end, { desc = "Re-check declined project files (after :trust)" })

-- ── :BufOnly ──────────────────────────────────────────────────────────────────
-- Asks (y/n/c) about each modified buffer:
--   y — save, then delete
--   n — delete without saving
--   c — cancel the rest of the operation

--- Handle one buffer. Returns "deleted", "skipped" (kept, or could not be deleted; the operation goes on) or "cancel".
---@param buf integer
---@return "deleted"|"skipped"|"cancel"
local function bufonly_one(buf)
  if not vim.bo[buf].modified then
    local ok_del = pcall(vim.api.nvim_buf_delete, buf, { force = false })
    return ok_del and "deleted" or "skipped"
  end

  local name = vim.api.nvim_buf_get_name(buf)
  local label = name ~= "" and vim.fn.fnamemodify(name, ":~:.") or ("[buf " .. buf .. "]")
  local answer =
    vim.fn.input("BufOnly: '" .. label .. "' has unsaved changes. Save? [y]es / [n]o (discard) / [c]ancel: ")
  vim.cmd("redraw") -- clear the cmdline

  if answer == "y" or answer == "Y" then
    local save_ok, save_err = pcall(vim.api.nvim_buf_call, buf, function()
      vim.cmd("write")
    end)
    if not save_ok then
      send_notice("BufOnly", "Could not save '" .. label .. "': " .. tostring(save_err), vim.log.levels.WARN)
      return "skipped"
    end
    local ok_del = pcall(vim.api.nvim_buf_delete, buf, { force = false })
    return ok_del and "deleted" or "skipped"
  end

  if answer == "n" or answer == "N" then
    local ok_del = pcall(vim.api.nvim_buf_delete, buf, { force = true })
    return ok_del and "deleted" or "skipped"
  end

  -- 'c', empty, or any other input cancels the operation.
  return "cancel"
end

cmd("BufOnly", function()
  local current = vim.api.nvim_get_current_buf()
  local ok, buffers = pcall(vim.api.nvim_list_bufs)
  if not ok then
    vim.notify("Failed to list buffers", vim.log.levels.ERROR)
    return
  end

  local deleted = 0
  for _, buf in ipairs(buffers) do
    if buf ~= current and vim.api.nvim_buf_is_loaded(buf) then
      local result = bufonly_one(buf)
      if result == "cancel" then
        send_notice("BufOnly", string.format("Cancelled. %d buffer(s) deleted so far.", deleted))
        return
      end
      if result == "deleted" then
        deleted = deleted + 1
      end
    end
  end

  send_notice("BufOnly", string.format("Deleted %d buffer(s).", deleted))
end, { desc = "Delete all other buffers (prompts for unsaved)" })

cmd("CleanUp", function()
  collectgarbage("collect")
  vim.notify(string.format("Memory: %.1fMB", collectgarbage("count") / 1024))
end, { desc = "Run Lua garbage collection" })

cmd("ToggleWrap", make_toggle("wrap", "Wrap"), { desc = "Toggle line wrap" })
cmd("ToggleSpell", make_toggle("spell", "Spell"), { desc = "Toggle spell check" })

cmd("ToggleDiagnostics", function()
  local bufnr = vim.api.nvim_get_current_buf()
  local is_enabled
  local ok1 = pcall(function()
    is_enabled = vim.diagnostic.is_enabled({ bufnr = bufnr })
  end)
  if not ok1 then
    local ok2 = pcall(function()
      is_enabled = vim.diagnostic.is_enabled()
    end)
    if not ok2 then
      vim.notify("Failed to check diagnostic status", vim.log.levels.ERROR)
      return
    end
  end
  try("ToggleDiagnostics", function()
    if is_enabled then
      vim.diagnostic.enable(false, { bufnr = bufnr })
      vim.notify("Diagnostics: disabled")
    else
      vim.diagnostic.enable(true, { bufnr = bufnr })
      vim.notify("Diagnostics: enabled")
    end
  end)
end, { desc = "Toggle diagnostics (buffer-local)" })

cmd("ToggleAutoformat", function()
  try("ToggleAutoformat", function()
    flags.set("disable_autoformat", not flags.get("disable_autoformat"))
    vim.notify("Autoformat: " .. (flags.get("disable_autoformat") and "disabled" or "enabled"))
  end)
end, { desc = "Toggle format-on-save" })

cmd("ToggleAutoCd", function()
  try("ToggleAutoCd", function()
    flags.set("auto_cd_root", not flags.get("auto_cd_root"))
    vim.notify("AutoCdRoot: " .. tostring(flags.get("auto_cd_root")))
  end)
end, { desc = "Toggle auto-cd to project root" })

cmd("TelescopeResume", function()
  local ok, telescope = pcall(require, "telescope.builtin")
  if not ok then
    vim.notify("telescope not available", vim.log.levels.ERROR)
    return
  end
  try("TelescopeResume", telescope.resume)
end, { desc = "Resume last telescope picker" })

-- ── :MasonInstallAll ──────────────────────────────────────────────────────────
--
if vim.g._mason_install_running == nil then
  vim.g._mason_install_running = false
end

cmd("MasonInstallAll", function(opts)
  local dry_run = opts.args and opts.args:find("dry-run", 1, true) ~= nil

  local ok, registry = pcall(require, "mason-registry")
  if not ok then
    vim.notify("mason-registry not available", vim.log.levels.ERROR)
    return
  end

  if not dry_run and vim.g._mason_install_running then
    vim.notify("MasonInstallAll is already running — please wait", vim.log.levels.WARN)
    return
  end

  local pkgs = MASON_PACKAGES.get("all")

  -- ── Dry-run mode ──────────────────────────────────────────────────────────
  if dry_run then
    local to_install, already = {}, {}
    for _, pkg_name in ipairs(pkgs) do
      -- expected: the package may not be in the registry
      local ok_pkg, pkg = pcall(function()
        return registry.get_package(pkg_name)
      end)
      if ok_pkg and pkg then
        if pkg:is_installed() then
          table.insert(already, pkg_name)
        else
          table.insert(to_install, pkg_name)
        end
      end
    end
    local lines = { "MasonInstallAll dry-run:" }
    if #to_install > 0 then
      table.insert(lines, "\nWould install (" .. #to_install .. "):")
      for _, n in ipairs(to_install) do
        table.insert(lines, "  • " .. n)
      end
    else
      table.insert(lines, "\nAll packages already installed.")
    end
    if #already > 0 then
      table.insert(lines, "\nAlready installed (" .. #already .. "):")
      for _, n in ipairs(already) do
        table.insert(lines, "  ✓ " .. n)
      end
    end
    vim.notify(table.concat(lines, "\n"), vim.log.levels.INFO)
    return
  end

  -- ── Live install mode ─────────────────────────────────────────────────────
  vim.g._mason_install_running = true

  local TIMEOUT_MS = flags.at_least("mason_install_timeout_ms", 1)

  local total = #pkgs
  local pending = 0
  local done = 0
  local failed = {}
  local timer = nil

  local function progress_msg()
    return string.format(
      "MasonInstallAll: %d / %d done%s",
      done,
      total,
      #failed > 0 and (" | failed: " .. #failed) or ""
    )
  end

  local function finish()
    if timer then
      -- expected: the timer may already be closed
      pcall(function()
        timer:stop()
        timer:close()
      end)
      timer = nil
    end
    vim.g._mason_install_running = false -- safe: pending is 0 here
    if #failed > 0 then
      vim.notify(
        string.format("MasonInstallAll: %d/%d done. Failed: %s", done, total, table.concat(failed, ", ")),
        vim.log.levels.WARN
      )
    else
      vim.notify(string.format("MasonInstallAll: all %d packages installed.", done), vim.log.levels.INFO)
    end
  end

  local function check_done()
    if pending <= 0 then
      finish()
    end
  end

  -- A stall timer. It is re-armed each time a package finishes, so a long batch that keeps making progress
  -- never times out. It fires only when nothing has finished for TIMEOUT_MS.
  local function arm()
    if timer then
      -- expected: the timer may already be closed
      pcall(function()
        timer:stop()
        timer:close()
      end)
    end
    timer = vim.uv.new_timer()
    timer:start(
      TIMEOUT_MS,
      0,
      vim.schedule_wrap(function()
        vim.notify(
          string.format(
            "MasonInstallAll: no package finished for %.1fs (%d pending).\n"
              .. "Pending installs may still complete in the background.\n"
              .. "Raise the stall limit: vim.g.mason_install_timeout_ms = %d",
            TIMEOUT_MS / 1000,
            pending,
            TIMEOUT_MS * 2
          ),
          vim.log.levels.WARN
        )
        if timer then
          -- expected: the timer may already be closed
          pcall(function()
            timer:stop()
            timer:close()
          end)
          timer = nil
        end
        -- Release the lock: Mason serialises duplicate installs itself.
        vim.g._mason_install_running = false
      end)
    )
  end
  arm()

  for _, pkg_name in ipairs(pkgs) do
    local ok_pkg, pkg = pcall(function()
      return registry.get_package(pkg_name)
    end)
    if not ok_pkg or not pkg then
      vim.notify("Not in registry: " .. pkg_name, vim.log.levels.WARN)
      table.insert(failed, pkg_name)
      done = done + 1
    elseif pkg:is_installed() then
      done = done + 1
    else
      pending = pending + 1
      vim.notify("Installing " .. pkg_name .. "… " .. progress_msg(), vim.log.levels.INFO)
      local ok_inst, installer = pcall(function()
        return pkg:install()
      end)
      if not ok_inst or type(installer) ~= "table" then
        pending = pending - 1
        done = done + 1
        table.insert(failed, pkg_name)
        vim.notify(string.format("%s ✗ (install() failed: %s)", pkg_name, tostring(installer)), vim.log.levels.ERROR)
        check_done()
      else
        local ok_once = pcall(function()
          installer:once(
            "closed",
            vim.schedule_wrap(function()
              arm()
              pending = pending - 1
              done = done + 1
              if pkg:is_installed() then
                vim.notify(pkg_name .. " ✓  " .. progress_msg(), vim.log.levels.INFO)
              else
                table.insert(failed, pkg_name)
                vim.notify(pkg_name .. " ✗  " .. progress_msg(), vim.log.levels.ERROR)
              end
              check_done()
            end)
          )
        end)
        if not ok_once then
          pending = pending - 1
          done = done + 1
          table.insert(failed, pkg_name)
          vim.notify(pkg_name .. " ✗ (listener failed)", vim.log.levels.ERROR)
          check_done()
        end
      end
    end
  end

  check_done()
end, { nargs = "?", desc = "Install all Mason packages (use 'dry-run' to preview)" })
