-- scripts/startup_smoke.lua — start the repo's own init.lua with lazy.nvim, and report what loaded.
--
--   nvim --headless -u scripts/startup_smoke.lua
--
-- Plugins are registered but not installed (install.missing = false), so no plugin is downloaded. The first run
-- clones lazy.nvim, which needs network; check.sh does not run this script for that reason. Exits 1 when no plugin
-- spec registers. Every warning and error startup raised is printed, except the expected "not installed" notices.
-- Set WRONG_FLAG=1 to inject a wrong-typed escape hatch and check that its notice appears.

local repo = vim.fn.fnamemodify(debug.getinfo(1, "S").source:sub(2), ":p:h:h")
local messages = {}
vim.notify = function(msg, level)
  messages[#messages + 1] = { level = level or vim.log.levels.INFO, msg = tostring(msg) }
end

vim.opt.rtp:prepend(repo)
package.preload["core.lazy"] = function()
  local m = dofile(repo .. "/lua/core/lazy.lua")
  local real_setup = m.setup
  m.setup = function(overrides)
    return real_setup(vim.tbl_deep_extend("force", {
      install = { missing = false },
      checker = { enabled = false },
      change_detection = { enabled = false },
    }, overrides or {}))
  end
  return m
end

if vim.env.WRONG_FLAG == "1" then
  vim.g.format_timeout_ms = "soon"
end

dofile(repo .. "/init.lua")
vim.wait(500, function()
  return false
end, 20)

local ok, lazy = pcall(require, "lazy")
local count = ok and #lazy.plugins() or 0
print(("startup_smoke: %d plugin specs registered"):format(count))

local not_installed = 0
for _, m in ipairs(messages) do
  if m.msg:find("is not installed", 1, true) then
    not_installed = not_installed + 1
  elseif m.level >= vim.log.levels.WARN then
    print(("startup_smoke: level %d: %s"):format(m.level, (m.msg:gsub("\n", " | "))))
  end
end
print(("startup_smoke: %d 'not installed' notices (expected, nothing is installed)"):format(not_installed))
vim.cmd(count > 0 and "qa!" or "cquit 1")
