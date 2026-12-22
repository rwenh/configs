-- lua/config/keymaps.lua — global keymaps. The bindings live in lua/config/keymaps/, one file per area,
-- loaded in the order below.
--
-- ── Conflict tracking (registration-time, not a post-hoc scan) ────────────────
--
-- Neovim maps these by default; this config rebinds them on purpose (see KEYMAPS.md), so they are not conflicts.
--- Core maps that something else has replaced since this module set them. Run after plugins load, so
--- plugin keys are included; the registration-time log above cannot see them.
---@return { mode: string, lhs: string, desc: string?, now: string }[]
-- Once plugins have loaded, say so if a plugin replaced a core map. Silent when there is none.
-- ── Basic editing ──────────────────────────────────────────────────────────────
-- ── Window management ─────────────────────────────────────────────────────────
-- ── Buffer management ─────────────────────────────────────────────────────────
-- ── Telescope ─────────────────────────────────────────────────────────────────
-- ── Git ───────────────────────────────────────────────────────────────────────
-- ── Debug (DAP) ───────────────────────────────────────────────────────────────
-- One table of { lhs, desc, rhs }. Each rhs loads nvim-dap, dap-ui or dap.ui.widgets on first use.
-- ── Run & test ────────────────────────────────────────────────────────────────
-- ── Terminal ──────────────────────────────────────────────────────────────────
-- Each area loads inside pcall, so one broken area leaves the others bound. The base module must load first.

local DOMAINS = {
  "config.keymaps.base",
  "config.keymaps.basics",
  "config.keymaps.telescope",
  "config.keymaps.git",
  "config.keymaps.debug",
  "config.keymaps.terminal",
  "config.keymaps.ui_toggles",
  "config.keymaps.search",
  "config.keymaps.harpoon",
  "config.keymaps.flash",
  "config.keymaps.utilities",
  "config.keymaps.todo",
  "config.keymaps.ui_plugins",
}

for _, mod in ipairs(DOMAINS) do
  local ok, err = pcall(require, mod)
  if not ok then
    require("util.notify").send("keymaps", ("%s failed to load: %s"):format(mod, tostring(err)), vim.log.levels.ERROR)
  end
end
-- ── UI toggles ────────────────────────────────────────────────────────────────
-- ── Search & replace ──────────────────────────────────────────────────────────
-- ── Harpoon ───────────────────────────────────────────────────────────────────
-- ── Flash ─────────────────────────────────────────────────────────────────────
-- ── Utilities ─────────────────────────────────────────────────────────────────
-- ── TODO comments ─────────────────────────────────────────────────────────────
-- ── Noice ─────────────────────────────────────────────────────────────────────
-- ── Focus ─────────────────────────────────────────────────────────────────────
