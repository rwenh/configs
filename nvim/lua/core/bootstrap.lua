-- lua/core/bootstrap.lua — bootstrap configuration (loads FIRST)
--
-- Responsibilities:
--   1. Set leader keys (must precede any plugin loading).
--   2. Stamp vim.g.nvim_ide_version.
--   3. Stamp vim.g._nvim_active_theme.
--   4. Clone lazy.nvim if missing, at the commit lazy-lock.json pins, with an offline fallback.
--      A first install is pinned; an existing install is left at whatever it is on.
--

local flags = require("core.flags")
local VERSION = (function()
  local root = vim.fn.fnamemodify(debug.getinfo(1, "S").source:sub(2), ":p:h:h:h")
  -- expected: the file may be missing or unreadable
  local ok, lines = pcall(vim.fn.readfile, root .. "/VERSION")
  local v = ok and lines[1] and vim.trim(lines[1]) or nil
  if not v or not v:match("^%d+%.%d+%.%d+$") then
    error("bootstrap: no semantic version in " .. root .. "/VERSION", 0)
  end
  return v
end)()
local LAZY_URL = "https://github.com/folke/lazy.nvim.git"
-- The pin is read from lazy-lock.json, the one place it is written. A missing or malformed lock stops the
-- bootstrap with an error instead of guessing a commit.
local LAZY_COMMIT = (function()
  local root = vim.fn.fnamemodify(debug.getinfo(1, "S").source:sub(2), ":p:h:h:h")
  -- expected: the file may be missing or unreadable
  local ok, lines = pcall(vim.fn.readfile, root .. "/lazy-lock.json")
  local ok_json, lock = false, nil
  if ok then
    -- expected: an unreadable lock file is reported by the error below
    ok_json, lock = pcall(vim.json.decode, table.concat(lines, "\n"))
  end
  local entry = ok_json and type(lock) == "table" and lock["lazy.nvim"] or nil
  if type(entry) ~= "table" or type(entry.commit) ~= "string" then
    error("bootstrap: no lazy.nvim commit in " .. root .. "/lazy-lock.json", 0)
  end
  return entry.commit
end)()

vim.g.nvim_ide_version = VERSION

-- ── Leader keys ───────────────────────────────────────────────────────────────
vim.g.mapleader = " "
vim.g.maplocalleader = " "

-- ── Theme stamp ───────────────────────────────────────────────────────────────
vim.g._nvim_active_theme = (function()
  -- expected: the plugin may not be installed
  local ok, t = pcall(require, "config.theme")
  return (ok and t.config and t.config.theme) or "tokyonight"
end)()

-- ── Paths ─────────────────────────────────────────────────────────────────────
local lazypath = vim.fn.stdpath("data") .. "/lazy/lazy.nvim"
local cachepath = vim.fn.stdpath("data") .. "/lazy-cache/lazy.nvim"

-- ── Checkout validity ────────────────────────────────────────────────────────
-- Checks the files, not git, so startup runs no subprocess. The pin is checked where a commit is chosen.
local function clone_looks_valid(path)
  return vim.uv.fs_stat(path .. "/.git") ~= nil and vim.fn.filereadable(path .. "/lua/lazy/init.lua") == 1
end

local function head_commit(path)
  local head = vim.fn.system({ "git", "-C", path, "rev-parse", "HEAD" })
  return vim.v.shell_error == 0 and vim.trim(head) or nil
end

-- ── Offline fallback ──────────────────────────────────────────────────────────
-- cached snapshot from vim.g.lazy_cache_path (default: stdpath("data")/lazy-cache).
local function try_offline_fallback()
  local cache = flags.get("lazy_cache_path") or cachepath
  if vim.fn.isdirectory(cache) == 1 and clone_looks_valid(cache) then
    if head_commit(cache) ~= LAZY_COMMIT then
      vim.notify(
        "Offline lazy.nvim cache is not the pinned commit, so it is not restored: " .. cache,
        vim.log.levels.WARN
      )
      return false
    end
    vim.notify("No network — restoring lazy.nvim from offline cache: " .. cache, vim.log.levels.WARN)
    vim.fn.system({ "cp", "-r", cache, lazypath })
    local ok_cp = vim.v.shell_error == 0
    if ok_cp and clone_looks_valid(lazypath) then
      vim.fn.mkdir(vim.fn.fnamemodify(lazypath, ":h"), "p")
      return true
    end
  end
  return false
end

-- ── Cache updater ─────────────────────────────────────────────────────────────
-- Only refreshes when the cached HEAD differs from the installed one, entirely
-- off the main thread, via copy-to-tmp + rename — so a failed copy can never
-- destroy a good cache (the old code did rm -rf, then cp, on EVERY startup).
local function schedule_cache_update()
  if not vim.system then
    return
  end
  vim.api.nvim_create_autocmd("User", {
    pattern = "LazyDone",
    once = true,
    callback = function()
      local cache = flags.get("lazy_cache_path") or cachepath
      vim.fn.mkdir(vim.fn.fnamemodify(cache, ":h"), "p")

      local function head(path, cb)
        vim.system({ "git", "-C", path, "rev-parse", "HEAD" }, { text = true }, function(r)
          cb(r.code == 0 and vim.trim(r.stdout or "") or nil)
        end)
      end

      head(lazypath, function(installed)
        if not installed or installed == "" then
          return
        end
        head(cache, function(cached)
          if cached == installed then
            return
          end -- up to date: do nothing
          local tmp = cache .. ".tmp"
          vim.system({
            "sh",
            "-c",
            'rm -rf "$1" && cp -r "$2" "$1" && rm -rf "$3" && mv "$1" "$3"',
            "sh",
            tmp,
            lazypath,
            cache,
          }, {}, function(r)
            -- A failed refresh leaves the previous cache in place; say so, once per session, from the main loop.
            if r.code ~= 0 then
              vim.schedule(function()
                vim.notify(
                  "Could not refresh the offline lazy.nvim cache at " .. cache .. ":\n" .. vim.trim(r.stderr or ""),
                  vim.log.levels.WARN
                )
              end)
            end
          end)
        end)
      end)
    end,
    desc = "Refresh lazy.nvim offline cache (only when HEAD changed)",
  })
end

-- ── Clone lazy.nvim if not present ───────────────────────────────────────────
if not clone_looks_valid(lazypath) then
  -- Clean up any partial directory first.
  if vim.fn.isdirectory(lazypath) == 1 then
    vim.fn.delete(lazypath, "rf")
  end

  vim.notify("Bootstrapping lazy.nvim — cloning from GitHub…", vim.log.levels.INFO)

  -- Clone the default branch, then check out the pinned commit (a failed checkout fails the install).
  local out = vim.fn.system({ "git", "clone", "--filter=blob:none", "--no-checkout", LAZY_URL, lazypath })
  if vim.v.shell_error == 0 then
    out = out .. vim.fn.system({ "git", "-C", lazypath, "checkout", "--detach", LAZY_COMMIT })
  end

  if vim.v.shell_error ~= 0 or not clone_looks_valid(lazypath) or head_commit(lazypath) ~= LAZY_COMMIT then
    -- Clone failed or produced an unusable result.
    vim.fn.delete(lazypath, "rf")

    if not try_offline_fallback() then
      vim.notify(
        "Failed to bootstrap lazy.nvim:\n"
          .. tostring(out)
          .. "\n\nTroubleshooting:\n"
          .. "1. Check your internet connection\n"
          .. "2. git --version  (must be installed)\n"
          .. "3. Offline cache not found at: "
          .. (flags.get("lazy_cache_path") or cachepath)
          .. "\n"
          .. "   On first install you need a network connection.\n",
        vim.log.levels.ERROR
      )
      return
    end
  else
    vim.notify("lazy.nvim bootstrap successful!", vim.log.levels.INFO)
  end
end

-- Schedule offline cache refresh for next LazyDone event.
schedule_cache_update()
