-- lua/lang/shared.lua — filetype lists, spec helpers, project-config detection,
-- per-project linter gates and build helpers
--

local send_notice = require("util.notify").send
local M = {}

-- ── Filetype lists ────────────────────────────────────────────────────────────

M.JS_FT = { "javascript", "javascriptreact" }
M.JS_TS_FT = { "javascript", "javascriptreact", "typescript", "typescriptreact" }

M.WEB_FT = {
  "html",
  "htmldjango",
  "jinja.html",
  "css",
  "scss",
  "less",
  "javascript",
  "javascriptreact",
  "typescript",
  "typescriptreact",
  "vue",
  "svelte",
}

-- ── Spec helpers ──────────────────────────────────────────────────────────────

---@param parsers string[]
---@return table
function M.treesitter(parsers)
  return {
    "nvim-treesitter/nvim-treesitter",
    optional = true,
    opts = function(_, opts)
      if type(opts.ensure_installed) == "table" then
        local seen = {}
        for _, p in ipairs(opts.ensure_installed) do
          seen[p] = true
        end
        for _, p in ipairs(parsers) do
          if not seen[p] then
            table.insert(opts.ensure_installed, p)
            seen[p] = true
          end
        end
      end
    end,
  }
end

-- ── Project root ──────────────────────────────────────────────────────────────

---@param start string?
---@return string
function M.project_root(start)
  local root
  -- expected: the plugin may not be installed
  local ok, path = pcall(require, "util.path")
  if ok then
    -- expected: falls back to the current directory
    local ok_find, found = pcall(path.find_root, start)
    if ok_find then
      root = found
    end
  end
  return root or vim.fn.getcwd()
end

-- ── Project configuration detection ───────────────────────────────────────────

local CONFIG_TTL = 30
local flags = require("core.flags")
local _config_cache = require("util.cache").new({ name = "shared.project_config", ttl = CONFIG_TTL })

---@class ProjectConfigSpec
---@field files   string[]?  config files that count, looked up at the project root
---@field pkg_key string?    package.json key that counts as configuration
---@field bin     string?    executable that must also be on PATH before the tool is wanted

---Does `root` configure the tool described by `spec`?
---@param root string
---@param spec ProjectConfigSpec
---@return boolean
function M.has_project_config(root, spec)
  local files = spec.files or {}
  local key = table.concat({ root, table.concat(files, ","), spec.pkg_key or "" }, "\0")
  local hit_cached, cached = _config_cache:lookup(key)
  if hit_cached then
    return cached
  end

  local hit = false
  for _, name in ipairs(files) do
    if vim.fn.filereadable(root .. "/" .. name) == 1 then
      hit = true
      break
    end
  end
  if not hit and spec.pkg_key then
    local pkg = root .. "/package.json"
    if vim.fn.filereadable(pkg) == 1 then
      -- expected: the file may be missing or unreadable
      local ok_read, lines = pcall(vim.fn.readfile, pkg)
      if ok_read then
        -- expected: a malformed package.json counts as no match
        local ok_json, obj = pcall(vim.json.decode, table.concat(lines, "\n"))
        hit = ok_json and type(obj) == "table" and obj[spec.pkg_key] ~= nil
      end
    end
  end

  _config_cache:set(key, hit)
  return hit
end

-- ── Per-project linter gates ──────────────────────────────────────────────────
--
-- A gate keeps one nvim-lint linter in a filetype's list only while the current project configures
-- it, and its binary exists. Registering a gate does nothing else: nvim-lint is not required here,
-- because requiring it at spec load ran before it was on the runtime path.
-- apply_gates() runs when nvim-lint configures itself, and on every BufEnter and DirChanged.

local _gates = {} -- linter name -> { fts = string[], spec = ProjectConfigSpec }
local _autocmd_set = false

---@param fts    string[]
---@param linter string
---@param spec   ProjectConfigSpec
---@param lint   table  the nvim-lint module
local function sync_one(fts, linter, spec, lint)
  local wanted = M.has_project_config(M.project_root(), spec)
  if wanted and spec.bin and vim.fn.executable(spec.bin) ~= 1 then
    wanted = false
  end

  lint.linters_by_ft = lint.linters_by_ft or {}
  for _, ft in ipairs(fts) do
    local list = lint.linters_by_ft[ft] or {}
    local at
    for i, name in ipairs(list) do
      if name == linter then
        at = i
        break
      end
    end
    if wanted and not at then
      table.insert(list, linter)
    elseif not wanted and at then
      table.remove(list, at)
    end
    lint.linters_by_ft[ft] = list
  end
end

--- Bring every registered gate in line with the current buffer's project. Does nothing until nvim-lint is loaded.
function M.apply_gates()
  local lint = package.loaded["lint"]
  if type(lint) ~= "table" then
    return
  end
  for linter, g in pairs(_gates) do
    sync_one(g.fts, linter, g.spec, lint)
  end
end

---@param fts    string[]
---@param linter string
---@param spec   ProjectConfigSpec
function M.gate_linter(fts, linter, spec)
  _gates[linter] = { fts = fts, spec = spec }
  if not _autocmd_set then
    _autocmd_set = true
    vim.api.nvim_create_autocmd({ "BufEnter", "DirChanged" }, {
      group = vim.api.nvim_create_augroup("LinterGate", { clear = true }),
      callback = function()
        M.apply_gates()
      end,
      desc = "Keep gated nvim-lint linters in step with the project",
    })
  end
end

-- ── Build helpers ─────────────────────────────────────────────────────────────

function M.run_make()
  local dir = require("util.path").find_up({ "Makefile", "makefile", "GNUmakefile" })
  if not dir then
    send_notice("make", "no Makefile found above the current file", vim.log.levels.WARN)
    return
  end
  require("toolchain.task").run({ cmd = "cd " .. vim.fn.shellescape(dir) .. " && make", interactive = false })
end

--- Symlink src at dst, replacing a dangling link as `ln -sf` did. A real file or a live link is kept.
---@return boolean
local function link(src, dst)
  local st = vim.uv.fs_lstat(dst)
  if st then
    if st.type ~= "link" or vim.uv.fs_stat(dst) then
      return true
    end
    vim.uv.fs_unlink(dst)
  end
  return vim.uv.fs_symlink(src, dst) == true
end

---@param prefix string       notification tag, e.g. "c" or "cpp"
---@param extra  string[]?    additional candidate paths
function M.symlink_compile_commands(prefix, extra)
  local root = M.project_root()
  local dst = root .. "/compile_commands.json"
  if vim.fn.filereadable(dst) == 1 or vim.fn.isdirectory(dst) == 1 then
    return
  end

  local build_dir = flags.get("cmake_build_dir")
  local candidates = {
    root .. "/" .. build_dir .. "/compile_commands.json",
    root .. "/build/Debug/compile_commands.json",
    root .. "/build/Release/compile_commands.json",
    root .. "/.build/compile_commands.json",
  }
  if type(extra) == "table" then
    vim.list_extend(candidates, extra)
  end

  for _, src in ipairs(candidates) do
    if vim.fn.filereadable(src) == 1 then
      local shown = vim.fn.fnamemodify(src, ":~:.")
      if link(src, dst) and vim.fn.filereadable(dst) == 1 then
        vim.notify("[" .. prefix .. "] compile_commands.json linked from " .. shown, vim.log.levels.INFO)
      else
        vim.notify(
          "["
            .. prefix
            .. "] found "
            .. shown
            .. " but could not link it into the project root — check write permissions.",
          vim.log.levels.WARN
        )
      end
      return
    end
  end
end

-- Node-family runners: one runtime per filetype; the first one found on PATH runs the file.
M.JS_HINT = "nodejs (TypeScript: npm install -g tsx)"
M.JS_RUNTIMES = {
  javascript = { "node" },
  javascriptreact = { "tsx", "node" },
  typescript = { "tsx", "ts-node" },
  typescriptreact = { "tsx", "ts-node" },
}

--- Runner for a Node-family filetype: `<runtime> <file>`.
---@param ft string
---@return fun(file: string): string|nil, string?
function M.js_run(ft)
  return function(file)
    local rt = require("toolchain.runner")
    local bin, why = rt.first_bin(M.JS_RUNTIMES[ft], M.JS_HINT)
    if not bin then
      return nil, why
    end
    return rt.sq(bin) .. " " .. rt.sq(file)
  end
end

--- Selection prefix for a Node-family filetype.
---@param ft string
---@return fun(): string|nil, string?
function M.js_selection(ft)
  return function()
    local rt = require("toolchain.runner")
    local bin, why = rt.first_bin(M.JS_RUNTIMES[ft], M.JS_HINT)
    if not bin then
      return nil, why
    end
    return rt.sq(bin)
  end
end

return M
