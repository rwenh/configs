-- lua/toolchain/runner.lua — run and check the current file, or a selection
--
-- Entry points: run_file, run_selection, syntax_check, resolve_run.
-- Every command is launched through util.task (overseer.nvim). This module
-- builds command strings only.
--
-- Contract: an entry returns `cmd` on success, or `nil, reason`. The reason names
-- the missing binary and a short install hint.
--
-- Reads: vim.g.runner_autosave, c_build_flags, cpp_build_flags, fortran_build_flags.
-- Per-project commands belong in .overseer.lua.

local send_notice = require("util.notify").send
local task = require("toolchain.task")
local detect = require("toolchain.detect")
local cache = require("util.cache")
local flags = require("core.flags")

local M = {}

local CONFIG_TTL = 30

-- ── Helpers ───────────────────────────────────────────────────────────────────

local function sq(s)
  return vim.fn.shellescape(s)
end

--- First executable among `names`, or nil plus a reason with an install hint.
local function first_bin(names, hint)
  for _, n in ipairs(names) do
    if vim.fn.executable(n) == 1 then
      return n
    end
  end
  local msg = (#names == 1) and ("'%s' not found on PATH"):format(names[1])
    or ("none of %s found on PATH"):format(table.concat(names, ", "))
  if hint then
    msg = msg .. "\n  install: " .. hint
  end
  return nil, msg
end

--- Per-tool cache directory. Build products go here, never beside the source.
local function cache_dir(name)
  local dir = vim.fn.stdpath("cache") .. "/" .. name
  vim.fn.mkdir(dir, "p")
  return dir
end

--- Write `lines` to `file`. vim.fn.writefile raises on failure, so it runs under pcall.
local function write_lines(lines, file)
  local ok, rc = pcall(vim.fn.writefile, lines, file)
  if not ok then
    return false, (tostring(rc):gsub("^Vim:", ""))
  end
  if rc ~= 0 then
    return false, "writefile returned " .. tostring(rc)
  end
  return true
end

--- Sanitised build flags from vim.g[var]. Strips and warns on anything outside the allow-list.
local function build_flags(var)
  local raw = flags.get(var)
  local clean, changed = detect.sanitize_build_flags(raw)
  if changed then
    vim.notify(
      ("[runner] %s contained unsafe characters, stripped.\n  original : %s\n  sanitised: %s"):format(
        var,
        tostring(raw),
        clean
      ),
      vim.log.levels.WARN
    )
  end
  return clean
end

-- ── Memoised package.json ─────────────────────────────────────────────────────

local _files = cache.new({ name = "runner.files", ttl = CONFIG_TTL })

--- package.json of `root` as a table, or nil plus a reason.
local function read_package_json(root)
  local file = root .. "/package.json"
  if vim.fn.filereadable(file) ~= 1 then
    return nil, "no package.json in " .. root
  end
  return _files:memo(file, file, function()
    -- expected: the file may be missing or unreadable
    local ok, lines = pcall(vim.fn.readfile, file)
    if not ok then
      return nil, "cannot read " .. file
    end
    -- expected: the failure is returned to the caller
    local okj, obj = pcall(vim.json.decode, table.concat(lines, "\n"))
    if not okj or type(obj) ~= "table" then
      return nil, "invalid JSON in " .. file
    end
    return obj
  end)
end

-- ── Command builders ──────────────────────────────────────────────────────────

--- Build product for `file`: a per-tool cache directory. The hash keeps two sources with one stem apart.
local function exe_for(file)
  local stem = vim.fn.fnamemodify(file, ":t:r")
  return cache_dir("native-run") .. "/" .. stem .. "-" .. vim.fn.sha256(file):sub(1, 8)
end

--- `compiler flags -o exe file && exe`. The executable goes to the cache, never beside the source.
local function compile_and_run(compiler, fl, file)
  local exe = exe_for(file)
  return ("%s %s -o %s %s && %s"):format(compiler, fl, sq(exe), sq(file), sq(exe))
end

--- Compiled language: check the compiler, sanitise flags, compile and run.
local function native(compiler, hint, var)
  return function(file)
    local bin, why = first_bin({ compiler }, hint)
    if not bin then
      return nil, why
    end
    return compile_and_run(bin, build_flags(var), file)
  end
end

--- Interpreted language: `<bin> [args] file`.
local function interpreted(bin, hint, args)
  return function(file)
    local b, why = first_bin({ bin }, hint)
    if not b then
      return nil, why
    end
    return sq(b) .. (args and (" " .. args) or "") .. " " .. sq(file)
  end
end

-- Hints and runtime tables are defined before the functions that read them.

-- ── File runners (file → cmd, or nil plus reason) ─────────────────────────────

-- ── Selection interpreters (prefix only; the temp file is appended) ───────────

local function sel_bin(names, hint, args)
  return function()
    local b, why = first_bin(names, hint)
    if not b then
      return nil, why
    end
    return sq(b) .. (args and (" " .. args) or "")
  end
end

-- ── Syntax checks ─────────────────────────────────────────────────────────────

-- ── Launch ────────────────────────────────────────────────────────────────────

local function launch(cmd, interactive)
  return task.run({ cmd = cmd, interactive = interactive })
end

-- ── Public ────────────────────────────────────────────────────────────────────

-- ── Registry ──────────────────────────────────────────────────────────────────
-- A language registers how its filetype runs and checks, from its own spec file (plugins/lang_*). Core
-- imports no language module. The built-in entries are registered through the same M.register.
local REG = {}

--- Register how a filetype runs and checks.
---@param ft   string
---@param spec { run: fun(file: string): string|nil, string?, syntax: (fun(file: string): string|nil, string?)?, selection: (fun(): string|nil, string?)?, ext: string? }
function M.register(ft, spec)
  if type(ft) ~= "string" or ft == "" or type(spec) ~= "table" or type(spec.run) ~= "function" then
    error("runner.register(ft, { run = fn, ... }) needs a filetype and a run function", 2)
  end
  REG[ft] = { run = spec.run, syntax = spec.syntax, selection = spec.selection, ext = spec.ext }
end

-- Generic helpers for the language specs (plugins/lang_*.lua). Each language states what it runs; these supply the
-- shapes, so one implementation serves every language.
M.sq = vim.fn.shellescape
M.first_bin = first_bin
M.cache_dir = cache_dir
M.build_flags = build_flags
M.compile_and_run = compile_and_run
M.native = native
M.interpreted = interpreted
M.selection_of = sel_bin

--- True when this filetype has a file runner. Pure: resolves no command and writes nothing, so it is safe
--- to call from overseer template conditions on every listing.
---@param ft string
---@return boolean
function M.supports(ft)
  return REG[ft] ~= nil
end

--- Resolve the command to run the given file, returning cmd or nil, reason.
function M.resolve_run(file)
  local ft = vim.bo.filetype
  local runner = REG[ft] and REG[ft].run
  if not runner then
    return nil, "no runner for filetype '" .. ft .. "'"
  end
  return runner(file)
end

--- Run the current file. Autosaves a modified buffer first, unless vim.g.runner_autosave is false.
function M.run_file()
  if vim.bo.buftype ~= "" then
    send_notice("runner", "run_file: not a normal file buffer", vim.log.levels.WARN)
    return
  end
  if vim.bo.modified and flags.get("runner_autosave") ~= false then
    local ok, err = pcall(vim.cmd, "write")
    if not ok then
      send_notice("runner", "autosave failed; running the version on disk\n" .. tostring(err), vim.log.levels.WARN)
    end
  end

  local file = vim.fn.expand("%:p")
  if file == "" or vim.fn.filereadable(file) ~= 1 then
    send_notice("runner", "no file on disk to run (save it first)", vim.log.levels.ERROR)
    return
  end

  local cmd, why = M.resolve_run(file)
  if not cmd then
    send_notice("runner", vim.bo.filetype .. ": " .. why, vim.log.levels.ERROR)
    return
  end
  launch(cmd, true)
end

--- Check syntax of the current buffer without running it.
function M.syntax_check()
  local ft = vim.bo.filetype
  local file = vim.fn.expand("%:p")
  if file == "" then
    send_notice("runner", "save the buffer first", vim.log.levels.WARN)
    return
  end
  local fn = REG[ft] and REG[ft].syntax
  if not fn then
    send_notice("runner", "no syntax check for filetype '" .. ft .. "'", vim.log.levels.WARN)
    return
  end
  local cmd, why = fn(file)
  if not cmd then
    send_notice("runner", ft .. ": " .. why, vim.log.levels.ERROR)
    return
  end
  launch(cmd, false)
end

--- Run lines start_line..end_line through the filetype's interpreter.
--- Without arguments, uses the last visual selection.
function M.run_selection(start_line, end_line)
  local ft = vim.bo.filetype
  local buf = vim.api.nvim_get_current_buf()

  if not start_line or not end_line then
    local lcount = vim.api.nvim_buf_line_count(buf)
    local ok_s, ms = pcall(vim.api.nvim_buf_get_mark, buf, "<")
    local ok_e, me = pcall(vim.api.nvim_buf_get_mark, buf, ">")
    local sl = ok_s and ms[1] or 0
    local el = ok_e and me[1] or 0
    if not (sl > 0 and el > 0 and sl <= lcount and el <= lcount) then
      send_notice("runner", "no valid visual selection", vim.log.levels.WARN)
      return
    end
    start_line, end_line = sl, el
  end
  if start_line > end_line then
    start_line, end_line = end_line, start_line
  end

  local sel = REG[ft] and REG[ft].selection
  if not sel then
    send_notice("runner", "no selection interpreter for: " .. ft, vim.log.levels.WARN)
    return
  end
  local interp, why = sel()
  if not interp then
    send_notice("runner", ft .. ": " .. why, vim.log.levels.ERROR)
    return
  end

  local lines = vim.api.nvim_buf_get_lines(buf, start_line - 1, end_line, false)
  local tmp = vim.fn.tempname() .. "." .. ((REG[ft] and REG[ft].ext) or ft)
  local wrote, werr = write_lines(lines, tmp)
  if not wrote then
    send_notice("runner", "could not write the selection to " .. tmp .. ": " .. werr, vim.log.levels.ERROR)
    return
  end

  -- The shell that runs the interpreter also removes the temp file, after it exits.
  local script = interp .. " " .. sq(tmp) .. "; rc=$?; rm -f " .. sq(tmp) .. "; exit $rc"
  launch("sh -c " .. sq(script), true)
end

-- ── Project package-manager helpers (used by web.lua and test.lua) ─────────────

local PACKAGE_MANAGERS = { npm = true, pnpm = true, yarn = true, bun = true }

local LOCKFILES = {
  { "bun.lockb", "bun" },
  { "bun.lock", "bun" },
  { "pnpm-lock.yaml", "pnpm" },
  { "yarn.lock", "yarn" },
  { "package-lock.json", "npm" },
}

--- Package manager: a declared `packageManager` field wins, then lockfiles, then npm.
function M.detect_pkg_manager(root)
  local pkg = read_package_json(root)
  local declared = pkg and type(pkg.packageManager) == "string" and pkg.packageManager:match("^(%a+)@") or nil
  if declared and PACKAGE_MANAGERS[declared] then
    return declared
  end
  for _, e in ipairs(LOCKFILES) do
    if vim.fn.filereadable(root .. "/" .. e[1]) == 1 then
      return e[2]
    end
  end
  return "npm"
end

--- The command that runs the project's JS test suite.
function M.detect_js_test_cmd(root)
  local pm = M.detect_pkg_manager(root)
  if pm == "bun" then
    return "bun test"
  end
  if pm == "pnpm" then
    return "pnpm test"
  end
  if pm == "yarn" then
    return "yarn test"
  end
  return "npm test"
end

return M
