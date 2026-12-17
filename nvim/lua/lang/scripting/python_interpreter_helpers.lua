-- lua/lang/scripting/python_interpreter_helpers.lua — how the Python toolchain is found and attached: the settings,
-- the guards, interpreter discovery, and the debugpy adapter wiring. Moved out of lang/scripting/python.lua without
-- change; python.lua re-binds the names it uses from the table this module returns.

local send_notice = require("util.notify").send
local flags = require("core.flags")
local pylib = require("lang.scripting.python_helpers")
local PROBE_SRC = "import debugpy, sys; sys.stdout.write(debugpy.__version__)"
local PROVISIONAL = "python3"
local DOCSTRING_STYLES = { google_docstrings = true, numpydoc = true, reST = true }
local DEFAULT_PROBE_TTL_S = 120

local M = {}

-- ── Settings ──────────────────────────────────────────────────────────────────

---@param name string
---@param min  integer
---@return integer
local function int_flag(name, min)
  return math.floor(flags.at_least(name, min))
end

---@param name string
---@return boolean
local function bool_flag(name)
  return flags.get(name)
end

---@return string
local function docstring_style()
  local v = flags.get("python_docstring_style")
  if v == nil or DOCSTRING_STYLES[v] then
    return v or "google_docstrings"
  end
  vim.schedule(function()
    vim.notify(
      string.format(
        "[python] vim.g.python_docstring_style = %s is not one of: google_docstrings, numpydoc, reST. Using google_docstrings.",
        vim.inspect(v)
      ),
      vim.log.levels.WARN
    )
  end)
  return "google_docstrings"
end

-- ── Guards ────────────────────────────────────────────────────────────────────

--- Require `mod` and call `fn` with it. Errors surface as a notification instead of vanishing.
---@param mod string
---@param fn  fun(m: table)
---@return fun()
local function guarded(mod, fn)
  return function()
    local ok, m = pcall(require, mod)
    if not ok then
      send_notice("python", string.format("%s is not loaded — :Lazy install", mod), vim.log.levels.WARN)
      return
    end
    local ok2, err = pcall(fn, m)
    if not ok2 then
      send_notice("python", tostring(err), vim.log.levels.WARN)
    end
  end
end

-- ── Interpreter discovery ─────────────────────────────────────────────────────

---@class PyCandidate
---@field path string  interpreter to probe
---@field why  string  label shown in messages

---@return string
local function project_root()
  -- expected: the plugin may not be installed
  local ok, path = pcall(require, "util.path")
  return (ok and path.find_root()) or vim.fn.getcwd()
end

--- What the interpreter lookup can see on this machine for `root`. Every system read goes through here; the
--- ordering itself lives in lua/lang/scripting/python.lua and is tested there.
---@param root string
---@return table
local function system_env(root)
  local pinned = flags.get("debugpy_python")
  local pyenv_root = vim.env.PYENV_ROOT
  local pyenv_version
  if pyenv_root and pyenv_root ~= "" then
    local pinfile = vim.fn.findfile(".python-version", root .. ";")
    if pinfile ~= "" then
      -- expected: the file may be missing or unreadable
      local ok, lines = pcall(vim.fn.readfile, pinfile)
      pyenv_version = ok and vim.trim(lines[1] or "") or nil
    end
  end
  return {
    pinned = pinned and vim.fn.expand(pinned) or nil,
    virtualenv = vim.env.VIRTUAL_ENV,
    root = root,
    pyenv_root = pyenv_root,
    pyenv_version = (pyenv_version and pyenv_version ~= "") and pyenv_version or nil,
    windows = vim.fn.has("win32") == 1,
    exepath = vim.fn.exepath,
    executable = function(p)
      return vim.fn.executable(p) == 1
    end,
    realpath = function(p)
      return vim.uv.fs_realpath(p)
    end,
  }
end

---@param root string
---@return PyCandidate[]
local function candidates(root)
  return pylib.candidates(system_env(root))
end

--- Import debugpy in `path` and report its version. Always answers, and never synchronously.
---@param path       string
---@param timeout_ms integer
---@param done       fun(version: string|nil)
local function probe(path, timeout_ms, done)
  local settled = false
  local function settle(version)
    if settled then
      return
    end
    settled = true
    vim.schedule(function()
      done(version)
    end)
  end

  -- expected: the interpreter may not run, so it is not a candidate
  local ok, handle = pcall(vim.system, { path, "-c", PROBE_SRC }, { text = true, timeout = timeout_ms }, function(res)
    local v = res.code == 0 and vim.trim(res.stdout or "") or ""
    settle(v ~= "" and v or nil)
  end)
  if not ok then
    return settle(nil)
  end

  vim.defer_fn(function()
    if settled then
      return
    end
    -- expected: the process may already have exited
    pcall(handle.kill, handle, 9)
    settle(nil)
  end, timeout_ms + 500)
end

---@class PyResolution
---@field path    string
---@field why     string
---@field version string
---@field at      integer  os.time() at verification

---@type table<string, { hit: PyResolution|nil, tried: string[], at: integer }>
local _verdicts = require("util.cache").new({ name = "python.probe", ttl = DEFAULT_PROBE_TTL_S })

-- Concurrent requests for one root share a single probe run.
---@type table<string, fun(hit: PyResolution|nil, tried: string[])[]>
local _inflight = {}

---@param root string
---@param done fun(hit: PyResolution|nil, tried: string[])
local function resolve(root, done)
  local key = root .. "\0" .. (vim.env.VIRTUAL_ENV or "")
  local known, v = _verdicts:lookup(key)
  if known then
    vim.schedule(function()
      done(v.hit, v.tried)
    end)
    return
  end
  if _inflight[key] then
    table.insert(_inflight[key], done)
    return
  end
  _inflight[key] = { done }

  local function finish(hit, tried)
    _verdicts:set(key, { hit = hit, tried = tried }, nil, int_flag("python_probe_ttl", 1))
    local waiters = _inflight[key] or {}
    _inflight[key] = nil
    for _, w in ipairs(waiters) do
      w(hit, tried)
    end
  end

  local timeout = int_flag("python_probe_timeout_ms", 100)
  local list, tried = candidates(root), {}
  local function step(i)
    if i > #list then
      return finish(nil, tried)
    end
    local c = list[i]
    probe(c.path, timeout, function(version)
      if not version then
        tried[#tried + 1] = string.format("%s (%s)", c.path, c.why)
        return step(i + 1)
      end
      finish({ path = c.path, why = c.why, version = version, at = os.time() }, tried)
    end)
  end
  step(1)
end

-- ── Adapter wiring ────────────────────────────────────────────────────────────

---@class PyWiring
---@field path    string
---@field why     string
---@field version string  debugpy version, or "unverified" for the provisional interpreter

---@type { entry: PyWiring|nil, configs_included: boolean }
local _wired = { entry = nil, configs_included = false }

--- Point nvim-dap-python's adapter at `path`. Transactional: on failure the previous adapters return.
---@param path    string
---@param why     string
---@param version string
---@return boolean ok
---@return string? err
local function wire(path, why, version)
  -- expected: the plugin may not be installed
  local ok_dap, dap = pcall(require, "dap")
  -- expected: the plugin may not be installed
  local ok_dp, dp = pcall(require, "dap-python")
  if not (ok_dap and ok_dp) then
    return false, "nvim-dap / nvim-dap-python not loadable"
  end

  local previous = { python = dap.adapters.python, debugpy = dap.adapters.debugpy }
  -- expected: the failure is returned to the caller
  local ok, err = pcall(dp.setup, path, { include_configs = not _wired.configs_included })
  if not ok then
    dap.adapters.python, dap.adapters.debugpy = previous.python, previous.debugpy
    return false, tostring(err)
  end

  _wired.configs_included = true
  _wired.entry = { path = path, why = why, version = version }
  dp.resolve_python = function()
    return _wired.entry and _wired.entry.path or nil
  end
  return true
end

-- Roots already reported as "no debugpy" this session, so buffer switches do not repeat the warning.
local _reported = {}

-- The most recently requested root. A verdict for any other root is stale by the time it arrives
-- (the user has moved on), and must not re-wire the adapter.
local _latest_root = nil

---@param reason "startup"|"context"
local function sync(reason)
  local root = project_root()
  _latest_root = root
  resolve(root, function(hit, tried)
    if _latest_root ~= root then
      return
    end
    if not hit then
      if reason == "startup" or not _reported[root] then
        _reported[root] = true
        vim.notify(
          table.concat({
            "[python] no interpreter with debugpy for " .. vim.fn.fnamemodify(root, ":~"),
            "  checked: " .. (#tried > 0 and table.concat(tried, ", ") or "no interpreter on this machine"),
            "  fix:     <venv>/bin/python -m pip install debugpy, then :PythonDebugDoctor",
            "  or pin:  vim.g.debugpy_python = '/path/to/python'",
          }, "\n"),
          reason == "startup" and vim.log.levels.WARN or vim.log.levels.INFO
        )
      end
      return
    end
    _reported[root] = nil
    if _wired.entry and _wired.entry.path == hit.path then
      return
    end
    local ok, err = wire(hit.path, hit.why, hit.version)
    if not ok then
      send_notice("python", "could not wire the debugpy adapter (" .. hit.path .. "): " .. err, vim.log.levels.WARN)
    elseif reason ~= "startup" then
      send_notice("python", string.format("debugpy %s via %s", hit.version, hit.why), vim.log.levels.INFO)
    end
  end)
end

local function on_context_change()
  if vim.bo.filetype ~= "python" or vim.bo.buftype ~= "" then
    return
  end
  sync("context")
end

local function start_debugpy()
  local ok, err = wire(PROVISIONAL, "provisional", "unverified")
  if not ok then
    send_notice("python", "debugpy wiring failed: " .. err, vim.log.levels.WARN)
  end
  sync("startup")

  vim.api.nvim_create_autocmd({ "BufEnter", "DirChanged" }, {
    group = vim.api.nvim_create_augroup("PythonDebugpyResync", { clear = true }),
    callback = function()
      vim.schedule(on_context_change)
    end,
    desc = "Keep the debugpy adapter on the interpreter of the current project",
  })
end

-- The names python.lua re-binds.
M.int_flag = int_flag
M.bool_flag = bool_flag
M.docstring_style = docstring_style
M.guarded = guarded
M.project_root = project_root
M.system_env = system_env
M._verdicts = _verdicts
M.resolve = resolve
M._wired = _wired
M._reported = _reported
M.start_debugpy = start_debugpy

return M
