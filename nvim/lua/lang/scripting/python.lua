-- lua/lang/scripting/python.lua — Python language support
--
-- Owns: venv-selector.nvim, nvim-dap-python (debugpy), iron.nvim (REPL), neogen docstrings,
-- PEP 8 indentation.
-- Escape hatches: vim.g.debugpy_python, vim.g.python_venv_auto_refresh, vim.g.python_docstring_style,
-- vim.g.python_probe_timeout_ms, vim.g.python_probe_ttl.
--

local send_notice = require("util.notify").send
local bkm = require("util.buf_keymap")
local pylib = require("lang.scripting.python_helpers")
-- ── Settings ──────────────────────────────────────────────────────────────────
---@param name string
---@param min  integer
---@return integer
---@param name string
---@return boolean
---@return string
-- ── Guards ────────────────────────────────────────────────────────────────────
--- Require `mod` and call `fn` with it. Errors surface as a notification instead of vanishing.
---@param mod string
---@param fn  fun(m: table)
---@return fun()
-- ── Interpreter discovery ─────────────────────────────────────────────────────
---@class PyCandidate
---@field path string  interpreter to probe
---@field why  string  label shown in messages
---@return string
--- What the interpreter lookup can see on this machine for `root`. Every system read goes through here; the
--- ordering itself lives in lua/lang/scripting/python.lua and is tested there.
---@param root string
---@return table
---@param root string
---@return PyCandidate[]
--- Import debugpy in `path` and report its version. Always answers, and never synchronously.
---@param path       string
---@param timeout_ms integer
---@param done       fun(version: string|nil)
---@class PyResolution
---@field path    string
---@field why     string
---@field version string
---@field at      integer  os.time() at verification
---@type table<string, { hit: PyResolution|nil, tried: string[], at: integer }>
-- Concurrent requests for one root share a single probe run.
---@type table<string, fun(hit: PyResolution|nil, tried: string[])[]>
---@param root string
---@param done fun(hit: PyResolution|nil, tried: string[])
-- ── Adapter wiring ────────────────────────────────────────────────────────────
---@class PyWiring
---@field path    string
---@field why     string
---@field version string  debugpy version, or "unverified" for the provisional interpreter
---@type { entry: PyWiring|nil, configs_included: boolean }
--- Point nvim-dap-python's adapter at `path`. Transactional: on failure the previous adapters return.
---@param path    string
---@param why     string
---@param version string
---@return boolean ok
---@return string? err
-- Roots already reported as "no debugpy" this session, so buffer switches do not repeat the warning.
-- The most recently requested root. A verdict for any other root is stale by the time it arrives
-- (the user has moved on), and must not re-wire the adapter.
---@param reason "startup"|"context"
local H = require("lang.scripting.python_interpreter_helpers")
local int_flag = H.int_flag
local bool_flag = H.bool_flag
local docstring_style = H.docstring_style
local guarded = H.guarded
local project_root = H.project_root
local system_env = H.system_env
local _verdicts = H._verdicts
local resolve = H.resolve
local _wired = H._wired
local _reported = H._reported
local start_debugpy = H.start_debugpy

-- ── Self-check ────────────────────────────────────────────────────────────────

local function doctor()
  local root = project_root()
  -- expected: the plugin may not be installed
  local ok_dap, dap = pcall(require, "dap")
  -- expected: the plugin may not be installed
  local ok_dp, dp = pcall(require, "dap-python")
  local rows = {}
  local function row(ok, label, detail)
    rows[#rows + 1] = string.format("  %s %-18s %s", ok and "✓" or "✗", label, detail or "")
  end

  row(ok_dp, "nvim-dap-python", ok_dp and "loaded" or "not loadable — :Lazy install nvim-dap-python")
  local adapter = ok_dap and type(dap.adapters.python) == "function"
  row(adapter, "adapter", adapter and "installed" or "missing — open a .py buffer first")
  local configs = ok_dap and #(dap.configurations.python or {}) or 0
  row(configs > 0, "launch configs", tostring(configs))
  row(ok_dp and dp.resolve_python ~= nil, "resolve_python", "debuggee shares the verified interpreter")
  local w = _wired.entry
  row(w ~= nil, "wired", w and string.format("%s (%s, debugpy %s)", w.path, w.why, w.version) or "none yet")
  row(
    true,
    "probe",
    string.format(
      "timeout %dms, cache TTL %ds",
      int_flag("python_probe_timeout_ms", 100),
      int_flag("python_probe_ttl", 1)
    )
  )

  -- Verify afresh: drop this root's cached answer so the report reflects the machine now.
  _verdicts:clear_all()
  _reported[root] = nil
  resolve(root, function(hit, tried)
    row(
      hit ~= nil,
      "interpreter",
      hit and string.format("%s (%s, debugpy %s)", hit.path, hit.why, hit.version)
        or ("none with debugpy — checked: " .. (#tried > 0 and table.concat(tried, ", ") or "nothing"))
    )
    local out = { "Python debug doctor — " .. vim.fn.fnamemodify(root, ":~") }
    vim.list_extend(out, rows)
    vim.notify(table.concat(out, "\n"), hit and vim.log.levels.INFO or vim.log.levels.WARN)
  end)
end

vim.api.nvim_create_user_command("PythonDebugDoctor", doctor, {
  desc = "Verify the debugpy adapter wiring for this project",
})

-- ── Keymaps ───────────────────────────────────────────────────────────────────

-- Runner entries. Same precedence as the debugger, without the debugpy probe (lua/lang/scripting/python.lua).
local sq = vim.fn.shellescape
local function no_python()
  return "no Python interpreter found\n  install: " .. require("toolchain.platform").install_hint("python3")
end
require("toolchain.runner").register("python", {
  run = function(file)
    local py = pylib.runnable(system_env(project_root()))
    if not py then
      return nil, no_python()
    end
    return sq(py) .. " " .. sq(file)
  end,
  selection = function()
    local py = pylib.runnable(system_env(project_root()))
    if not py then
      return nil, no_python()
    end
    return sq(py)
  end,
})

local DAP_MAPS = {
  { "n", "<leader>pydm", guarded("dap-python", function(d)
    d.test_method()
  end), "Python debug method" },
  { "n", "<leader>pydc", guarded("dap-python", function(d)
    d.test_class()
  end), "Python debug class" },
  {
    { "n", "v" },
    "<leader>pyds",
    guarded("dap-python", function(d)
      d.debug_selection()
    end),
    "Python debug selection",
  },
  { "n", "<leader>pydi", doctor, "Python debug doctor" },
}

--- Run `fn(iron.core)` with errors surfaced.
---@param fn fun(core: table)
---@return fun()
local function with_iron(fn)
  return guarded("iron.core", fn)
end

--- iron resolves the REPL from the current buffer, so these actions are only valid in Python buffers.
---@param fn fun()
---@return fun()
local function python_only(fn)
  return function()
    if vim.bo.filetype ~= "python" then
      send_notice("python", "not a Python buffer — REPL action skipped", vim.log.levels.INFO)
      return
    end
    fn()
  end
end

-- ── REPL (iron.nvim) ──────────────────────────────────────────────────────────

---Interpreter command for the REPL: the verified environment's ipython, else PATH. Never a relative name.
---@return string[]
local function repl_command()
  local verified = _wired.entry and _wired.entry.path or nil
  return pylib.repl_command(verified, {
    executable = function(p)
      return vim.fn.executable(p) == 1
    end,
    exepath = vim.fn.exepath,
  })
end

local function setup_iron()
  local ok_core, core = pcall(require, "iron.core")
  local ok_common, common = pcall(require, "iron.fts.common")
  local ok_view, view = pcall(require, "iron.view")
  if not (ok_core and ok_common and ok_view) then
    send_notice("python", "iron.nvim not loadable — :Lazy install Vigemus/iron.nvim", vim.log.levels.WARN)
    return
  end
  local ok, err = pcall(core.setup, {
    config = {
      scratch_repl = true,
      repl_definition = {
        python = { command = repl_command, format = common.bracketed_paste },
      },
      repl_open_cmd = view.bottom(20),
    },
    keymaps = {},
  })
  if not ok then
    send_notice("python", "iron.nvim setup failed: " .. tostring(err), vim.log.levels.WARN)
  end
end

-- Operator-pending send: `<leader>pyrc{motion}`. The expr mapping sets operatorfunc and returns "g@",
-- so the operator reads our function only once the motion completes. The function restores the
-- previous operatorfunc as it runs, so another plugin's `g@` is not routed here. A cancelled operator
-- leaves ours set, which is harmless: every plugin sets its own operatorfunc before `g@`.
_G._nvim_iron_opfunc = function(motion)
  vim.o.operatorfunc = _G._nvim_iron_opfunc_prev or ""
  with_iron(function(core)
    core.send_motion(motion)
  end)()
end

local function iron_operator()
  _G._nvim_iron_opfunc_prev = vim.o.operatorfunc
  vim.o.operatorfunc = "v:lua._nvim_iron_opfunc"
  return "g@"
end

local function setup_iron_operator()
  local group = vim.api.nvim_create_augroup("PythonIronOperator", { clear = true })
  local function register(buf)
    vim.keymap.set("n", "<leader>pyrc", iron_operator, {
      buffer = buf,
      expr = true,
      silent = true,
      desc = "REPL send motion (operator)",
    })
  end
  vim.api.nvim_create_autocmd("FileType", {
    group = group,
    pattern = "python",
    callback = function(e)
      register(e.buf)
    end,
  })
  for _, buf in ipairs(vim.api.nvim_list_bufs()) do
    if vim.api.nvim_buf_is_loaded(buf) and vim.bo[buf].filetype == "python" then
      register(buf)
    end
  end
end

local IRON_MAPS = {
  { "n", "<leader>pyrl", with_iron(function(c)
    c.send_line()
  end), "REPL send line" },
  { "v", "<leader>pyrv", with_iron(function(c)
    c.visual_send()
  end), "REPL send visual selection" },
  { "n", "<leader>pyru", with_iron(function(c)
    c.send_until_cursor()
  end), "REPL send until cursor" },
  { "n", "<leader>pyrq", with_iron(function(c)
    c.close_repl()
  end), "REPL quit" },
  { "n", "<leader>pyrx", python_only(with_iron(function(c)
    c.send(nil, string.char(12))
  end)), "REPL clear" },
}

-- ── Specs ─────────────────────────────────────────────────────────────────────

return {
  -- ── Venv selector ──────────────────────────────────────────────────────────
  -- venv-selector reads its settings from `options`, `search`, `hooks` and `cache`. Top-level keys are
  -- silently ignored, which is how the previous `name` and `auto_refresh` options did nothing.
  {
    "linux-cultist/venv-selector.nvim",
    ft = "python",
    cmd = "VenvSelect",
    opts = {
      options = {
        cached_venv_automatic_activation = bool_flag("python_venv_auto_refresh"),
      },
    },
    keys = {
      { "<leader>pyv", "<cmd>VenvSelect<cr>", desc = "Python select venv" },
    },
    config = function(_, opts)
      local ok, err = pcall(function()
        require("venv-selector").setup(opts)
      end)
      if not ok then
        send_notice(
          "python",
          "venv-selector setup failed: " .. tostring(err) .. "\nRun :Lazy update venv-selector.nvim",
          vim.log.levels.WARN
        )
      end
    end,
  },

  -- ── DAP: nvim-dap-python ───────────────────────────────────────────────────
  {
    "mfussenegger/nvim-dap-python",
    ft = "python",
    dependencies = "mfussenegger/nvim-dap",
    config = function()
      bkm.on_ft("python", DAP_MAPS, "python_dap_keymaps_registered")
      start_debugpy()
    end,
  },

  -- ── iron.nvim REPL ─────────────────────────────────────────────────────────
  {
    "Vigemus/iron.nvim",
    ft = "python",
    keys = {
      { "<leader>pyrs", "<cmd>IronRepl<cr>", desc = "Python REPL start" },
      { "<leader>pyrr", "<cmd>IronRestart<cr>", desc = "Python REPL restart" },
      {
        "<leader>pyri",
        python_only(with_iron(function(c)
          c.send(nil, string.char(3))
        end)),
        desc = "Python REPL interrupt",
      },
    },
    config = function()
      setup_iron()
      setup_iron_operator()
      bkm.on_ft("python", IRON_MAPS, "python_iron_keymaps_registered")
    end,
  },

  -- ── Neogen docstrings ──────────────────────────────────────────────────────
  {
    "danymat/neogen",
    optional = true,
    ft = "python",
    opts = function(_, opts)
      opts.languages = opts.languages or {}
      opts.languages.python = { template = { annotation_convention = docstring_style() } }
    end,
    keys = {
      {
        "<leader>pyg",
        guarded("neogen", function(n)
          n.generate()
        end),
        desc = "Python generate docstring",
      },
    },
  },

  -- ── PEP 8 indent ───────────────────────────────────────────────────────────
  { "Vimjas/vim-python-pep8-indent", ft = "python" },
}
