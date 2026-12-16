-- lua/plugins/dap_setup_helpers.lua — how the debugger is set up: the configuration layers that a project overlay
-- replaces, the adapter and exception-breakpoint helpers, and each language's adapter and configurations. Moved out
-- of plugins/dap.lua without change; dap.lua re-binds the names its specs use from the table this module returns.

local send_notice = require("util.notify").send
local cache = require("util.cache")
local path = require("util.path")
local projconf = require("util.projconf")
local WARN, INFO, DEBUG = vim.log.levels.WARN, vim.log.levels.INFO, vim.log.levels.DEBUG

local M = {}

-- ── Configuration layers ──────────────────────────────────────────────────────

local dap_overlay = require("util.dap_overlay")
local _overlay_state -- one overlay for the one nvim-dap table

---@param dap table
---@return table
local function overlay_of(dap)
  _overlay_state = _overlay_state or dap_overlay.new(dap)
  return _overlay_state
end

--- Record a filetype's default configurations. A project overlay can replace them while it applies.
---@param dap     table
---@param ft      string
---@param configs table
local function set_default(dap, ft, configs)
  overlay_of(dap).set_default(ft, configs)
end

--- Make the overlay match the current buffer's project. The overlay decides whether anything changed.
---@param dap table
local function sync_overlay(dap)
  local root = path.find_root()
  local sig = root and cache.file_sig(root .. "/.nvim-dap.lua") or nil
  local status, detail = overlay_of(dap).sync(root, sig, function(r)
    return projconf.load(r, ".nvim-dap.lua")
  end)
  if status == "rejected" then
    send_notice("dap", ".nvim-dap.lua not used: " .. detail, WARN)
  elseif status == "applied" and #detail > 0 then
    send_notice("dap", "project configurations for " .. table.concat(detail, ", ") .. " (.nvim-dap.lua)", INFO)
  end
end

--- Sync on the next loop tick, so buffer and window state have settled.
---@param dap table
local function schedule_sync(dap)
  vim.schedule(function()
    sync_overlay(dap)
  end)
end

-- ── Adapter helpers ───────────────────────────────────────────────────────────

--- Register an adapter and its configurations. A failed check reports once and leaves the filetypes alone.
---@param dap       table
---@param name      string
---@param filetypes string[]
---@param check     fun(): table|nil  returns the adapter, or nil when its tool is missing
---@param configs   table
---@param warn_msg  string
local function register_adapter(dap, name, filetypes, check, configs, warn_msg)
  local adapter = check()
  if not adapter then
    vim.schedule(function()
      vim.notify(warn_msg, WARN)
    end)
    return
  end
  dap.adapters[name] = adapter
  for _, ft in ipairs(filetypes) do
    set_default(dap, ft, configs)
  end
end

-- ── Exception-breakpoint picker ───────────────────────────────────────────────

local function exception_breakpoints()
  local ok, dap = pcall(require, "dap")
  if not ok then
    send_notice("dap", "nvim-dap not available", WARN)
    return
  end

  local session = dap.session()
  if not session then
    send_notice("dap", "No active debug session", WARN)
    return
  end

  local filters = (session.capabilities or {}).exceptionBreakpointFilters or {}
  if #filters == 0 then
    send_notice("dap", "Adapter does not support exception breakpoints", INFO)
    return
  end

  local items = vim.tbl_map(function(f)
    return { id = f.filter, label = (f.label or f.filter) .. (f.default and " (default)" or "") }
  end, filters)
  local labels = vim.tbl_map(function(i)
    return i.label
  end, items)

  vim.ui.select(labels, { prompt = "Exception breakpoint filter:" }, function(choice, idx)
    if not choice then
      return
    end
    local selected = items[idx] and items[idx].id or choice
    pcall(function()
      session:request("setExceptionBreakpoints", { filters = { selected } }, function(err)
        if err then
          send_notice("dap", "setExceptionBreakpoints error: " .. tostring(err), WARN)
        else
          send_notice("dap", "Exception breakpoint set: " .. selected, INFO)
        end
      end)
    end)
  end)
end

-- ── Language setups ───────────────────────────────────────────────────────────

local function setup_java(dap)
  -- java_deferred delegates to nvim-jdtls's adapter, which exists only once a jdtls client has attached.
  dap.adapters.java_deferred = function(callback, config)
    if #vim.lsp.get_clients({ name = "jdtls" }) == 0 then
      send_notice("dap", "Java debugging needs jdtls: open a .java file and wait until it attaches", WARN)
      return
    end

    local ok, err = pcall(function()
      require("jdtls").setup_dap({ hotcodereplace = "auto" })
    end)
    local real = dap.adapters.java
    if not ok or real == nil then
      send_notice("dap", "jdtls debug setup failed: " .. tostring(err), WARN)
      return
    end

    local cfg = vim.deepcopy(config)
    cfg.type = "java"
    if type(real) == "function" then
      real(callback, cfg)
    else
      callback(real)
    end
  end

  set_default(dap, "java", {
    {
      type = "java_deferred",
      request = "attach",
      name = "Debug (Attach)",
      hostName = "127.0.0.1",
      port = function()
        return tonumber(vim.fn.input("JDWP port [5005]: ")) or 5005
      end,
    },
    { type = "java_deferred", request = "launch", name = "Debug (Launch)", mainClass = "${file}" },
  })
end

local function setup_kotlin(dap, mason)
  local adapter = mason.bin("kotlin-debug-adapter")
  if vim.fn.executable(adapter) ~= 1 then
    vim.schedule(function()
      send_notice("dap", "kotlin-debug-adapter not found.\nRun: :MasonInstall kotlin-debug-adapter", WARN)
    end)
    return
  end

  dap.adapters.kotlin = {
    type = "executable",
    command = adapter,
    options = { auto_continue_if_many_stopped = false },
  }
  set_default(dap, "kotlin", {
    {
      type = "kotlin",
      request = "launch",
      name = "Launch (main class)",
      projectRoot = "${workspaceFolder}",
      mainClass = function()
        return vim.fn.input("Main class (e.g. com.example.MainKt): ")
      end,
    },
    {
      type = "kotlin",
      request = "attach",
      name = "Attach (JDWP)",
      projectRoot = "${workspaceFolder}",
      hostName = "127.0.0.1",
      timeout = 2000,
      port = function()
        return tonumber(vim.fn.input("JDWP port [5005]: ")) or 5005
      end,
    },
  })
end

local function setup_codelldb(dap, mason)
  local codelldb_cmd = mason.bin("codelldb")
  if vim.fn.executable(codelldb_cmd) ~= 1 then
    vim.schedule(function()
      send_notice("dap", "codelldb not found.\nRun: :MasonInstall codelldb", WARN)
    end)
    return
  end

  dap.adapters.codelldb = {
    type = "server",
    port = "${port}",
    executable = { command = codelldb_cmd, args = { "--port", "${port}" } },
  }
  local base = {
    name = "Launch file",
    type = "codelldb",
    request = "launch",
    program = function()
      return vim.fn.input("Path to executable: ", vim.fn.getcwd() .. "/", "file")
    end,
    cwd = "${workspaceFolder}",
    stopOnEntry = false,
  }
  set_default(dap, "c", { vim.deepcopy(base) })
  set_default(dap, "cpp", { vim.deepcopy(base) })
end

local function setup_go(dap, mason)
  register_adapter(dap, "delve", { "go" }, function()
    local dlv = mason.bin("dlv")
    if vim.fn.executable(dlv) ~= 1 then
      return nil
    end
    return {
      type = "server",
      port = "${port}",
      executable = { command = dlv, args = { "dap", "-l", "127.0.0.1:${port}" } },
    }
  end, {
    { type = "delve", name = "Debug", request = "launch", program = "${file}" },
    { type = "delve", name = "Debug test", request = "launch", mode = "test", program = "${file}" },
    {
      type = "delve",
      name = "Debug test (go.mod)",
      request = "launch",
      mode = "test",
      program = "./${relativeFileDirname}",
    },
  }, "[dap] delve not found.\nRun: :MasonInstall delve")
end

local function setup_js(dap, mason)
  local script, alternate = mason.js_debug_script()
  local node_bin = vim.fn.exepath("node")

  if node_bin == "" then
    vim.schedule(function()
      send_notice("dap", "node not found — JS/TS debugging unavailable", WARN)
    end)
    return
  end
  if not script then
    vim.schedule(function()
      send_notice(
        "dap",
        "js-debug-adapter not installed or path not found.\n"
          .. "Run: :MasonInstall js-debug-adapter\n"
          .. "If already installed, the Mason package layout may have changed.\n"
          .. "Check: "
          .. mason.packages_root()
          .. "/js-debug-adapter/",
        WARN
      )
    end)
    return
  end
  if alternate then
    send_notice("dap", "js-debug-adapter found at alternate path: " .. script, DEBUG)
  end

  dap.adapters["pwa-node"] = {
    type = "server",
    host = "localhost",
    port = "${port}",
    executable = { command = node_bin, args = { script, "${port}" } },
  }
  local js_launch = {
    {
      type = "pwa-node",
      request = "launch",
      name = "Launch file",
      program = "${file}",
      cwd = "${workspaceFolder}",
    },
    {
      type = "pwa-node",
      request = "attach",
      name = "Attach",
      processId = function()
        return require("dap.utils").pick_process()
      end,
      cwd = "${workspaceFolder}",
    },
  }
  set_default(dap, "javascript", js_launch)
  set_default(dap, "javascriptreact", js_launch)

  local ts_launch = vim.deepcopy(js_launch)
  ts_launch[1] = vim.tbl_extend("force", ts_launch[1], { name = "Launch TS file", runtimeExecutable = "ts-node" })
  set_default(dap, "typescript", ts_launch)
  set_default(dap, "typescriptreact", ts_launch)
end

local function setup_ruby(dap, mason)
  dap.adapters.ruby = function(callback, config)
    local use_bundle = vim.fn.executable("bundle") == 1
    local rdbg_bin = (function()
      if vim.fn.executable("rdbg") == 1 then
        return vim.fn.exepath("rdbg")
      end
      local m = mason.bin("rdbg")
      if vim.fn.executable(m) == 1 then
        return m
      end
      return nil
    end)()

    if not use_bundle and not rdbg_bin then
      send_notice("dap", "Ruby debugger (rdbg) not found.\nRun: gem install rdbg", WARN)
      callback({
        type = "server",
        host = "127.0.0.1",
        port = "${port}",
        executable = { command = "false", args = {} },
      })
      return
    end

    local args = use_bundle
        and { "exec", "rdbg", "-n", "--open", "--port", "${port}", "-c", "--", "ruby", config.program }
      or { "-n", "--open", "--port", "${port}", "-c", "--", "ruby", config.program }
    callback({
      type = "server",
      host = "127.0.0.1",
      port = "${port}",
      executable = { command = use_bundle and "bundle" or rdbg_bin, args = args },
    })
  end

  set_default(dap, "ruby", {
    {
      type = "ruby",
      name = "Debug current file (bundle)",
      request = "attach",
      localfs = true,
      program = "${file}",
    },
    {
      type = "ruby",
      name = "Debug current file (rdbg)",
      request = "attach",
      localfs = true,
      program = "${file}",
    },
  })
end

local function setup_elixir(dap, mason)
  register_adapter(dap, "mix_task", { "elixir" }, function()
    local pkg_dbg = mason.pkg("elixir-ls/debugger.sh")
    local standalone = vim.fn.exepath("elixir-ls-debugger")
    if vim.fn.filereadable(pkg_dbg) == 1 then
      return { type = "executable", command = pkg_dbg, args = {} }
    end
    if standalone ~= "" then
      return { type = "executable", command = standalone, args = {} }
    end
    return nil
  end, {
    {
      type = "mix_task",
      name = "mix test",
      task = "test",
      taskArgs = { "--trace" },
      request = "launch",
      startApps = true,
      projectDir = "${workspaceFolder}",
      requireFiles = { "test/**/test_helper.exs", "test/**/*_test.exs" },
    },
    {
      type = "mix_task",
      name = "mix phx.server",
      task = "phx.server",
      request = "launch",
      projectDir = "${workspaceFolder}",
    },
  }, "[dap] Elixir DAP debugger not found.\nRun :MasonInstall elixir-ls")
end

-- The names dap.lua re-binds.
M.schedule_sync = schedule_sync
M.exception_breakpoints = exception_breakpoints
M.setup_java = setup_java
M.setup_kotlin = setup_kotlin
M.setup_codelldb = setup_codelldb
M.setup_go = setup_go
M.setup_js = setup_js
M.setup_ruby = setup_ruby
M.setup_elixir = setup_elixir

return M
