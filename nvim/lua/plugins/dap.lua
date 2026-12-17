-- lua/plugins/dap.lua — Debug Adapter Protocol: UI, adapters, breakpoints, project configurations
--
-- Configurations have two layers, and a filetype shows one of them at a time:
--   defaults  recorded by each language's setup through set_default(ft, configs);
--   overlay   .nvim-dap.lua at the current buffer's project root (trust-gated). It replaces a
--             filetype's defaults while you are in that project.
-- Leaving the project restores the defaults, so one project's configurations never stay live in another.
--
-- Java: nvim-jdtls creates dap.adapters.java only once a jdtls client is attached. Java therefore uses a
-- stub under its own name, java_deferred, which runs nvim-jdtls's setup on first use. The name does not
-- collide with nvim-jdtls's own check for an existing adapter.

local send_notice = require("util.notify").send
local flags = require("core.flags")
local path = require("util.path")
local safe = require("util.safe_setup")
-- ── Configuration layers ──────────────────────────────────────────────────────
---@param dap table
---@return table
--- Record a filetype's default configurations. A project overlay can replace them while it applies.
---@param dap     table
---@param ft      string
---@param configs table
--- Make the overlay match the current buffer's project. The overlay decides whether anything changed.
---@param dap table
--- Sync on the next loop tick, so buffer and window state have settled.
---@param dap table
-- ── Adapter helpers ───────────────────────────────────────────────────────────
--- Register an adapter and its configurations. A failed check reports once and leaves the filetypes alone.
---@param dap       table
---@param name      string
---@param filetypes string[]
---@param check     fun(): table|nil  returns the adapter, or nil when its tool is missing
---@param configs   table
---@param warn_msg  string
-- ── Exception-breakpoint picker ───────────────────────────────────────────────
-- ── Language setups ───────────────────────────────────────────────────────────
local WARN = vim.log.levels.WARN
local H = require("plugins.dap_setup_helpers")
local schedule_sync = H.schedule_sync
local exception_breakpoints = H.exception_breakpoints
local setup_java = H.setup_java
local setup_kotlin = H.setup_kotlin
local setup_codelldb = H.setup_codelldb
local setup_go = H.setup_go
local setup_js = H.setup_js
local setup_ruby = H.setup_ruby
local setup_elixir = H.setup_elixir

-- ── Spec ──────────────────────────────────────────────────────────────────────

return {
  {
    "mfussenegger/nvim-dap",
    dependencies = { "rcarriga/nvim-dap-ui", "nvim-neotest/nvim-nio" },
    -- F5–F11 and <leader>;{b,c,...} are owned by core/keymaps.lua
    keys = {
      { "<leader>;E", exception_breakpoints, desc = "DAP: Configure exception breakpoints" },
    },
    config = function()
      local dap = require("dap")
      local dapui = require("dapui")
      local mason = require("toolchain.mason")

      -- ── DAP UI ───────────────────────────────────────────────────────────────
      safe.run("dap-ui", function()
        dapui.setup({
          icons = { expanded = "▾", collapsed = "▸", current_frame = "▸" },
          layouts = {
            {
              elements = {
                { id = "scopes", size = 0.25 },
                { id = "breakpoints", size = 0.25 },
                { id = "stacks", size = 0.25 },
                { id = "watches", size = 0.25 },
              },
              size = 40,
              position = "left",
            },
            {
              elements = { { id = "repl", size = 0.5 }, { id = "console", size = 0.5 } },
              size = 10,
              position = "bottom",
            },
          },
          controls = {
            enabled = true,
            element = "repl",
            icons = {
              pause = "",
              play = "",
              step_into = "",
              step_over = "",
              step_out = "",
              step_back = "",
              run_last = "▶▶",
              terminate = "⏹",
            },
          },
          floating = { max_width = 0.9, max_height = 0.5, border = "rounded" },
        })
      end, "run :Lazy update nvim-dap-ui")

      -- ── Signs ────────────────────────────────────────────────────────────────
      local signs = {
        DapBreakpoint = { text = "●", texthl = "DapBreakpoint", linehl = "", numhl = "" },
        DapStopped = { text = "▶", texthl = "DapStopped", linehl = "DapStoppedLine", numhl = "" },
        DapBreakpointCondition = { text = "◆", texthl = "DapBreakpoint", linehl = "", numhl = "" },
        DapBreakpointRejected = { text = "✖", texthl = "DapBreakpoint", linehl = "", numhl = "" },
        DapLogPoint = { text = "◉", texthl = "DapLogPoint", linehl = "", numhl = "" },
      }
      for sign, cfg in pairs(signs) do
        -- expected: the sign may already be defined
        pcall(vim.fn.sign_define, sign, cfg)
      end

      -- ── Listeners ────────────────────────────────────────────────────────────
      local function safe_open()
        -- expected: the debugger UI is optional
        pcall(dapui.open)
      end
      local function safe_close()
        -- expected: the debugger UI is optional
        pcall(dapui.close)
      end
      dap.listeners.after.event_initialized["dapui_config"] = safe_open
      dap.listeners.before.event_terminated["dapui_config"] = safe_close
      dap.listeners.before.event_exited["dapui_config"] = safe_close

      -- ── Language adapters, set up when a buffer of that language first opens ─
      local function ft_wanted(ft, pattern)
        if type(pattern) == "table" then
          return vim.tbl_contains(pattern, ft)
        end
        return ft == pattern
      end

      local deferred = {
        {
          pattern = "java",
          suffix = "Java",
          fn = function()
            setup_java(dap)
          end,
        },
        {
          pattern = "kotlin",
          suffix = "Kotlin",
          fn = function()
            setup_kotlin(dap, mason)
          end,
        },
        {
          pattern = { "c", "cpp", "rust", "zig" },
          suffix = "Codelldb",
          fn = function()
            setup_codelldb(dap, mason)
          end,
        },
        {
          pattern = "go",
          suffix = "Go",
          fn = function()
            setup_go(dap, mason)
          end,
        },
        {
          pattern = { "javascript", "typescript", "javascriptreact", "typescriptreact" },
          suffix = "Js",
          fn = function()
            setup_js(dap, mason)
          end,
        },
        {
          pattern = "ruby",
          suffix = "Ruby",
          fn = function()
            setup_ruby(dap, mason)
          end,
        },
        {
          pattern = "elixir",
          suffix = "Elixir",
          fn = function()
            setup_elixir(dap, mason)
          end,
        },
      }

      for _, entry in ipairs(deferred) do
        local done = false
        local function run()
          if done then
            return
          end
          done = true
          local ok, err = pcall(entry.fn)
          if not ok then
            send_notice("dap", ("%s adapter setup failed: %s"):format(entry.suffix, tostring(err)), WARN)
          end
        end

        vim.api.nvim_create_autocmd("FileType", {
          pattern = entry.pattern,
          once = true,
          group = vim.api.nvim_create_augroup("DapDeferred" .. entry.suffix, { clear = true }),
          callback = run,
          desc = "Register DAP adapter: " .. entry.suffix,
        })

        for _, buf in ipairs(vim.api.nvim_list_bufs()) do
          if vim.api.nvim_buf_is_loaded(buf) and ft_wanted(vim.bo[buf].filetype, entry.pattern) then
            run()
            break
          end
        end
      end

      -- ── Persistent breakpoints ───────────────────────────────────────────────
      local function get_bp_file()
        local root = path.find_root() or vim.fn.getcwd()
        local hash = vim.fn.sha256(root):sub(1, 16)
        local dir = vim.fn.stdpath("data") .. "/dap-breakpoints"
        if vim.fn.isdirectory(dir) ~= 1 then
          vim.fn.mkdir(dir, "p")
        end
        return dir .. "/" .. hash .. ".json"
      end

      local function serialize_breakpoints(bp_data)
        local bps = {}
        for bufnr, buf_bps in pairs(bp_data) do
          -- expected: the buffer may have been wiped
          local ok_name, bp_path = pcall(vim.api.nvim_buf_get_name, bufnr)
          if not ok_name then
            bp_path = ""
          end
          if bp_path ~= "" and #buf_bps > 0 then
            bps[bp_path] = vim.tbl_map(function(bp)
              return { line = bp.line, condition = bp.condition, log_message = bp.log_message }
            end, buf_bps)
          end
        end
        return bps
      end

      local function save_breakpoints()
        local ok_bp, bp_data = pcall(function()
          return require("dap.breakpoints").get()
        end)
        if not ok_bp then
          return
        end
        local bps = serialize_breakpoints(bp_data)
        local bp_file = get_bp_file()
        if next(bps) == nil then
          pcall(os.remove, bp_file)
          return
        end
        local wrote, werr = pcall(vim.fn.writefile, { vim.json.encode(bps) }, bp_file)
        if not wrote then
          send_notice("dap", "breakpoints not saved: " .. tostring(werr), WARN)
        end
      end

      local function set_bps_scheduled(bufnr, entries)
        vim.schedule(function()
          if vim.b[bufnr] and vim.b[bufnr].large_file then
            return
          end
          for _, bp in ipairs(entries) do
            pcall(function()
              require("dap.breakpoints").set(
                { condition = bp.condition, log_message = bp.log_message },
                bufnr,
                math.floor(bp.line)
              )
            end)
          end
        end)
      end

      local function load_breakpoints()
        local ok_read, lines = pcall(vim.fn.readfile, get_bp_file())
        if not ok_read or not lines or #lines == 0 then
          return
        end
        local ok_j, bps = pcall(vim.json.decode, table.concat(lines, "\n"))
        if not ok_j or not bps then
          send_notice("dap", "breakpoints file is not valid JSON, so none were restored: " .. get_bp_file(), WARN)
          return
        end
        for file, entries in pairs(bps) do
          local bufnr = vim.fn.bufnr(file)
          if bufnr ~= -1 then
            set_bps_scheduled(bufnr, entries)
          else
            local aug = vim.api.nvim_create_augroup("DapBpRestore_" .. vim.fn.sha256(file):sub(1, 32), { clear = true })
            vim.api.nvim_create_autocmd("BufReadPost", {
              pattern = "*",
              group = aug,
              callback = function(e)
                if vim.api.nvim_buf_get_name(e.buf) ~= file then
                  return
                end
                set_bps_scheduled(e.buf, entries)
                -- expected: the augroup may already be gone
                pcall(vim.api.nvim_del_augroup_by_id, aug)
              end,
            })
          end
        end
      end

      vim.api.nvim_create_autocmd("VimLeavePre", {
        group = vim.api.nvim_create_augroup("DapBreakpointsSave", { clear = true }),
        callback = save_breakpoints,
      })

      local _bp_autosave_timer = nil
      local autosave_ms = flags.get("dap_bp_autosave_ms")

      local function stop_bp_autosave()
        if _bp_autosave_timer then
          -- expected: the timer may already be closed
          pcall(function()
            _bp_autosave_timer:stop()
            _bp_autosave_timer:close()
          end)
          _bp_autosave_timer = nil
        end
      end

      local function start_bp_autosave()
        if autosave_ms <= 0 then
          return
        end
        if _bp_autosave_timer then
          return
        end
        _bp_autosave_timer = vim.uv.new_timer()
        _bp_autosave_timer:start(
          autosave_ms,
          autosave_ms,
          vim.schedule_wrap(function()
            save_breakpoints()
          end)
        )
      end

      dap.listeners.after.event_initialized["bp_autosave"] = start_bp_autosave
      dap.listeners.before.event_terminated["bp_autosave"] = stop_bp_autosave
      dap.listeners.before.event_exited["bp_autosave"] = stop_bp_autosave

      vim.api.nvim_create_autocmd("VimLeavePre", {
        group = vim.api.nvim_create_augroup("DapBpAutosaveStop", { clear = true }),
        callback = stop_bp_autosave,
      })

      vim.schedule(load_breakpoints)
      vim.api.nvim_create_autocmd("SessionLoadPost", {
        group = vim.api.nvim_create_augroup("DapBreakpointsLoad", { clear = true }),
        callback = load_breakpoints,
      })

      -- ── Project overlay ──────────────────────────────────────────────────────
      schedule_sync(dap)
      vim.api.nvim_create_autocmd({ "BufEnter", "DirChanged" }, {
        group = vim.api.nvim_create_augroup("DapProjectConfig", { clear = true }),
        callback = function()
          if vim.bo.buftype == "" then
            schedule_sync(dap)
          end
        end,
        desc = "Apply the current project's .nvim-dap.lua overlay",
      })
    end,
  },

  -- mason-nvim-dap removed: it expects adapter names (python/js/...), not Mason package names,
  -- and :MasonInstallAll (util.packages) already installs every DAP package.

  {
    "rcarriga/nvim-dap-virtual-text",
    dependencies = "mfussenegger/nvim-dap",
    event = "VeryLazy",
    opts = {
      enabled = true,
      highlight_changed_variables = true,
      highlight_new_as_changed = true,
      show_stop_reason = true,
      commented = false,
    },
    config = function(_, opts)
      safe.run("dap-virtual-text", function()
        require("nvim-dap-virtual-text").setup(opts)
      end, "run :Lazy update nvim-dap-virtual-text")
    end,
  },
}
