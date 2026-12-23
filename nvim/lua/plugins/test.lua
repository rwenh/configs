-- lua/plugins/test.lua — neotest + coverage
--

local send_notice = require("util.notify").send
local flags = require("core.flags")
local _vitest_cache = require("util.cache").new({ name = "test.vitest", ttl = math.huge })
local try = require("util.notify").try

return {
  {
    "nvim-neotest/neotest",
    dependencies = {
      "nvim-lua/plenary.nvim",
      "nvim-treesitter/nvim-treesitter",
      "nvim-neotest/neotest-python",
      "rouge8/neotest-rust",
      "nvim-neotest/neotest-go",
      "olimorris/neotest-rspec",
      "jfpedroza/neotest-elixir",
      "marilari88/neotest-vitest",
      "haydenmeade/neotest-jest",
      "rcasia/neotest-java",
      "codymikol/neotest-kotlin",
    },
    keys = {
      {
        "<leader>'n",
        function()
          try("test", function()
            require("neotest").run.run()
          end)
        end,
        desc = "Test nearest",
      },
      {
        "<leader>'f",
        function()
          try("test", function()
            require("neotest").run.run(vim.fn.expand("%"))
          end)
        end,
        desc = "Test file",
      },
      {
        "<leader>'a",
        function()
          try("test", function()
            require("neotest").run.run(vim.uv.cwd())
          end)
        end,
        desc = "Test all",
      },
      {
        "<leader>'u",
        function()
          try("test", function()
            require("neotest").summary.toggle()
          end)
        end,
        desc = "Test summary",
      },
      {
        "<leader>'o",
        function()
          try("test", function()
            require("neotest").output.open({ enter = true })
          end)
        end,
        desc = "Test output",
      },
      {
        "<leader>'p",
        function()
          try("test", function()
            require("neotest").output_panel.toggle()
          end)
        end,
        desc = "Test panel",
      },
      {
        "<leader>'d",
        function()
          try("test", function()
            require("neotest").run.run({ strategy = "dap" })
          end)
        end,
        desc = "Test debug nearest",
      },
      {
        "<leader>'P",
        function()
          local concurrency = flags.get("neotest_concurrency")
          try("test", function()
            require("neotest").run.run({ suite = true, concurrency = concurrency })
          end)
        end,
        desc = "Test all (parallel)",
      },
      {
        "<leader>'w",
        function()
          try("test", function()
            require("neotest").watch.toggle(vim.fn.expand("%"))
          end)
        end,
        desc = "Neotest watch file",
      },
      {
        "<leader>'W",
        function()
          try("test", function()
            local nt = require("neotest")
            nt.watch.stop()
            nt.watch.toggle(vim.uv.cwd())
          end)
        end,
        desc = "Neotest watch suite",
      },
      {
        "<leader>'cv",
        function()
          try("test", function()
            require("coverage").load(true)
          end)
        end,
        desc = "Coverage load + show",
      },
      {
        "<leader>'cs",
        function()
          try("test", function()
            require("coverage").summary()
          end)
        end,
        desc = "Coverage summary",
      },
      {
        "<leader>'ct",
        function()
          try("test", function()
            require("coverage").toggle()
          end)
        end,
        desc = "Coverage toggle highlights",
      },
    },

    config = function(_, opts)
      local ok, err = pcall(function()
        require("neotest").setup(opts)
      end)
      if not ok then
        send_notice("neotest", "setup failed: " .. tostring(err) .. "\nRun :checkhealth neotest", vim.log.levels.ERROR)
      end

      -- The vitest detection cache clears on DirChanged by itself (util.cache).
    end,

    opts = function()
      local function jest_cmd()
        -- expected: the plugin may not be installed
        local ok_path, path = pcall(require, "util.path")
        -- expected: the plugin may not be installed
        local ok_runner, runner = pcall(require, "toolchain.runner")
        if not ok_runner then
          return "npm test --"
        end
        local root = (ok_path and path.find_root(vim.fn.expand("%:p:h"))) or vim.fn.getcwd()
        local cmd = runner.detect_js_test_cmd(root)
        if cmd == "bun test" then
          return cmd
        end
        return cmd .. " --"
      end

      local VITEST_CONFIGS =
        { "vitest.config.ts", "vitest.config.js", "vitest.config.mts", "vitest.config.mjs", "vitest.config.cjs" }

      local function is_vitest_root(root)
        local hit, cached = _vitest_cache:lookup(root)
        if hit then
          return cached
        end
        for _, pat in ipairs(VITEST_CONFIGS) do
          if vim.fn.findfile(pat, root .. ";") ~= "" then
            _vitest_cache:set(root, true)
            return true
          end
        end
        _vitest_cache:set(root, false)
        return false
      end

      local function lazy_knows_plugin(plugin_name)
        -- expected: the plugin may not be installed
        local ok, lazy_config = pcall(require, "lazy.core.config")
        if not ok then
          return false
        end
        local plugins = lazy_config.plugins or {}
        for _, spec in pairs(plugins) do
          if type(spec) == "table" then
            local n = spec.name or (type(spec[1]) == "string" and spec[1]:match("[^/]+$"))
            if n and n:lower():find(plugin_name:lower(), 1, true) then
              return true
            end
          end
        end
        return false
      end

      local adapters = {}
      local function load_adapter(name, loader)
        local mod = name:gsub("%-", "/")
        local in_rtp = #vim.api.nvim_get_runtime_file("lua/" .. name .. ".lua", false) > 0
          or #vim.api.nvim_get_runtime_file("lua/" .. name .. "/init.lua", false) > 0
          or #vim.api.nvim_get_runtime_file("lua/" .. mod .. ".lua", false) > 0
          or #vim.api.nvim_get_runtime_file("lua/" .. mod .. "/init.lua", false) > 0

        local in_lazy = not in_rtp and lazy_knows_plugin(name)

        if not in_rtp and not in_lazy then
          return
        end

        local ok, adapter = pcall(loader)
        if ok and adapter then
          table.insert(adapters, adapter)
        else
          vim.schedule(function()
            send_notice("neotest", "adapter failed to load: " .. name, vim.log.levels.WARN)
          end)
        end
      end

      load_adapter("neotest-python", function()
        return require("neotest-python")({ runner = "pytest" })
      end)
      load_adapter("neotest-rust", function()
        return require("neotest-rust")({ dap_adapter = "codelldb" })
      end)
      load_adapter("neotest-go", function()
        return require("neotest-go")({})
      end)
      load_adapter("neotest-rspec", function()
        local use_bundle = vim.fn.executable("bundle") == 1
        return require("neotest-rspec")({
          rspec_cmd = function()
            return use_bundle and { "bundle", "exec", "rspec" } or { "rspec" }
          end,
        })
      end)
      load_adapter("neotest-elixir", function()
        return require("neotest-elixir")({})
      end)
      load_adapter("neotest-vitest", function()
        return require("neotest-vitest")({})
      end)
      load_adapter("neotest-jest", function()
        local jest = require("neotest-jest")({ jestCommand = jest_cmd })
        local orig = jest.is_test_file
        jest.is_test_file = function(file_path)
          -- expected: the plugin may not be installed
          local ok_p, p = pcall(require, "util.path")
          local root = (ok_p and p.find_root(vim.fn.fnamemodify(file_path, ":h"))) or vim.fn.getcwd()
          if is_vitest_root(root) then
            return false
          end
          return orig(file_path)
        end
        return jest
      end)
      load_adapter("neotest-java", function()
        return require("neotest-java")({ ignore_wrapper = false })
      end)
      load_adapter("neotest-kotlin", function()
        return require("neotest-kotlin")
      end)

      return {
        adapters = adapters,
        status = { virtual_text = true },
        output = { open_on_run = true },
        quickfix = { open = false },
      }
    end,
  },

  {
    "andythigpen/nvim-coverage",
    dependencies = "nvim-lua/plenary.nvim",
    cmd = "Coverage",
    opts = {},
  },
}
