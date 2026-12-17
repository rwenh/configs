-- lua/plugins/workflow.lua — Overseer task runner. Project templates come from util/project_templates.lua.

local flags = require("core.flags")
local notify = require("util.notify")
local WIN_OPTS = { border = "rounded", win_opts = { winblend = 5 } }

-- ── Inline shell-command runner ───────────────────────────────────────────────

local function run_shell_command_interactive()
  vim.ui.input({ prompt = "Shell command: ", completion = "shellcmd" }, function(input)
    if not input or vim.trim(input) == "" then
      return
    end
    local ok_task, task = pcall(require, "toolchain.task")
    if not ok_task then
      notify.send("workflow", "util.task not loaded", vim.log.levels.WARN)
      return
    end
    task.run({ cmd = input, interactive = false })
  end)
end

return {
  {
    "stevearc/overseer.nvim",
    cmd = { "OverseerRun", "OverseerToggle", "OverseerOpen", "OverseerClose", "OverseerShell", "OverseerTaskAction" },
    keys = {
      { "<leader>ot", "<cmd>OverseerToggle<cr>", desc = "Overseer: task list" },
      { "<leader>or", "<cmd>OverseerRun<cr>", desc = "Overseer: run task" },
      { "<leader>oa", "<cmd>OverseerTaskAction<cr>", desc = "Overseer: task action" },
      { "<leader>oc", "<cmd>OverseerClose<cr>", desc = "Overseer: close task list" },
      {
        "<leader>ob",
        function()
          local ok_ov, overseer = pcall(require, "overseer")
          if not ok_ov then
            return
          end

          local function open_picker_fallback()
            notify.send("overseer", "no 'build' template — opening task picker", vim.log.levels.INFO)
            vim.cmd("OverseerRun")
          end

          -- expected: the template may not exist; the picker below is the fallback
          local ok = pcall(function()
            overseer.run_template({ name = "build" }, function(task)
              if not task then
                vim.schedule(open_picker_fallback)
              end
            end)
          end)
          if not ok then
            open_picker_fallback()
          end
        end,
        desc = "Overseer: build",
      },
      { "<leader>os", run_shell_command_interactive, desc = "Overseer: shell command (prompted)" },
    },

    opts = function()
      return {
        templates = { "builtin" },
        auto_scroll = flags.get("overseer_auto_scroll") ~= false,
        task_list = {
          direction = "bottom",
          min_height = 10,
          max_height = 25,
          default_detail = 1,
          bindings = {
            ["<CR>"] = "RunAction",
            ["<C-e>"] = "Edit",
            ["o"] = "Open",
            ["p"] = "TogglePreview",
            ["<C-f>"] = "ScrollOutputDown",
            ["<C-b>"] = "ScrollOutputUp",
            ["?"] = "ShowHelp",
            ["<leader>ot"] = "Close",
          },
        },
        form = vim.tbl_extend("keep", { min_width = 80, zindex = 40 }, WIN_OPTS),
        confirm = vim.tbl_extend("keep", { min_width = 80, zindex = 40 }, WIN_OPTS),
        task_win = vim.tbl_extend("keep", { padding = 2 }, WIN_OPTS),
        log = { { type = "echo", level = vim.log.levels.WARN } },
      }
    end,

    config = function(_, opts)
      local overseer = require("overseer")
      local ok, err = pcall(function()
        overseer.setup(opts)
      end)
      if not ok then
        notify.send("overseer", "setup failed: " .. tostring(err), vim.log.levels.WARN)
        return
      end

      -- Built-in template: run the current file with the runner.
      overseer.register_template({
        name = "run current file",
        builder = function()
          local file = vim.fn.expand("%:p")
          local runner = require("toolchain.runner")
          local cmd = runner.resolve_run(file)
          return {
            cmd = cmd,
            name = "Run: " .. vim.fn.fnamemodify(file, ":t"),
            components = { "default" },
          }
        end,
        condition = {
          callback = function()
            if vim.fn.expand("%:p") == "" then
              return false
            end
            -- Filetype only: no command is resolved here, so listing templates has no side effects.
            return require("toolchain.runner").supports(vim.bo.filetype)
          end,
        },
      })

      overseer.register(require("util.project_templates").provider())
    end,
  },
}
