-- lua/plugins/editor.lua — editor tooling
--

local send_notice = require("util.notify").send
local try = require("util.notify").try
return {

  -- ── Harpoon ────────────────────────────────────────────────────────────────
  {
    "ThePrimeagen/harpoon",
    branch = "harpoon2",
    dependencies = { "nvim-lua/plenary.nvim", "nvim-telescope/telescope.nvim" },
    event = "VeryLazy",
    opts = {
      settings = {
        save_on_toggle = true,
        save_on_change = true,
        enter_on_select = false,
        key = function()
          local ok, path = pcall(require, "util.path")
          if ok then
            local root = path.find_root()
            if root and root ~= "" then
              return root
            end
          end
          return vim.uv.cwd() or ""
        end,
      },
    },
    config = function(_, opts)
      local ok, err = pcall(function()
        require("harpoon"):setup(opts)
      end)
      if not ok then
        vim.notify("harpoon setup failed: " .. tostring(err), vim.log.levels.WARN)
      end
    end,
  },

  -- ── Telescope ──────────────────────────────────────────────────────────────
  {
    "nvim-telescope/telescope.nvim",
    cmd = "Telescope",
    dependencies = {
      "nvim-lua/plenary.nvim",
      "nvim-telescope/telescope-fzf-native.nvim",
      "nvim-tree/nvim-web-devicons",
    },
    config = function()
      local ok, err = try("telescope", function()
        require("telescope").setup({
          defaults = {
            layout_strategy = "horizontal",
            layout_config = { height = 0.9, preview_cutoff = 120, prompt_position = "bottom" },
            sorting_strategy = "ascending",
            file_ignore_patterns = {
              "node_modules/",
              "^%.git/",
              "%.venv/",
              "__pycache__/",
              "^dist/",
              "^build/",
            },
          },
          extensions = {
            fzf = {
              fuzzy = true,
              override_generic_sorter = true,
              override_file_sorter = true,
              case_mode = "smart_case",
            },
          },
        })

        -- Load fzf only if its native library was successfully built.
        local ok_fzf, err_fzf = pcall(function()
          require("telescope").load_extension("fzf")
        end)
        if not ok_fzf then
          send_notice(
            "telescope",
            "fzf-native extension failed to load: "
              .. tostring(err_fzf)
              .. "\nThe native library may not have been compiled. Run:\n"
              .. "  cd ~/.local/share/nvim/lazy/telescope-fzf-native.nvim && make\n"
              .. "Falling back to the built-in sorter.",
            vim.log.levels.WARN
          )
        end

        local ok_wt, err_wt = pcall(function()
          require("telescope").load_extension("git_worktree")
        end)
        if not ok_wt then
          send_notice("telescope", "git_worktree extension failed: " .. tostring(err_wt), vim.log.levels.WARN)
        end
      end)

      if not ok then
        send_notice("telescope", "setup failed: " .. tostring(err), vim.log.levels.WARN)
      end
    end,
  },

  -- ── telescope-fzf-native ──────────────────────────────────────────────────
  --
  {
    "nvim-telescope/telescope-fzf-native.nvim",
    lazy = true,
    build = (function()
      if vim.fn.executable("cmake") == 1 then
        return "cmake -S. -Bbuild -DCMAKE_BUILD_TYPE=Release && cmake --build build --config Release && cmake --install build --prefix build"
      elseif vim.fn.executable("make") == 1 then
        return "make"
      end
      return nil
    end)(),
  },

  -- ── Project-scoped Telescope search ────────────────────────────────────────
  {
    "nvim-telescope/telescope.nvim",
    keys = {
      {
        "<leader>fP",
        function()
          -- expected: the plugin may not be installed
          local ok_path, path = pcall(require, "util.path")
          local root = (ok_path and path.find_root()) or vim.fn.getcwd()
          -- expected: the plugin may not be installed
          local ok, tb = pcall(require, "telescope.builtin")
          if ok then
            try("search", tb.live_grep, { cwd = root, prompt_title = "Grep: " .. vim.fn.fnamemodify(root, ":~") })
          end
        end,
        desc = "Live grep (project root)",
      },
      {
        "<leader>fp",
        function()
          local ok_path, path = pcall(require, "util.path")
          local root = (ok_path and path.find_root()) or vim.fn.getcwd()
          local ok, tb = pcall(require, "telescope.builtin")
          if ok then
            pcall(tb.find_files, { cwd = root, prompt_title = "Files: " .. vim.fn.fnamemodify(root, ":~") })
          end
        end,
        desc = "Find files (project root)",
      },
    },
  },

  -- ── mini.visits — frecency-based file switching ───────────────────────────
  {
    "echasnovski/mini.nvim",
    keys = {
      {
        "<leader>fv",
        function()
          local ok_v, visits = pcall(require, "mini.visits")
          if not ok_v then
            send_notice("visits", "mini.visits not available", vim.log.levels.WARN)
            return
          end
          local ok_path, path = pcall(require, "util.path")
          local root = (ok_path and path.find_root()) or vim.fn.getcwd()

          local paths = vim.tbl_filter(function(p)
            return p == root or vim.startswith(p, root .. "/")
          end, visits.list_paths() or {})

          if #paths == 0 then
            send_notice("visits", "no visits recorded for this project", vim.log.levels.INFO)
            return
          end

          local ok_tb, tb = pcall(require, "telescope.builtin")
          if not ok_tb then
            send_notice("visits", "telescope not available", vim.log.levels.WARN)
            return
          end

          local tmpfile = vim.fn.tempname()
          if not pcall(vim.fn.writefile, paths, tmpfile) then
            send_notice("visits", "failed to build frecency file list", vim.log.levels.WARN)
            return
          end

          try("search", tb.find_files, {
            find_command = { "cat", tmpfile },
            prompt_title = "Recent files (frecency)",
            cwd = root,
          })

          vim.defer_fn(function()
            -- Only delete if the file still exists (not already cleaned up).
            -- expected: the file may be missing or unreadable
            local ok_stat, _ = pcall(vim.uv.fs_stat, tmpfile)
            if ok_stat then
              -- expected: the file may be missing or unreadable
              pcall(os.remove, tmpfile)
            end
          end, 30000)
        end,
        desc = "Frequent/recent files (mini.visits)",
      },
    },
  },

  -- ── Spectre ────────────────────────────────────────────────────────────────
  {
    "nvim-pack/nvim-spectre",
    cmd = "Spectre",
    dependencies = "nvim-lua/plenary.nvim",
    opts = {
      color_devicons = true,
      open_cmd = "noswapfile vnew",
      find_engine = {
        rg = { cmd = "rg", args = { "--color=never", "--no-heading", "--with-filename", "--line-number", "--column" } },
      },
      replace_engine = { sed = { cmd = "sed", args = nil } },
    },
  },

  -- ── Todo comments ──────────────────────────────────────────────────────────
  {
    "folke/todo-comments.nvim",
    -- event-loaded so TODO/FIXME comments are highlighted; cmd-only meant no highlighting
    -- until the first :TodoTelescope or ]t.
    event = { "BufReadPost", "BufNewFile" },
    cmd = { "TodoTelescope", "TodoQuickFix", "TodoLocList" },
    dependencies = "nvim-lua/plenary.nvim",
    keys = { { "<leader>xT", "<cmd>TodoTelescope<cr>", desc = "Find TODOs" } },
    opts = {
      signs = false,
      keywords = {
        FIX = { icon = " ", color = "error", alt = { "FIXME", "BUG", "FIXIT", "ISSUE" } },
        TODO = { icon = " ", color = "info" },
        HACK = { icon = " ", color = "warning" },
        WARN = { icon = " ", color = "warning", alt = { "WARNING", "XXX" } },
        PERF = { icon = " ", alt = { "OPTIM", "PERFORMANCE", "OPTIMIZE" } },
        NOTE = { icon = " ", color = "hint", alt = { "INFO" } },
        TEST = { icon = "⚙ ", color = "test", alt = { "TESTING", "PASSED", "FAILED" } },
      },
    },
  },

  -- ── Neo-tree ───────────────────────────────────────────────────────────────
  {
    "nvim-neo-tree/neo-tree.nvim",
    branch = "v3.x",
    cmd = "Neotree",
    dependencies = { "nvim-lua/plenary.nvim", "nvim-tree/nvim-web-devicons", "MunifTanjim/nui.nvim" },
    keys = {
      { "<leader>ee", "<cmd>Neotree reveal<cr>", desc = "Toggle explorer" },
      { "<leader>ef", "<cmd>Neotree focus<cr>", desc = "Focus explorer" },
      { "<leader>ec", "<cmd>Neotree close<cr>", desc = "Close explorer" },
      { "<leader>er", "<cmd>Neotree refresh<cr>", desc = "Refresh explorer" },
    },
    opts = {
      close_if_last_window = false,
      popup_border_style = "rounded",
      enable_git_status = true,
      enable_diagnostics = true,
      filesystem = {
        follow_current_file = { enabled = true, leave_dirs_open = false },
        hijack_netrw_behavior = "open_current",
        use_libuv = true,
        filtered_items = {
          visible = false,
          hide_dotfiles = true,
          hide_gitignored = true,
          always_show = { ".env", ".gitignore" },
        },
      },
    },
  },

  -- ── Oil: edit the filesystem as a buffer ──────────────────────────────────
  {
    "stevearc/oil.nvim",
    cmd = "Oil",
    keys = {
      { "-", "<cmd>Oil<cr>", desc = "Oil: parent directory" },
      { "<leader>eo", "<cmd>Oil<cr>", desc = "Open Oil" },
    },
    opts = {},
  },

  -- ── Flash ──────────────────────────────────────────────────────────────────
  {
    "folke/flash.nvim",
    event = "VeryLazy",
    opts = { modes = { search = { enabled = false }, char = { enabled = false } } },
    config = function(_, opts)
      require("util.safe_setup").run("flash", function()
        require("flash").setup(opts)
      end, "run :Lazy update flash.nvim")
    end,
  },

  -- ── vim-tmux-navigator ────────────────────────────────────────────────────
  {
    "christoomey/vim-tmux-navigator",
    cmd = { "TmuxNavigateLeft", "TmuxNavigateDown", "TmuxNavigateUp", "TmuxNavigateRight" },
    init = function()
      vim.g.tmux_navigator_no_mappings = 1
      vim.g.tmux_navigator_no_wrap = 1
      vim.g.tmux_navigator_preserve_zoom = 1
    end,
    keys = {
      {
        "<C-h>",
        "<cmd>TmuxNavigateLeft<cr>",
        mode = "n",
        noremap = true,
        silent = true,
        desc = "Navigate left  (split/pane)",
      },
      {
        "<C-j>",
        "<cmd>TmuxNavigateDown<cr>",
        mode = "n",
        noremap = true,
        silent = true,
        desc = "Navigate down  (split/pane)",
      },
      {
        "<C-k>",
        "<cmd>TmuxNavigateUp<cr>",
        mode = "n",
        noremap = true,
        silent = true,
        desc = "Navigate up    (split/pane)",
      },
      {
        "<C-l>",
        "<cmd>TmuxNavigateRight<cr>",
        mode = "n",
        noremap = true,
        silent = true,
        desc = "Navigate right (split/pane)",
      },
    },
  },

  -- ── Sessions ───────────────────────────────────────────────────────────────
  {
    "folke/persistence.nvim",
    event = "BufReadPre",
    config = function()
      require("persistence").setup({
        dir = vim.fn.stdpath("state") .. "/sessions/",
        options = vim.opt.sessionoptions:get(),
      })
    end,
    keys = {
      {
        "<leader>qs",
        function()
          require("persistence").load()
        end,
        desc = "Restore session",
      },
      {
        "<leader>ql",
        function()
          require("persistence").load({ last = true })
        end,
        desc = "Restore last session",
      },
      {
        "<leader>qd",
        function()
          require("persistence").stop()
        end,
        desc = "Stop session saving",
      },
    },
  },

  -- ── Template ───────────────────────────────────────────────────────────────
  {
    "nvimdev/template.nvim",
    cmd = "Template",
    config = function()
      -- expected: the plugin may not be installed
      local ok, template = pcall(require, "template")
      if not ok then
        return
      end
      local function git_cfg(key)
        -- expected: a missing git binary or unset key is reported as no value
        local ok_run, res = pcall(function()
          return vim.system({ "git", "config", key }, { text = true }):wait()
        end)
        if not ok_run or res.code ~= 0 then
          return nil
        end
        local val = vim.trim(res.stdout or "")
        return val ~= "" and val or nil
      end
      require("util.safe_setup").run("template", function()
        template.setup({
          temp_dir = vim.fn.stdpath("config") .. "/templates",
          auto_name = false,
          author_name = git_cfg("user.name") or "Your Name",
          author_email = git_cfg("user.email") or "your.email@example.com",
          web_devicons = true,
        })
      end, "run :Lazy update template.nvim")
    end,
  },
}
