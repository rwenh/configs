-- lua/plugins/completion.lua — blink.cmp completion
--

local send_notice = require("util.notify").send
local flags = require("core.flags")
local try = require("util.notify").try
return {
  {
    "saghen/blink.cmp",
    version = "1.*",
    event = { "InsertEnter", "CmdlineEnter" },
    dependencies = {
      "rafamadriz/friendly-snippets",
      "L3MON4D3/LuaSnip",
    },

    opts = {
      keymap = {
        preset = "default",
        ["<C-Space>"] = { "show", "show_documentation", "hide_documentation" },
        ["<C-q>"] = { "hide" },
        ["<CR>"] = { "accept", "fallback" },
        ["<Tab>"] = { "snippet_forward", "fallback" },
        ["<S-Tab>"] = { "snippet_backward", "fallback" },
        ["<C-p>"] = { "select_prev" },
        ["<C-n>"] = { "select_next" },
        ["<C-k>"] = { "select_prev" },
        ["<C-j>"] = { "select_next" },
        ["<C-b>"] = { "scroll_documentation_up", "fallback" },
        ["<C-f>"] = { "scroll_documentation_down", "fallback" },
      },

      appearance = {
        use_nvim_cmp_as_default = false,
        nerd_font_variant = "mono",
      },

      sources = {
        default = { "lsp", "path", "snippets", "buffer" },
        providers = {
          lsp = { name = "LSP", module = "blink.cmp.sources.lsp", min_keyword_length = 0 },
          path = { name = "Path", module = "blink.cmp.sources.path" },
          snippets = { name = "Snippets", module = "blink.cmp.sources.snippets", min_keyword_length = 2 },
          buffer = {
            name = "Buffer",
            module = "blink.cmp.sources.buffer",
            min_keyword_length = 2,
            score_offset = -3,
          },
          cmdline = { name = "cmdline", module = "blink.cmp.sources.cmdline", min_keyword_length = 0 },
          dadbod = { name = "Dadbod", module = "vim_dadbod_completion.blink" },
        },
        per_filetype = vim.tbl_extend("keep", flags.get("completion_sources_by_ft") or {}, {
          sql = { "dadbod", "snippets", "buffer" },
          mysql = { "dadbod", "snippets", "buffer" },
          plsql = { "dadbod", "snippets", "buffer" },
        }),
      },

      cmdline = { keymap = { preset = "enter" }, sources = { "cmdline" } },

      completion = {
        accept = { auto_brackets = { enabled = true } },
        menu = {
          border = "rounded",
          draw = {
            treesitter = { "lsp" },
            columns = {
              { "label", "label_description", gap = 1 },
              { "kind_icon", "kind" },
            },
          },
        },
        documentation = {
          auto_show = true,
          auto_show_delay_ms = 200,
          window = { border = "rounded" },
        },
        ghost_text = { enabled = true },
      },

      signature = { enabled = true, window = { border = "rounded" } },
    },

    config = function(_, opts)
      -- ── LuaSnip integration ─────────────────────────────────────────────────
      local has_ls, ls = pcall(require, "luasnip")
      if not has_ls then
        ls = nil
        send_notice(
          "completion",
          "LuaSnip not loaded — snippets will use native vim.snippet.\n"
            .. "Run :Lazy install to ensure LuaSnip is installed.",
          vim.log.levels.WARN
        )
      else
        try("completion", function()
          require("luasnip.loaders.from_vscode").lazy_load()
        end)
      end

      opts.snippets = {
        expand = function(snippet)
          if has_ls and ls then
            try("completion", function()
              ls.lsp_expand(snippet)
            end)
          else
            pcall(function()
              vim.snippet.expand(snippet)
            end)
          end
        end,
        active = function(filter)
          if has_ls and ls then
            return ls.jumpable(filter and filter.direction or 1)
          end
          return vim.snippet.active(filter)
        end,
        jump = function(direction)
          if has_ls and ls then
            ls.jump(direction)
          else
            vim.snippet.jump(direction)
          end
        end,
      }

      local ok = pcall(function()
        require("blink.cmp").setup(opts)
      end)
      if not ok then
        vim.notify("blink.cmp setup failed", vim.log.levels.ERROR)
      end
    end,
  },

  -- Language snippets are queued by lang specs via util.snippets.register().
  {
    "L3MON4D3/LuaSnip",
    config = function()
      -- expected: the plugin may not be installed
      local ok, snippets = pcall(require, "util.snippets")
      if ok then
        snippets.flush()
      end
    end,
  },
}
