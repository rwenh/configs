-- lua/plugins/treesitter.lua — parsers (nvim-treesitter, main branch), highlighting, text objects, incremental
-- selection and the context header.
--
-- nvim-treesitter main installs parsers and queries, and Neovim highlights. Buffers start treesitter through
-- toolchain.treesitter, so the rules sit in one place. Requires Neovim 0.13+ and the tree-sitter CLI (0.26.1+).

local send_notice = require("util.notify").send
local flags = require("core.flags")
local ts = require("toolchain.treesitter")
local ts_select = require("util.ts_select")

local CAPTURES = {
  func = "@function.outer",
  func_i = "@function.inner",
  class = "@class.outer",
  class_i = "@class.inner",
  loop = "@loop.outer",
  loop_i = "@loop.inner",
  param = "@parameter.outer",
  param_i = "@parameter.inner",
  cond = "@conditional.outer",
  cond_i = "@conditional.inner",
}

-- jsonc has no parser on the main branch, so jsonc buffers keep Vim's regex syntax.
local PARSERS = {
  shell = { "bash", "diff", "git_rebase", "gitcommit" },
  systems = { "c", "cmake", "cpp", "rust", "zig", "fortran", "vhdl" },
  web = { "css", "html", "http", "javascript", "jsdoc", "json", "json5", "typescript", "tsx", "vue", "svelte" },
  lua = { "lua", "luadoc", "luap" },
  prose = { "markdown", "markdown_inline" },
  scripted = { "python", "ruby", "elixir", "heex", "eex" },
  jvm = { "java", "kotlin" },
  data = { "sql", "toml", "yaml", "query", "regex" },
  misc = { "julia", "vimdoc" },
  meta = { "comment" },
  go = { "go", "gomod", "gowork", "gosum" },
}

local function all_parsers()
  local disabled = {}
  local list = flags.get("ts_disable")
  if type(list) == "table" then
    for _, p in ipairs(list) do
      disabled[p] = true
    end
  end
  local result, seen = {}, {}
  for _, group in pairs(PARSERS) do
    for _, p in ipairs(group) do
      if not seen[p] and not disabled[p] then
        table.insert(result, p)
        seen[p] = true
      end
    end
  end
  table.sort(result)
  return result
end

-- The text-object and move keys keep the same letters as before: x and o select, n/x/o move.
local SELECT_KEYS = {
  af = { CAPTURES.func, "Select outer function" },
  ["if"] = { CAPTURES.func_i, "Select inner function" },
  ac = { CAPTURES.class, "Select outer class" },
  ic = { CAPTURES.class_i, "Select inner class" },
  al = { CAPTURES.loop, "Select outer loop" },
  il = { CAPTURES.loop_i, "Select inner loop" },
  aa = { CAPTURES.param, "Select outer parameter" },
  ia = { CAPTURES.param_i, "Select inner parameter" },
  ai = { CAPTURES.cond, "Select outer conditional" },
  ii = { CAPTURES.cond_i, "Select inner conditional" },
}

-- Lowercase letters jump to starts, uppercase to ends. Both use ] for next and [ for previous.
local MOVES = {
  { start = true, map = { f = CAPTURES.func, c = CAPTURES.class, a = CAPTURES.param } },
  { start = false, map = { F = CAPTURES.func, C = CAPTURES.class, A = CAPTURES.param } },
}

-- Text-object, move and swap keys are buffer-local, set when a buffer gets a parser. Global maps would hide Vim's
-- own ]c / [c (diff hunks) and ]a / [a (argument list) in every file. Diff mode keeps ]c and [c in any buffer.
local function attach_textobjects(buf)
  -- expected: the textobjects plugin may not be loaded yet; the attach runs again on the next FileType
  local ok, select = pcall(require, "nvim-treesitter-textobjects.select")
  -- expected: the textobjects plugin may not be loaded yet; the attach runs again on the next FileType
  local ok_m, move = pcall(require, "nvim-treesitter-textobjects.move")
  -- expected: the textobjects plugin may not be loaded yet; the attach runs again on the next FileType
  local ok_s, swap = pcall(require, "nvim-treesitter-textobjects.swap")
  if not (ok and ok_m and ok_s) then
    return
  end
  for key, spec in pairs(SELECT_KEYS) do
    vim.keymap.set({ "x", "o" }, key, function()
      select.select_textobject(spec[1], "textobjects")
    end, { buffer = buf, desc = spec[2] })
  end
  for _, group in ipairs(MOVES) do
    local where = group.start and "start" or "end"
    local to_next = group.start and "goto_next_start" or "goto_next_end"
    local to_prev = group.start and "goto_previous_start" or "goto_previous_end"
    for letter, capture in pairs(group.map) do
      vim.keymap.set({ "n", "x", "o" }, "]" .. letter, function()
        if letter == "c" and vim.wo.diff then
          vim.cmd("normal! ]c")
          return
        end
        move[to_next](capture, "textobjects")
      end, { buffer = buf, desc = ("Next %s %s"):format(capture, where) })
      vim.keymap.set({ "n", "x", "o" }, "[" .. letter, function()
        if letter == "c" and vim.wo.diff then
          vim.cmd("normal! [c")
          return
        end
        move[to_prev](capture, "textobjects")
      end, { buffer = buf, desc = ("Previous %s %s"):format(capture, where) })
    end
  end
  vim.keymap.set("n", "<leader>sa", function()
    swap.swap_next(CAPTURES.param_i)
  end, { buffer = buf, desc = "Swap parameter with next" })
  vim.keymap.set("n", "<leader>sA", function()
    swap.swap_previous(CAPTURES.param_i)
  end, { buffer = buf, desc = "Swap parameter with previous" })
end

return {
  {
    "nvim-treesitter/nvim-treesitter",
    branch = "main",
    -- Upstream says this plugin does not support lazy loading.
    lazy = false,
    priority = 100,
    build = ":TSUpdate",
    opts = { ensure_installed = all_parsers() },

    config = function(_, opts)
      -- expected: reported by the notice in this config function
      local ok, nvts = pcall(require, "nvim-treesitter")
      if not ok then
        send_notice("ts", "nvim-treesitter is not loaded. Run :Lazy sync, then :TSUpdate", vim.log.levels.WARN)
        return
      end
      nvts.setup({ install_dir = vim.fn.stdpath("data") .. "/site" })

      if not ts.cli_available() then
        send_notice(
          "ts",
          "the tree-sitter CLI (0.26.1+) is not on PATH, so parsers cannot be built. Install it with your package manager, not npm.",
          vim.log.levels.WARN
        )
      end

      vim.api.nvim_create_user_command("TSToggle", function(cmd_opts)
        local lang = vim.trim(cmd_opts.args)
        if lang == "" then
          lang = vim.bo.filetype
        end
        if lang == "" then
          send_notice("ts", "no language specified", vim.log.levels.WARN)
          return
        end
        send_notice("ts", ts.toggle(vim.api.nvim_get_current_buf(), lang), vim.log.levels.INFO)
      end, {
        nargs = "?",
        complete = function()
          return nvts.get_available()
        end,
        desc = "Toggle Treesitter highlighting for a parser in the current buffer",
      })
      local group = vim.api.nvim_create_augroup("ConfigTreesitter", { clear = true })
      vim.api.nvim_create_autocmd("FileType", {
        group = group,
        desc = "Start treesitter for the filetype, installing its parser first if needed",
        callback = function(args)
          local lang = vim.treesitter.language.get_lang(args.match) or args.match
          -- Only real files, not plugin panels, ask for a parser.
          if vim.bo[args.buf].buftype == "" and lang ~= "" and not ts.parser_available(lang) then
            vim.schedule(function()
              ts.auto_install(lang)
            end)
          end
          if ts.enable(args.buf) then
            attach_textobjects(args.buf)
          end
        end,
      })

      -- Parsers already installed are skipped, so this is cheap on every start.
      local started, why = ts.install(opts.ensure_installed)
      if not started then
        send_notice("ts", "parsers not installed: " .. why, vim.log.levels.WARN)
      end
      -- After every plugin config has run, so the textobjects module is on the runtime path.
      vim.schedule(function()
        for _, buf in ipairs(vim.api.nvim_list_bufs()) do
          if vim.api.nvim_buf_is_loaded(buf) and ts.enable(buf) then
            attach_textobjects(buf)
          end
        end
      end)

      vim.keymap.set("n", "<C-space>", ts_select.init, { desc = "Treesitter: select node under cursor" })
      vim.keymap.set("x", "<C-space>", ts_select.expand, { desc = "Treesitter: grow selection" })
      vim.keymap.set("x", "<bs>", ts_select.shrink, { desc = "Treesitter: shrink selection" })
    end,
  },

  {
    "nvim-treesitter/nvim-treesitter-textobjects",
    branch = "main",
    lazy = false,
    dependencies = { "nvim-treesitter/nvim-treesitter" },
    config = function()
      -- expected: reported by the notice in this config function
      local ok, tobj = pcall(require, "nvim-treesitter-textobjects")
      if not ok then
        send_notice("ts", "nvim-treesitter-textobjects is not loaded. Run :Lazy sync", vim.log.levels.WARN)
        return
      end
      tobj.setup({ select = { lookahead = true }, move = { set_jumps = true } })
    end,
  },

  {
    "nvim-treesitter/nvim-treesitter-context",
    event = "BufReadPost",
    dependencies = { "nvim-treesitter/nvim-treesitter" },
    opts = {
      enable = true,
      on_attach = function(buf)
        return vim.bo[buf].filetype ~= "fortran"
      end,
      max_lines = 3,
      min_window_height = 0,
      multiline_threshold = 20,
      trim_scope = "outer",
      mode = "topline",
      zindex = 20,
    },
    config = function(_, opts)
      -- expected: the plugin may not be installed
      local ok, ctx = pcall(require, "treesitter-context")
      if ok then
        ctx.setup(opts)
        vim.keymap.set("n", "<leader>uc", ctx.go_to_context, { silent = true, desc = "Go to context start" })
      end
    end,
  },
}
