-- lua/lang/web/typescript.lua — TypeScript development (typescript-tools.nvim)
--

local flags = require("core.flags")
local shared = require("lang.shared")

local notify = require("util.notify").for_tag("ts", vim.log.levels.INFO)

-- Files that never belong in a barrel: tests, stories, declaration files.
-- ── tsconfig ──────────────────────────────────────────────────────────────────
---@param file string
---@param depth integer?
---@return table|nil
---@param root string
---@return string|nil
-- ── Barrel generation ─────────────────────────────────────────────────────────

---@param dir string
---@return string[]
local ts = require("lang.web.ts_helpers")
local load_tsconfig, find_tsconfig, barrel_lines = ts.load_tsconfig, ts.find_tsconfig, ts.barrel_lines

local function write_barrel()
  local dir = vim.fn.expand("%:p:h")
  local exports = barrel_lines(dir)
  if #exports == 0 then
    notify("No exportable files found in " .. dir, vim.log.levels.WARN)
    return
  end

  local barrel = dir .. "/index.ts"
  local function do_write()
    -- vim.fn.writefile raises on failure (E482), so it must run under pcall.
    local ok = pcall(vim.fn.writefile, exports, barrel)
    if not ok or vim.fn.filereadable(barrel) ~= 1 then
      notify("Failed to write " .. barrel, vim.log.levels.ERROR)
      return
    end
    notify("Barrel written: " .. barrel)
    vim.cmd("edit " .. vim.fn.fnameescape(barrel))
  end

  if vim.fn.filereadable(barrel) == 1 then
    vim.ui.input({ prompt = "index.ts already exists — overwrite? [y/N]: " }, function(ans)
      if ans == "y" or ans == "Y" then
        do_write()
      else
        notify("Barrel generation cancelled.")
      end
    end)
  else
    do_write()
  end
end

-- ── Paths aliases ─────────────────────────────────────────────────────────────

local function show_paths()
  local root = shared.project_root()
  local tsconfig = find_tsconfig(root)
  if not tsconfig then
    notify("tsconfig.json not found", vim.log.levels.WARN)
    return
  end
  local cfg = load_tsconfig(tsconfig)
  if not cfg then
    notify(
      "Could not parse " .. vim.fn.fnamemodify(tsconfig, ":t") .. " — check for syntax errors.",
      vim.log.levels.WARN
    )
    return
  end
  local paths = cfg.compilerOptions and cfg.compilerOptions.paths
  if not paths or vim.tbl_isempty(paths) then
    notify("No paths aliases defined in " .. vim.fn.fnamemodify(tsconfig, ":t"))
    return
  end

  local names = vim.tbl_keys(paths)
  table.sort(names)
  local out = { "tsconfig paths aliases (" .. vim.fn.fnamemodify(tsconfig, ":t") .. "):" }
  for _, alias in ipairs(names) do
    local targets = paths[alias]
    local first = type(targets) == "table" and targets[1] or tostring(targets)
    table.insert(out, string.format("  %-30s → %s", alias, first))
  end
  notify(table.concat(out, "\n"))
end

local function jump_tsconfig()
  local f = find_tsconfig(shared.project_root())
  if f then
    vim.cmd("edit " .. vim.fn.fnameescape(f))
  else
    notify("No tsconfig.json found in project root", vim.log.levels.WARN)
  end
end

do
  local rt = require("toolchain.runner")
  rt.register(
    "typescript",
    { ext = "ts", run = shared.js_run("typescript"), selection = shared.js_selection("typescript") }
  )
  rt.register(
    "typescriptreact",
    { ext = "tsx", run = shared.js_run("typescriptreact"), selection = shared.js_selection("typescriptreact") }
  )
end

return {
  {
    "pmizio/typescript-tools.nvim",
    ft = shared.JS_TS_FT,
    dependencies = { "nvim-lua/plenary.nvim", "neovim/nvim-lspconfig" },
    opts = {
      settings = {
        tsserver_file_preferences = {
          importModuleSpecifierPreference = flags.get("ts_import_preference"),
          includeInlayParameterNameHints = "literals",
          includeInlayVariableTypeHints = false,
          includeInlayFunctionLikeReturnTypeHints = true,
        },
      },
    },
    config = function(_, opts)
      -- Without tsserver.js the plugin fails on every attach, so leave it unconfigured and say why.
      if not require("toolchain.detect").tsserver_path(shared.project_root()) then
        notify(
          "typescript-tools is off: no tsserver.js found. Install TypeScript 5 (npm i -g typescript@5), "
            .. "or add typescript as a project devDependency. TypeScript 7 does not ship tsserver.js.",
          vim.log.levels.WARN
        )
        return
      end
      local ok, err = pcall(function()
        require("typescript-tools").setup(opts)
      end)
      if not ok then
        notify("typescript-tools setup failed: " .. tostring(err), vim.log.levels.WARN)
      end
    end,
    keys = {
      {
        "<leader>tso",
        "<cmd>TSToolsOrganizeImports<cr>",
        desc = "TS Organize Imports",
        ft = shared.JS_TS_FT,
      },
      {
        "<leader>tsi",
        "<cmd>TSToolsAddMissingImports<cr>",
        desc = "TS Add Missing Imports",
        ft = shared.JS_TS_FT,
      },
      {
        "<leader>tsr",
        "<cmd>TSToolsRemoveUnusedImports<cr>",
        desc = "TS Remove Unused Imports",
        ft = shared.JS_TS_FT,
      },
      {
        "<leader>tsf",
        "<cmd>TSToolsFixAll<cr>",
        desc = "TS Fix All Auto-fixable",
        ft = shared.JS_TS_FT,
      },
      {
        "<leader>tsd",
        "<cmd>TSToolsGoToSourceDefinition<cr>",
        desc = "TS Go To Source Def",
        ft = shared.JS_TS_FT,
      },
      { "<leader>tsc", jump_tsconfig, desc = "TS Jump to tsconfig.json", ft = shared.JS_TS_FT },
      { "<leader>tsb", write_barrel, desc = "TS Generate barrel (index.ts)", ft = shared.JS_TS_FT },
      { "<leader>tsp", show_paths, desc = "TS Show tsconfig paths aliases", ft = shared.JS_TS_FT },
    },
  },

  shared.treesitter({ "typescript", "tsx" }),
}
