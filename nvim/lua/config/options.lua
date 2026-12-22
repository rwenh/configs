-- lua/config/options.lua — Neovim options (Neovim 0.13+)
--

local flags = require("core.flags")
local opt = vim.opt

-- ═══════════════════════════════════════════════════════════════════════════
-- GENERAL
-- ═══════════════════════════════════════════════════════════════════════════

opt.number = true
opt.relativenumber = true
opt.signcolumn = "yes:1"
opt.wrap = true
opt.linebreak = true
opt.breakindent = true
opt.showbreak = "↳ "
opt.breakindentopt = "shift:2,min:40"
opt.mouse = "a"

opt.clipboard = "unnamedplus"

opt.undofile = true
opt.swapfile = false
opt.backup = false
opt.confirm = true

-- ═══════════════════════════════════════════════════════════════════════════
-- SEARCH
-- ═══════════════════════════════════════════════════════════════════════════

opt.ignorecase = true
opt.smartcase = true
opt.hlsearch = true
opt.incsearch = true

-- ═══════════════════════════════════════════════════════════════════════════
-- INDENTATION
-- ═══════════════════════════════════════════════════════════════════════════

opt.expandtab = true
opt.shiftwidth = 2
opt.softtabstop = 2
opt.tabstop = 2
opt.autoindent = true

-- ═══════════════════════════════════════════════════════════════════════════
-- DISPLAY
-- ═══════════════════════════════════════════════════════════════════════════

opt.termguicolors = true
opt.laststatus = 3
opt.cmdheight = 1
opt.scrolloff = 10
opt.sidescrolloff = 10
opt.splitbelow = true
opt.splitright = true
opt.cursorline = true
opt.showmode = false

opt.shortmess:append("sIc")

-- ═══════════════════════════════════════════════════════════════════════════
-- COMPLETION
-- ═══════════════════════════════════════════════════════════════════════════

opt.completeopt = { "menu", "menuone", "noselect" }
opt.pumheight = 15

-- ═══════════════════════════════════════════════════════════════════════════
-- FOLDING (nvim-ufo + treesitter)
-- ═══════════════════════════════════════════════════════════════════════════

opt.foldcolumn = "1"
opt.foldlevel = 99
opt.foldlevelstart = 99
opt.foldenable = true

if flags.get("disable_treesitter_folds") then
  opt.foldmethod = "indent"
else
  opt.foldmethod = "expr"
  opt.foldexpr = "v:lua.vim.treesitter.foldexpr()"
end

-- ═══════════════════════════════════════════════════════════════════════════
-- WINDOW
-- ═══════════════════════════════════════════════════════════════════════════

opt.winwidth = 30
opt.winminwidth = 10

-- ═══════════════════════════════════════════════════════════════════════════
-- PERFORMANCE
-- ═══════════════════════════════════════════════════════════════════════════

opt.updatetime = 200
opt.timeoutlen = 500
opt.ttimeoutlen = 50

-- ═══════════════════════════════════════════════════════════════════════════
-- SPELLING
-- ═══════════════════════════════════════════════════════════════════════════

opt.spelllang = "en_us"

if type(flags.get("spell_wordlist")) == "string" and flags.get("spell_wordlist") ~= "" then
  local expanded = vim.fn.expand(flags.get("spell_wordlist"))
  opt.spellfile = { expanded, vim.fn.stdpath("config") .. "/spell/en.utf-8.add" }
end

-- ═══════════════════════════════════════════════════════════════════════════
-- SESSION
-- ═══════════════════════════════════════════════════════════════════════════

opt.sessionoptions = table.concat({
  "buffers",
  "curdir",
  "folds",
  "tabpages",
  "winsize",
  "winpos",
  "localoptions",
}, ",")

-- ═══════════════════════════════════════════════════════════════════════════
-- GLOBAL FLAGS (escape hatches)
-- ═══════════════════════════════════════════════════════════════════════════

-- Respect values set in init.lua BEFORE bootstrap (documented escape hatches).

-- ═══════════════════════════════════════════════════════════════════════════
-- PER-FILETYPE OPTION OVERRIDES
-- ═══════════════════════════════════════════════════════════════════════════
--

local BUFFER_LOCAL_OPTS = {
  shiftwidth = true,
  tabstop = true,
  softtabstop = true,
  expandtab = true,
  autoindent = true,
  cindent = true,
  textwidth = true,
  commentstring = true,
  fileformat = true,
  fileencoding = true,
}

-- Known window-local option names (non-exhaustive).
local WINDOW_LOCAL_OPTS = {
  wrap = true,
  spell = true,
  number = true,
  relativenumber = true,
  cursorline = true,
  signcolumn = true,
  colorcolumn = true,
  foldcolumn = true,
  conceallevel = true,
  concealcursor = true,
  list = true,
  linebreak = true,
}

local function apply_ft_opt(buf, key, val)
  if BUFFER_LOCAL_OPTS[key] then
    -- expected: the option may not apply to this buffer
    pcall(function()
      vim.bo[buf][key] = val
    end)
  elseif WINDOW_LOCAL_OPTS[key] then
    -- Apply to every window that is currently showing this buffer so the
    -- option takes effect regardless of which window has focus.
    local wins = vim.fn.win_findbuf(buf)
    if #wins == 0 then
      -- Buffer not yet displayed; fall back to current window (first open).
      -- expected: the option may not apply to this window
      pcall(function()
        vim.wo[key] = val
      end)
    else
      for _, win in ipairs(wins) do
        -- expected: the window may have closed
        pcall(vim.api.nvim_set_option_value, key, val, { win = win, scope = "local" })
      end
    end
  else
    -- Unknown scope: try buffer first, fall back to current window.
    -- expected: the option may not apply to this buffer
    local ok = pcall(function()
      vim.bo[buf][key] = val
    end)
    if not ok then
      -- expected: the option may not apply to this window
      pcall(function()
        vim.wo[key] = val
      end)
    end
  end
end

local BUILTIN_FT_OPTS = {
  html = { shiftwidth = 2, tabstop = 2 },
  css = { shiftwidth = 2, tabstop = 2 },
  javascript = { shiftwidth = 2, tabstop = 2 },
  typescript = { shiftwidth = 2, tabstop = 2 },
  json = { shiftwidth = 2, tabstop = 2 },
  yaml = { shiftwidth = 2, tabstop = 2 },
  javascriptreact = { shiftwidth = 2, tabstop = 2 },
  typescriptreact = { shiftwidth = 2, tabstop = 2 },
  go = { shiftwidth = 4, tabstop = 4, expandtab = false },
  markdown = { wrap = true, spell = true },
}

local ft_opts = vim.tbl_deep_extend("force", BUILTIN_FT_OPTS, flags.get("filetype_options") or {})

vim.api.nvim_create_autocmd("FileType", {
  group = vim.api.nvim_create_augroup("FiletypeOptions", { clear = true }),
  callback = function(e)
    local overrides = ft_opts[vim.bo[e.buf].filetype]
    if not overrides then
      return
    end
    for key, val in pairs(overrides) do
      apply_ft_opt(e.buf, key, val)
    end
  end,
  desc = "Apply per-filetype option overrides (scope-aware)",
})

-- ═══════════════════════════════════════════════════════════════════════════
-- DISABLE BUILT-IN PLUGINS
-- ═══════════════════════════════════════════════════════════════════════════

-- matchit is replaced by vim-matchup (lua/plugins/advanced.lua), which provides % and g% and bracket matching.
local disabled_builtins = {
  "gzip",
  "zip",
  "zipPlugin",
  "tar",
  "tarPlugin",
  "getscript",
  "getscriptPlugin",
  "vimball",
  "vimballPlugin",
  "2html_plugin",
  "netrw",
  "netrwPlugin",
  "netrwSettings",
  "netrwFileHandlers",
  "matchit",
}

for _, plugin in ipairs(disabled_builtins) do
  vim.g["loaded_" .. plugin] = 1
end
