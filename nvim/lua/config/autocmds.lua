-- lua/config/autocmds.lua — autocommands
--

local send_notice = require("util.notify").send
local au = vim.api.nvim_create_autocmd
local flags = require("core.flags")
local limits = require("util.limits")
local try = require("util.notify").try
local ag = vim.api.nvim_create_augroup

local function is_real_buf(buf)
  -- expected: the buffer may have been wiped
  local ok, bt = pcall(function()
    return vim.bo[buf].buftype
  end)
  return ok and bt == ""
end

local EPHEMERAL_FT = {
  "help",
  "man",
  "qf",
  "lspinfo",
  "checkhealth",
  "notify",
  "startuptime",
  "OverseerList",
}

-- ── Highlight on yank ─────────────────────────────────────────────────────────
au("TextYankPost", {
  group = ag("HighlightYank", { clear = true }),
  callback = function()
    -- expected: the buffer may have been wiped
    pcall(vim.hl.on_yank, { timeout = 200 })
  end,
})

-- ── Restore cursor position ───────────────────────────────────────────────────
au("BufReadPost", {
  group = ag("RestoreCursor", { clear = true }),
  callback = function(e)
    if not is_real_buf(e.buf) then
      return
    end
    -- expected: the buffer may have been wiped
    local ok, mark = pcall(vim.api.nvim_buf_get_mark, e.buf, '"')
    if not ok or not mark then
      return
    end
    local lcount = vim.api.nvim_buf_line_count(e.buf)
    if mark[1] and mark[1] > 0 and mark[1] <= lcount then
      local wins = vim.fn.win_findbuf(e.buf)
      if #wins > 0 then
        -- expected: the window may have closed
        pcall(vim.api.nvim_win_set_cursor, wins[1], mark)
      end
    end
  end,
})

-- ── Resize splits (phase 2 fix #2: no tab flicker) ───────────────────────────
au("VimResized", {
  group = ag("ResizeSplits", { clear = true }),
  callback = function()
    local current_tab = vim.api.nvim_get_current_tabpage()
    for _, tabpage in ipairs(vim.api.nvim_list_tabpages()) do
      local wins = vim.api.nvim_tabpage_list_wins(tabpage)
      if #wins > 1 then
        -- expected: the window may have closed
        pcall(vim.api.nvim_win_call, wins[1], function()
          vim.cmd("wincmd =")
        end)
      end
    end
    -- expected: the tab may have closed
    pcall(vim.api.nvim_set_current_tabpage, current_tab)
  end,
})

-- ── Close ephemeral windows with 'q' ─────────────────────────────────────────
au("FileType", {
  group = ag("CloseWithQ", { clear = true }),
  pattern = EPHEMERAL_FT,
  callback = function(e)
    -- expected: the buffer may have been wiped
    pcall(function()
      vim.bo[e.buf].buflisted = false
      vim.keymap.set("n", "q", "<cmd>close<cr>", { buffer = e.buf, silent = true })
    end)
  end,
})

-- ── Trim trailing whitespace ──────────────────────────────────────────────────
local TRIM_SKIP_FT = {
  markdown = true,
  markdown_inline = true,
  diff = true,
  rst = true,
  asciidoc = true,
  mail = true,
  patch = true,
  gitsendemail = true,
}

au("BufWritePre", {
  group = ag("TrimWhitespace", { clear = true }),
  callback = function(e)
    if flags.get("disable_trim_whitespace") or vim.b[e.buf].disable_trim_whitespace then
      return
    end
    if not is_real_buf(e.buf) then
      return
    end
    if vim.bo[e.buf].binary or not vim.bo[e.buf].modifiable then
      return
    end
    if vim.b[e.buf] and vim.b[e.buf].large_file then
      return
    end
    if TRIM_SKIP_FT[vim.bo[e.buf].filetype] then
      return
    end

    local last = vim.api.nvim_buf_line_count(e.buf)
    if vim.api.nvim_buf_get_offset(e.buf, last) > limits.large_file_bytes() then
      return
    end

    -- expected: the buffer may have been wiped
    pcall(vim.api.nvim_buf_call, e.buf, function()
      if vim.fn.search([[\s\+$]], "nw") == 0 then
        return
      end
      local view = vim.fn.winsaveview()
      vim.cmd([[silent! keepjumps keeppatterns %s/\s\+$//e]])
      vim.fn.winrestview(view)
    end)
  end,
})

-- ── Check for external file changes (phase 3 fix #22) ────────────────────────
--
au({ "FocusGained", "TermClose", "TermLeave" }, {
  group = ag("Checktime", { clear = true }),
  callback = function(e)
    local buf = e.buf or vim.api.nvim_get_current_buf()
    local ok, bt = pcall(function()
      return vim.bo[buf].buftype
    end)
    if not ok or bt ~= "" then
      return
    end

    if vim.bo[buf].modified then
      send_notice(
        "autocmds",
        "Skipped automatic checktime — buffer has unsaved changes.\n"
          .. "Run :checktime manually when you are ready to reload.",
        vim.log.levels.DEBUG
      )
      return
    end

    -- expected: the buffer may have been wiped
    pcall(vim.cmd, "checktime")
  end,
})

-- ── Terminal UI cleanup ───────────────────────────────────────────────────────
au("TermOpen", {
  group = ag("Terminal", { clear = true }),
  callback = function()
    -- expected: the window may have closed
    pcall(function()
      vim.opt_local.number = false
      vim.opt_local.relativenumber = false
      vim.opt_local.signcolumn = "no"
    end)
  end,
})

-- ── Auto CD to project root ───────────────────────────────────────────────────
au("BufEnter", {
  group = ag("AutoCdRoot", { clear = true }),
  callback = function(e)
    if not flags.get("auto_cd_root") then
      return
    end
    if not is_real_buf(e.buf) then
      return
    end
    local name = vim.api.nvim_buf_get_name(e.buf)
    if name == "" then
      return
    end
    -- expected: the plugin may not be installed
    local ok, path_util = pcall(require, "util.path")
    if not ok then
      return
    end
    local buf_dir = vim.fn.fnamemodify(name, ":h")
    local root = path_util.find_root(buf_dir)
    if root and root ~= vim.fn.getcwd() then
      -- expected: the directory may have been removed
      pcall(vim.cmd.lcd, root)
    end
  end,
})

-- ── Filetype detection for COBOL and VHDL ────────────────────────────────────
try("filetype", function()
  vim.filetype.add({
    extension = {
      cob = "cobol",
      cbl = "cobol",
      cpy = "cobol",
      CBL = "cobol",
      COB = "cobol",
      vhd = "vhdl",
      vhdl = "vhdl",
      vho = "vhdl",
    },
  })
end)

-- ── Large file optimisation ───────────────────────────────────────────────────
--
local large_file_group = ag("LargeFile", { clear = true })

local function set_win_local_for_buf(buf, key, val)
  local wins = vim.fn.win_findbuf(buf)
  for _, win in ipairs(wins) do
    -- expected: the window may have closed
    pcall(vim.api.nvim_set_option_value, key, val, { win = win, scope = "local" })
  end
end

local function apply_large_file_state(buf)
  -- expected: the buffer may have been wiped
  pcall(function()
    set_win_local_for_buf(buf, "foldmethod", "manual")
    set_win_local_for_buf(buf, "spell", false)
    set_win_local_for_buf(buf, "cursorline", false)
    vim.api.nvim_set_option_value("swapfile", false, { buf = buf })
    vim.api.nvim_set_option_value("syntax", "off", { buf = buf })
  end)
  -- expected: the buffer may have been wiped
  pcall(vim.treesitter.stop, buf)
end

local function lift_large_file_state(buf)
  -- expected: the buffer may have been wiped
  pcall(function()
    if flags.get("disable_treesitter_folds") then
      set_win_local_for_buf(buf, "foldmethod", "indent")
    else
      set_win_local_for_buf(buf, "foldmethod", "expr")
      set_win_local_for_buf(buf, "foldexpr", "v:lua.vim.treesitter.foldexpr()")
    end
    set_win_local_for_buf(buf, "spell", (vim.bo[buf].filetype == "markdown"))
    set_win_local_for_buf(buf, "cursorline", true)
    vim.api.nvim_set_option_value("swapfile", false, { buf = buf })
    vim.api.nvim_set_option_value("syntax", "on", { buf = buf })
  end)
  pcall(function()
    vim.b[buf]._ts_size_checked = nil
    vim.b[buf]._ts_large = nil
  end)
  pcall(vim.treesitter.start, buf)
end

au("BufReadPre", {
  group = large_file_group,
  callback = function(e)
    local ok, stat = pcall(vim.uv.fs_stat, vim.api.nvim_buf_get_name(e.buf))
    if ok and stat and stat.size > limits.large_file_bytes() then
      vim.b[e.buf].large_file = true
      apply_large_file_state(e.buf)
      vim.schedule(function()
        vim.notify(
          "Large file (over " .. limits.large_file_label() .. ") — some features disabled",
          vim.log.levels.WARN
        )
      end)
    end
  end,
})
au("BufReadPost", {
  group = large_file_group,
  callback = function(e)
    if vim.b[e.buf] and vim.b[e.buf].large_file then
      -- expected: the buffer may have been wiped
      pcall(vim.treesitter.stop, e.buf)
    end
  end,
})
au("BufWinEnter", {
  group = large_file_group,
  callback = function(e)
    if vim.b[e.buf] and vim.b[e.buf].large_file then
      -- expected: the buffer may have been wiped
      pcall(function()
        vim.opt_local.foldmethod = "manual"
      end)
    end
  end,
})
au("BufWritePost", {
  group = large_file_group,
  callback = function(e)
    local name = vim.api.nvim_buf_get_name(e.buf)
    if name == "" then
      return
    end
    local ok, stat = pcall(vim.uv.fs_stat, name)
    if not ok or not stat then
      return
    end

    local is_large = stat.size > limits.large_file_bytes()
    local was_large = (vim.b[e.buf] and vim.b[e.buf].large_file) or false
    if is_large == was_large then
      return
    end

    if is_large then
      vim.b[e.buf].large_file = true
      apply_large_file_state(e.buf)
      vim.schedule(function()
        vim.notify(
          "Large file (over " .. limits.large_file_label() .. ") — some features disabled",
          vim.log.levels.WARN
        )
      end)
    else
      vim.b[e.buf].large_file = nil
      lift_large_file_state(e.buf)
      vim.schedule(function()
        vim.notify(
          "File back under " .. limits.large_file_label() .. " — large-file protections lifted",
          vim.log.levels.INFO
        )
      end)
    end
  end,
  desc = "Re-evaluate the large-file flag on save in both directions",
})
