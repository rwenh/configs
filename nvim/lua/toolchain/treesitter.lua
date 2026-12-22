-- lua/toolchain/treesitter.lua — when a buffer gets treesitter, and the parser install helpers.
--
-- nvim-treesitter (main branch) installs parsers and queries; Neovim does the highlighting. This module is the one
-- place that starts and stops treesitter per buffer, so the rules that turn it off (ts_disable, large files, the
-- per-buffer toggle) live together. Needs Neovim 0.13+ and the tree-sitter CLI (0.26.1+) to compile parsers.

local flags = require("core.flags")

local M = {}

-- Languages whose indentation stays with Neovim's built-in rules. Treesitter indent is experimental upstream.
M.INDENT_OFF = { python = true, yaml = true, vue = true, html = true }

-- Languages already tried by auto-install this session, so a missing parser is requested once.
local attempted = {}

--- Whether a parser for lang loads now (bundled with Neovim or installed).
---@param lang string
---@return boolean
function M.parser_available(lang)
  -- expected: an unknown language raises an error here, which means no parser
  local ok, res = pcall(vim.treesitter.language.add, lang)
  return ok and res == true
end

--- Why buf must not run treesitter for lang, or nil when nothing rules it out.
---@param buf integer
---@param lang string
---@return string|nil reason
function M.disabled_reason(buf, lang)
  local list = flags.get("ts_disable")
  if type(list) == "table" and vim.tbl_contains(list, lang) then
    return "disabled by the ts_disable flag"
  end
  if vim.b[buf].large_file then
    return "large file"
  end
  if vim.b[buf]["ts_disabled_" .. lang] then
    return "toggled off for this buffer"
  end
  return nil
end

--- Start treesitter on buf for its filetype when a parser exists and nothing rules it out.
---@param buf integer
---@return boolean started
function M.enable(buf)
  if not vim.api.nvim_buf_is_valid(buf) then
    return false
  end
  local ft = vim.bo[buf].filetype
  local lang = vim.treesitter.language.get_lang(ft) or ft
  if lang == "" or M.disabled_reason(buf, lang) or not M.parser_available(lang) then
    return false
  end
  -- expected: the start fails when the buffer is gone or the parser is missing; enable then reports false
  local ok = pcall(vim.treesitter.start, buf, lang)
  if ok and not M.INDENT_OFF[lang] then
    vim.bo[buf].indentexpr = "v:lua.require'nvim-treesitter'.indentexpr()"
  end
  return ok
end

--- Stop treesitter highlighting on buf. Folds and indent fall back when their options point elsewhere.
---@param buf integer
function M.disable(buf)
  -- expected: the buffer may have been wiped
  pcall(vim.treesitter.stop, buf)
end

--- Toggle treesitter for lang in buf.
---@param buf integer
---@param lang string
---@return string message to show the user
function M.toggle(buf, lang)
  local key = "ts_disabled_" .. lang
  if vim.b[buf][key] then
    vim.b[buf][key] = false
    local started = M.enable(buf)
    if started then
      return lang .. " highlighting enabled"
    end
    return lang .. " highlighting stays off (no parser, or another rule disables it)"
  end
  vim.b[buf][key] = true
  M.disable(buf)
  return lang .. " highlighting disabled"
end

--- Whether the tree-sitter CLI is on PATH, which parser builds need.
---@return boolean
function M.cli_available()
  return vim.fn.executable("tree-sitter") == 1
end

--- Install parsers in the background. Already-installed ones are skipped by nvim-treesitter.
---@param langs string[]
---@return boolean started
---@return string|nil why  set when nothing was started
function M.install(langs)
  -- expected: the caller reports the missing plugin, so nothing is hidden here
  local ok, nvts = pcall(require, "nvim-treesitter")
  if not ok then
    return false, "nvim-treesitter is not loaded"
  end
  if not M.cli_available() then
    return false, "the tree-sitter CLI (0.26.1+) is not on PATH"
  end
  nvts.install(langs)
  return true
end

--- Request one missing parser the first time a filetype needs it, unless the user turned that off.
---@param lang string
function M.auto_install(lang)
  if attempted[lang] or flags.get("ts_auto_install") == false or not M.cli_available() then
    return
  end
  attempted[lang] = true
  -- expected: the caller reports the missing plugin, so nothing is hidden here
  local ok, nvts = pcall(require, "nvim-treesitter")
  -- Filetypes without a parser upstream (notify, fidget, ...) are skipped rather than reported as errors.
  if not ok or not vim.list_contains(nvts.get_available(), lang) then
    return
  end
  M.install({ lang })
end

return M
