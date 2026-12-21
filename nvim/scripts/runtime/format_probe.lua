-- scripts/runtime/format_probe.lua — run conform on one fixture per formatter-backed filetype and check the
-- buffer changed. Nothing is written to disk. A filetype whose formatter is not installed is skipped.

local here = debug.getinfo(1, "S").source:match("^@(.*/)")
local C = dofile(here .. "common.lua")

local cases = {
  { "python", "fixtures/format/sample.py", "black" },
  { "typescript", "fixtures/format/sample.ts", "prettier" },
  { "json", "fixtures/format/sample.json", "prettier" },
  { "markdown", "fixtures/format/sample.md", "prettier" },
  { "lua", "fixtures/format/sample_lua.txt", "stylua", "lua" },
}

local function text(buf)
  return table.concat(vim.api.nvim_buf_get_lines(buf, 0, -1, false), "\n")
end

for _, case in ipairs(cases) do
  local label, fixture, tool, filetype = case[1], case[2], case[3], case[4]
  if vim.fn.executable(tool) ~= 1 then
    C.skip(label .. ": " .. tool .. " is not on PATH")
  else
    vim.cmd("edit " .. vim.fn.fnameescape(here .. fixture))
    local buf = vim.api.nvim_get_current_buf()
    if filetype then
      vim.bo[buf].filetype = filetype
    end
    local before = text(buf)
    local ok, err = pcall(function()
      return require("conform").format({ bufnr = buf, timeout_ms = 8000, lsp_format = "fallback", async = false })
    end)
    if not ok then
      C.fail(label .. ": conform raised an error: " .. tostring(err))
    elseif text(buf) == before then
      C.fail(label .. ": formatter ran but the buffer did not change")
    else
      C.pass(label .. ": formatted with " .. tool)
    end
  end
end

C.finish()
vim.cmd("qa!")
