-- scripts/runtime/lsp_probe.lua — attach each language server to its fixture, then check go-to-definition
-- and diagnostics. A probe whose server is not installed is skipped, not failed.

local here = debug.getinfo(1, "S").source:match("^@(.*/)")
local C = dofile(here .. "common.lua")

local function probe(label, fixture, tool, def_line, def_col, want_line, want_diagnostics)
  if vim.fn.executable(tool) ~= 1 then
    return C.skip(label .. ": " .. tool .. " is not on PATH")
  end
  -- typescript-tools needs tsserver.js, which TypeScript 7 does not ship. The config then leaves it off on purpose.
  if tool == "tsc" and not require("toolchain.detect").tsserver_path(here) then
    return C.skip(label .. ": no tsserver.js (typescript-tools needs TypeScript 5)")
  end
  vim.cmd("edit " .. vim.fn.fnameescape(here .. fixture))
  local buf = vim.api.nvim_get_current_buf()
  local attached = vim.wait(25000, function()
    return #vim.lsp.get_clients({ bufnr = buf }) > 0
  end, 100)
  if not attached then
    return C.fail(label .. ": no language server attached")
  end

  -- Poll until the server answers, with a deadline. A fixed sleep was too short for a cold index on a fresh Neovim.
  vim.api.nvim_win_set_cursor(0, { def_line, def_col })
  local got
  local deadline = vim.uv.now() + 30000
  repeat
    local params = vim.lsp.util.make_position_params(0, "utf-16")
    local res = vim.lsp.buf_request_sync(buf, "textDocument/definition", params, 5000) or {}
    got = nil
    for _, r in pairs(res) do
      if r.result and not vim.tbl_isempty(r.result) then
        local loc = vim.islist(r.result) and r.result[1] or r.result
        got = (loc.range or loc.targetSelectionRange).start.line + 1
      end
    end
    if got then
      break
    end
    vim.wait(500, function()
      return false
    end, 50)
  until vim.uv.now() > deadline

  if got == want_line then
    C.pass(("%s: go-to-definition resolves to line %d"):format(label, got))
  else
    C.fail(("%s: go-to-definition gave line %s, expected %d"):format(label, tostring(got), want_line))
  end

  if want_diagnostics then
    vim.wait(30000, function()
      return #vim.diagnostic.get(buf) > 0
    end, 200)
    local n = #vim.diagnostic.get(buf)
    if n > 0 then
      C.pass(("%s: %d diagnostic(s) reported"):format(label, n))
    else
      C.fail(label .. ": expected a diagnostic, got none")
    end
  end
end

probe("python", "fixtures/python/main.py", "basedpyright-langserver", 6, 6, 1, true)
probe("typescript", "fixtures/typescript/index.ts", "tsc", 4, 14, 1, false)

C.finish()
vim.cmd("qa!")
