-- lua/util/exec.lua — run an external program from an argv list, never through a shell.
-- Use this instead of vim.fn.system with a command string: no argument is ever parsed by /bin/sh.

local M = {}

local DEFAULT_TIMEOUT_MS = 3000

--- Run `argv` and return its trimmed standard output.
---@param argv string[]              program and arguments, e.g. { "node", "--version" }
---@param opts? { timeout?: integer } milliseconds; defaults to 3000
---@return boolean ok                true only when the program ran and exited with 0
---@return string  stdout            trimmed output; "" on failure
---@return integer code              exit code, or -1 when the program could not start
function M.capture(argv, opts)
  local timeout = (opts and opts.timeout) or DEFAULT_TIMEOUT_MS
  -- expected: a program missing from PATH makes vim.system raise, which is reported as a failed run
  local ok_run, res = pcall(function()
    return vim.system(argv, { text = true, timeout = timeout }):wait(timeout + 500)
  end)
  if not ok_run then
    return false, "", -1
  end
  return res.code == 0, vim.trim(res.stdout or ""), res.code
end

return M

