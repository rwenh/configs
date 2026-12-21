-- scripts/runtime/common.lua — result reporting shared by the headless probes. Each probe ends with
-- `RESULT PASS`, `RESULT FAIL`, or `RESULT SKIP`; scripts/runtime.sh reads that line.

local M = { passes = 0, failures = {}, skips = {}, lines = {} }

local function emit(line)
  table.insert(M.lines, line)
end

function M.pass(msg)
  M.passes = M.passes + 1
  emit("PASS " .. msg)
end

function M.fail(msg)
  table.insert(M.failures, msg)
  emit("FAIL " .. msg)
end

--- Informational line: reported, but it neither passes nor fails a check.
function M.info(msg)
  emit("INFO " .. msg)
end

function M.skip(msg)
  table.insert(M.skips, msg)
  emit("SKIP " .. msg)
end

--- Write the result file named by $PROBE_OUT and return the status.
---@return string
function M.finish()
  local status = "SKIP"
  if #M.failures > 0 then
    status = "FAIL"
  elseif M.passes > 0 then
    status = "PASS"
  end
  emit("RESULT " .. status)
  local out = os.getenv("PROBE_OUT")
  if out then
    vim.fn.writefile(M.lines, out)
  end
  return status
end

return M
