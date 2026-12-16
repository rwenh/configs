-- lua/lang/scripting/python_helpers.lua — Python interpreter selection, shared by the runner and the debugger.
--
-- Precedence. The first interpreter that exists wins:
--   1. vim.g.debugpy_python            an explicit pin (flags.lua)
--   2. $VIRTUAL_ENV                    the active environment
--   3. ./.venv, ./venv, ./env, ./.env  the project environment (each one that exists, in that order)
--   4. the pyenv version named in .python-version
--   5. python3, python on PATH
-- A real path is listed once. Every system read comes in through the `env` table, so the order is tested
-- without a real machine (tests/run.lua). Nothing here starts a process or returns a relative name.

local M = {}

local VENV_DIRNAMES = { ".venv", "venv", "env", ".env" }

--- Interpreter inside a virtualenv or prefix directory.
---@param dir     string
---@param windows boolean
---@return string
function M.venv_python(dir, windows)
  if windows then
    return dir .. "\\Scripts\\python.exe"
  end
  return dir .. "/bin/python"
end

--- Every existing interpreter for a project, in precedence order.
---@param env table  { pinned, virtualenv, root, pyenv_root, pyenv_version, windows, exepath(name), executable(path), realpath(path) }
---@return { path: string, why: string }[]
function M.candidates(env)
  local out, seen = {}, {}
  local function add(path, why)
    if type(path) ~= "string" or path == "" or not env.executable(path) then
      return
    end
    local real = env.realpath(path) or path
    if seen[real] then
      return
    end
    seen[real] = true
    out[#out + 1] = { path = path, why = why }
  end

  if env.pinned and env.pinned ~= "" then
    add(env.pinned, "vim.g.debugpy_python")
  end
  if env.virtualenv and env.virtualenv ~= "" then
    add(M.venv_python(env.virtualenv, env.windows), "$VIRTUAL_ENV")
  end
  for _, name in ipairs(VENV_DIRNAMES) do
    add(M.venv_python(env.root .. "/" .. name, env.windows), "./" .. name)
  end
  if env.pyenv_root and env.pyenv_root ~= "" and env.pyenv_version and env.pyenv_version ~= "" then
    add(env.pyenv_root .. "/versions/" .. env.pyenv_version .. "/bin/python", "pyenv " .. env.pyenv_version)
  end
  add(env.exepath("python3"), "PATH python3")
  add(env.exepath("python"), "PATH python")
  return out
end

--- The interpreter `run` uses: the first existing candidate. No import probe, so no process is started.
---@param env table
---@return string|nil
function M.runnable(env)
  local first = M.candidates(env)[1]
  return first and first.path or nil
end

--- REPL argv for iron.nvim. A relative name is never returned: every path is absolute or comes from PATH,
--- so a file in the project directory cannot be started as the REPL.
---@param verified string|nil  absolute path of the interpreter whose debugpy was verified, or nil
---@param env      table       { executable(path), exepath(name) }
---@return string[]
function M.repl_command(verified, env)
  local absolute = verified ~= nil and verified:sub(1, 1) == "/"
  if absolute then
    local sibling = verified:match("^(.*)/[^/]*$") .. "/ipython"
    if env.executable(sibling) then
      return { sibling, "--no-autoindent" }
    end
  end
  local ipy = env.exepath("ipython")
  if ipy ~= "" then
    return { ipy, "--no-autoindent" }
  end
  if absolute then
    return { verified }
  end
  local py = env.exepath("python3")
  return { py ~= "" and py or "python3" }
end

return M
