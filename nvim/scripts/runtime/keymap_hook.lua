-- luacheck: globals KM
-- scripts/runtime/keymap_hook.lua — loaded with --cmd, before the config, to record every keymap that is
-- set through vim.keymap.set or the nvim_*_keymap API, together with where it was set from.

_G.KM = { recs = {} }

local function origin()
  local ext
  for lvl = 2, 60 do
    local info = debug.getinfo(lvl, "Sl")
    if not info then
      break
    end
    local p = (info.source or ""):match("^@(.*)$")
    if p and not p:find("keymap_hook", 1, true) and not p:find("buf_keymap", 1, true) then
      if p:find("/nvim/lua/", 1, true) then
        return (p:gsub("^.*/nvim/", "")) .. ":" .. info.currentline
      end
      if not ext then
        local short = p:gsub("^.*/lazy/", "lazy/"):gsub("^.*/runtime/", "runtime/")
        ext = short .. ":" .. info.currentline
      end
    end
  end
  return ext or "other"
end

local function record(mode, lhs, buf)
  local scope = "global"
  if type(buf) == "number" and buf > 0 then
    scope = "ft:" .. vim.bo[buf].filetype
  end
  local at = origin()
  for _, m in ipairs(type(mode) == "table" and mode or { mode }) do
    table.insert(KM.recs, { scope = scope, mode = m, lhs = lhs, at = at })
  end
end

local in_set = false

local orig_set = vim.keymap.set
vim.keymap.set = function(mode, lhs, rhs, opts)
  record(mode, lhs, opts and opts.buffer)
  in_set = true
  local ok, res = pcall(orig_set, mode, lhs, rhs, opts)
  in_set = false
  if not ok then
    error(res, 0)
  end
  return res
end

local orig_api = vim.api.nvim_set_keymap
vim.api.nvim_set_keymap = function(mode, lhs, rhs, opts)
  if not in_set then
    record(mode, lhs, nil)
  end
  return orig_api(mode, lhs, rhs, opts)
end

local orig_buf = vim.api.nvim_buf_set_keymap
vim.api.nvim_buf_set_keymap = function(buf, mode, lhs, rhs, opts)
  if not in_set then
    record(mode, lhs, buf)
  end
  return orig_buf(buf, mode, lhs, rhs, opts)
end
