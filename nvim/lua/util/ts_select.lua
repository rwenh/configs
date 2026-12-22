-- lua/util/ts_select.lua — incremental selection by syntax node. nvim-treesitter's own module for this was
-- dropped on the main branch, so this keeps the behaviour: <C-space> selects the node under the cursor, another
-- <C-space> in visual mode grows to the parent, and <bs> steps back down the same chain.

local M = {}

-- Per-buffer chain of selected nodes, innermost first, and the changedtick it was built at. A changed buffer
-- invalidates the chain, because the nodes no longer match the text.
local chains = {}

local function same_range(a, b)
  local a1, a2, a3, a4 = a:range()
  local b1, b2, b3, b4 = b:range()
  return a1 == b1 and a2 == b2 and a3 == b3 and a4 == b4
end

-- Select [sr, sc] up to but not including [er, ec]. Positions are 0-based rows and byte columns, as tree-sitter reports.
local function select_range(sr, sc, er, ec)
  if vim.fn.mode():match("^[vV\22]") then
    vim.cmd("normal! \27")
  end
  vim.api.nvim_win_set_cursor(0, { sr + 1, sc })
  vim.cmd("normal! v")
  if ec == 0 then
    -- The node ends at the start of a line: finish on the last character of the line before it.
    local prev = vim.api.nvim_buf_get_lines(0, er - 1, er, true)[1] or ""
    vim.api.nvim_win_set_cursor(0, { er, math.max(#prev - 1, 0) })
  else
    vim.api.nvim_win_set_cursor(0, { er + 1, ec - 1 })
  end
end

local function select_node(node)
  select_range(node:range())
end

local function fresh_chain(buf)
  local chain = chains[buf]
  if chain and chain.tick == vim.api.nvim_buf_get_changedtick(buf) then
    return chain.nodes
  end
  chains[buf] = nil
  return nil
end

--- Start a selection on the node under the cursor (normal mode).
function M.init()
  local buf = vim.api.nvim_get_current_buf()
  local row, col = unpack(vim.api.nvim_win_get_cursor(0))
  local node = vim.treesitter.get_node({ bufnr = buf, pos = { row - 1, col } })
  if not node then
    return
  end
  chains[buf] = { tick = vim.api.nvim_buf_get_changedtick(buf), nodes = { node } }
  select_node(node)
end

--- Grow the selection to the next ancestor node that covers a larger range (visual mode).
function M.expand()
  local buf = vim.api.nvim_get_current_buf()
  local nodes = fresh_chain(buf)
  if not nodes then
    return M.init()
  end
  local parent = nodes[#nodes]:parent()
  while parent and same_range(parent, nodes[#nodes]) do
    parent = parent:parent()
  end
  if not parent then
    return
  end
  nodes[#nodes + 1] = parent
  select_node(parent)
end

--- Step the selection back to the previous, smaller node (visual mode). Leaves visual mode at the start.
function M.shrink()
  local buf = vim.api.nvim_get_current_buf()
  local nodes = fresh_chain(buf)
  if not nodes or #nodes <= 1 then
    chains[buf] = nil
    if vim.fn.mode():match("^[vV\22]") then
      vim.cmd("normal! \27")
    end
    return
  end
  nodes[#nodes] = nil
  select_node(nodes[#nodes])
end

return M
