-- lua/lang/web/ts_helpers.lua — pure TypeScript helpers: tsconfig lookup with `extends`, and barrel
-- export lists. No Neovim UI here, so the unit tests can exercise them directly.

local jsonc = require("util.jsonc")

local M = {}

local TSCONFIG_CANDIDATES = { "tsconfig.json", "tsconfig.base.json", "tsconfig.app.json", "tsconfig.node.json" }

-- Files that never belong in a barrel: tests, stories, declaration files.
local BARREL_EXCLUDE = { "%.test%.[tj]sx?$", "%.spec%.[tj]sx?$", "%.stories%.[tj]sx?$", "%.d%.ts$" }

---@param file string
---@param depth integer?
---@return table|nil
function M.load_tsconfig(file, depth)
  depth = depth or 0
  local cfg = jsonc.read(file)
  if not cfg then
    return nil
  end
  local has_paths = cfg.compilerOptions and cfg.compilerOptions.paths
  if type(cfg.extends) == "string" and cfg.extends:sub(1, 1) == "." and depth < 5 and not has_paths then
    local base = vim.fs.normalize(vim.fn.fnamemodify(file, ":h") .. "/" .. cfg.extends)
    if not base:match("%.json$") then
      base = base .. ".json"
    end
    local parent = M.load_tsconfig(base, depth + 1)
    if parent then
      cfg.compilerOptions = vim.tbl_deep_extend("keep", cfg.compilerOptions or {}, parent.compilerOptions or {})
    end
  end
  return cfg
end

---@param root string
---@return string|nil
function M.find_tsconfig(root)
  for _, name in ipairs(TSCONFIG_CANDIDATES) do
    local f = root .. "/" .. name
    if vim.fn.filereadable(f) == 1 then
      return f
    end
  end
  return nil
end

---@param dir string
---@return string[]
function M.barrel_lines(dir)
  local files = vim.fn.globpath(dir, "*.ts", false, true)
  vim.list_extend(files, vim.fn.globpath(dir, "*.tsx", false, true))

  local stems, seen = {}, {}
  for _, f in ipairs(files) do
    local base = vim.fn.fnamemodify(f, ":t")
    local stem = vim.fn.fnamemodify(f, ":t:r")
    local excluded = base == "index.ts" or base == "index.tsx"
    for _, pat in ipairs(BARREL_EXCLUDE) do
      if f:match(pat) then
        excluded = true
      end
    end
    -- foo.ts and foo.tsx would produce the same export twice.
    if not excluded and not seen[stem] then
      seen[stem] = true
      table.insert(stems, stem)
    end
  end
  table.sort(stems)

  local lines = {}
  for i, stem in ipairs(stems) do
    lines[i] = 'export * from "./' .. stem .. '";'
  end
  return lines
end

return M
