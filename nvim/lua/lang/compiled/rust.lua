-- lua/lang/compiled/rust.lua — Rust language support
--

local send_notice = require("util.notify").send
local flags = require("core.flags")
local function toggle_cargo_features()
  local ok_path, path = pcall(require, "util.path")
  local root = (ok_path and path.find_root()) or vim.fn.getcwd()
  local cargo = root .. "/Cargo.toml"
  if vim.fn.filereadable(cargo) ~= 1 then
    send_notice("rust", "Cargo.toml not found", vim.log.levels.WARN)
    return
  end
  local ok_r, lines = pcall(vim.fn.readfile, cargo)
  if not ok_r then
    return
  end

  local features = {}
  local in_section = false
  for _, line in ipairs(lines) do
    if line:match("^%[features%]") then
      in_section = true
    elseif in_section and line:match("^%[") then
      in_section = false
    elseif in_section then
      local name = line:match("^(%w[%w_%-]*)%s*=")
      if name and name ~= "default" then
        table.insert(features, name)
      end
    end
  end

  if #features == 0 then
    send_notice("rust", "No non-default features found in Cargo.toml", vim.log.levels.INFO)
    return
  end

  local current = flags.get("rustaceanvim_features") or {}
  local enabled = {}
  for _, f in ipairs(current) do
    enabled[f] = true
  end

  local items = vim.tbl_map(function(f)
    return (enabled[f] and "✓ " or "  ") .. f
  end, features)

  vim.ui.select(items, {
    prompt = "Toggle one Cargo feature (✓ = currently enabled) — repeat <leader>rf to toggle more:",
  }, function(choice, idx)
    if not choice or not idx then
      return
    end
    local feat = features[idx]
    if enabled[feat] then
      enabled[feat] = nil
    else
      enabled[feat] = true
    end
    local new_list = {}
    for f, _ in pairs(enabled) do
      table.insert(new_list, f)
    end
    table.sort(new_list)
    flags.set("rustaceanvim_features", #new_list > 0 and new_list or nil)

    -- rustaceanvim re-evaluates `server.settings`
    pcall(vim.cmd, "RustAnalyzer reloadSettings")

    local active_str = #new_list > 0 and table.concat(new_list, ", ") or "(none)"
    send_notice(
      "rust",
      "Active features: " .. active_str .. "\nPress <leader>rf again to toggle another feature.",
      vim.log.levels.INFO
    )
  end)
end

do
  local rt = require("toolchain.runner")
  local pathmod = require("util.path")
  local function rust_run(file)
    local crate = pathmod.find_up({ "Cargo.toml" }, vim.fn.fnamemodify(file, ":h"))
    if crate then
      local cargo, why = rt.first_bin({ "cargo" }, "https://rustup.rs")
      if not cargo then
        return nil, why
      end
      local rel = file:sub(#crate + 2)
      local bin = rel:match("^src/bin/([^/]+)%.rs$")
      local example = rel:match("^examples/([^/]+)%.rs$")
      local target = bin and (" --bin " .. rt.sq(bin)) or (example and (" --example " .. rt.sq(example)) or "")
      return "cd " .. rt.sq(crate) .. " && " .. cargo .. " run" .. target
    end
    local rustc, why = rt.first_bin({ "rustc" }, "https://rustup.rs")
    if not rustc then
      return nil, why
    end
    return rt.compile_and_run(rustc, "", file)
  end
  rt.register("rust", { run = rust_run })
end

return {
  {
    "mrcjkb/rustaceanvim",
    version = "^5",
    lazy = false,
    init = function()
      vim.g.rustaceanvim = {
        server = {
          on_attach = function(client, bufnr)
            if client.server_capabilities.inlayHintProvider then
              -- expected: this Neovim may not have the inlay hint API
              local ok, enabled = pcall(vim.lsp.inlay_hint.is_enabled, { bufnr = bufnr })
              if not (ok and enabled) then
                -- expected: this Neovim may not have the inlay hint API
                pcall(vim.lsp.inlay_hint.enable, true, { bufnr = bufnr })
              end
            end
          end,
          -- Dynamic so <leader>rf can change cargo features without a restart.
          settings = function(project_root, default_settings)
            local settings = require("rustaceanvim.config.server").load_rust_analyzer_settings(
              project_root,
              { default_settings = default_settings }
            )
            local feats = flags.get("rustaceanvim_features")
            if type(feats) == "table" and #feats > 0 then
              local ra = settings["rust-analyzer"]
              ra.cargo = vim.tbl_extend("force", ra.cargo or {}, { features = feats })
            end
            return settings
          end,
          default_settings = {
            ["rust-analyzer"] = {
              -- renamed keys: assist.importMergeBehavior/importPrefix -> imports.*;
              imports = { granularity = { group = "module" }, prefix = "self" },
              cargo = { features = "all" },
              procMacro = { enable = true },
              check = { command = "clippy", extraArgs = { "--no-deps" } },
              checkOnSave = true,
              inlayHints = {
                parameterHints = { enable = true },
                typeHints = { enable = true },
                closingBraceHints = { minLines = 25 },
              },
            },
          },
        },
        -- No `dap.adapter` string: rustaceanvim auto-detects codelldb from Mason.
        tools = { hover_actions = { auto_focus = false } },
      }
    end,

    keys = (function()
      local entries = {
        { "<leader>rh", "RustLsp hover", "Rust Hover Actions" },
        { "<leader>ra", "RustLsp codeAction", "Rust Code Action" },
        { "<leader>rd", "RustLsp debuggables", "Rust Debuggables" },
        { "<leader>rt", "RustLsp testables", "Rust Testables" },
      }
      local keys = {}
      for _, e in ipairs(entries) do
        table.insert(keys, { e[1], "<cmd>" .. e[2] .. "<cr>", desc = e[3], ft = "rust" })
      end
      table.insert(keys, {
        "<leader>rf",
        function()
          toggle_cargo_features()
        end,
        desc = "Rust Toggle one Cargo feature flag (repeat to toggle more)",
        ft = "rust",
      })
      table.insert(keys, {
        "<leader>rx",
        function()
          if vim.fn.executable("cargo-expand") ~= 1 then
            send_notice("rust", "cargo-expand not found.\nInstall: cargo install cargo-expand", vim.log.levels.WARN)
            return
          end
          local word = vim.fn.expand("<cword>")
          -- expected: the plugin may not be installed
          local ok_path, path = pcall(require, "util.path")
          local root = (ok_path and path.find_root()) or vim.fn.getcwd()
          local cmd = "cd " .. vim.fn.shellescape(root) .. " && cargo expand"
          if word and word ~= "" then
            cmd = cmd .. " " .. vim.fn.shellescape(word)
          end
          require("toolchain.task").run({ cmd = cmd, interactive = false })
        end,
        desc = "Rust cargo expand (macro viewer)",
        ft = "rust",
      })
      return keys
    end)(),
  },

  {
    "stevearc/conform.nvim",
    optional = true,
    opts = function(_, opts)
      opts.formatters = opts.formatters or {}
      -- No cache: detection is a few small file reads per format, and a Cargo.toml edit
      -- must take effect without restarting Neovim. (The old per-directory cache never
      -- invalidated, so changing `edition` kept formatting with the previous value.)
      local function detect_edition()
        local dir = vim.fn.expand("%:p:h")
        if dir == "" then
          dir = vim.fn.getcwd()
        end
        local found = "2021"
        for _, cargo in ipairs(vim.fs.find("Cargo.toml", { upward = true, path = dir, limit = math.huge })) do
          -- expected: the file may be missing or unreadable
          local ok, lines = pcall(vim.fn.readfile, cargo)
          if ok then
            local hit
            for _, line in ipairs(lines) do
              hit = line:match('^edition%s*=%s*"(%d+)"')
              if hit then
                break
              end
            end
            if hit then
              found = hit
              break
            end
          end
        end
        return found
      end
      opts.formatters.rustfmt = {
        command = "rustfmt",
        args = function()
          return { "--edition", detect_edition(), "--emit=stdout" }
        end,
        stdin = true,
      }
    end,
  },
}
