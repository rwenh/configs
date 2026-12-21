-- lua/lang/compiled/go.lua — Go language support
--

local send_notice = require("util.notify").send
local shared = require("lang.shared")
local try = require("util.notify").try
local exec = require("util.exec")
local GO_FT = { "go", "gomod" }

local _go_env_checked_root = nil

local function check_go_env()
  local ok_path, path_util = pcall(require, "util.path")
  local root = (ok_path and path_util.find_root()) or vim.fn.getcwd()
  if root == _go_env_checked_root then
    return
  end
  _go_env_checked_root = root

  local has_goimports = vim.fn.executable("goimports") == 1
  local has_gofumpt = vim.fn.executable("gofumpt") == 1
  if has_goimports and has_gofumpt then
    return
  end

  if vim.fn.executable("go") ~= 1 then
    send_notice("go", "`go` not found on PATH — Go tooling checks skipped.\nInstall Go >= 1.21.", vim.log.levels.WARN)
    return
  end

  vim.system({ "go", "env", "GOPATH" }, { text = true }, function(result)
    if result.code ~= 0 or not result.stdout or vim.trim(result.stdout) == "" then
      return
    end

    local gopath = vim.trim(result.stdout)
    local bin_dir = gopath .. "/bin"
    local path = os.getenv("PATH") or ""

    vim.schedule(function()
      if not path:find(bin_dir, 1, true) then
        send_notice(
          "go",
          ""
            .. bin_dir
            .. " is not in $PATH.\n"
            .. "goimports / gofumpt may not be found by formatters.\n"
            .. "Add "
            .. bin_dir
            .. " to PATH in your shell's startup file.",
          vim.log.levels.WARN
        )
        return
      end

      if not has_goimports then
        send_notice(
          "go",
          "goimports not found.\nInstall: go install golang.org/x/tools/cmd/goimports@latest",
          vim.log.levels.WARN
        )
      end
      if not has_gofumpt then
        send_notice("go", "gofumpt not found.\nInstall: go install mvdan.cc/gofumpt@latest", vim.log.levels.WARN)
      end
    end)
  end)
end

do
  local rt = require("toolchain.runner")
  rt.register("go", { run = rt.interpreted("go", "go", "run") })
end

return {
  {
    "ray-x/go.nvim",
    dependencies = "ray-x/guihua.lua",
    ft = GO_FT,
    build = false,
    config = function()
      local ok, err = pcall(function()
        require("go").setup({ lsp_cfg = false })
      end)
      if not ok then
        vim.notify("go.nvim setup failed: " .. tostring(err), vim.log.levels.WARN)
        return
      end
      vim.schedule(check_go_env)

      vim.api.nvim_create_autocmd("DirChanged", {
        group = vim.api.nvim_create_augroup("GoEnvRecheck", { clear = true }),
        callback = function()
          local ft = vim.bo[vim.api.nvim_get_current_buf()].filetype
          if vim.tbl_contains(GO_FT, ft) then
            vim.schedule(check_go_env)
          end
        end,
        desc = "Re-check Go environment on project switch",
      })
    end,
    keys = {
      { "<leader>gor", "<cmd>GoRun<cr>", desc = "Go Run", ft = GO_FT },
      { "<leader>gob", "<cmd>GoBuild<cr>", desc = "Go Build", ft = GO_FT },
      { "<leader>goi", "<cmd>GoImpl<cr>", desc = "Go Impl", ft = GO_FT },
      { "<leader>goa", "<cmd>GoAddTag<cr>", desc = "Go Add Struct Tag", ft = GO_FT },
      { "<leader>goA", "<cmd>GoRmTag<cr>", desc = "Go Remove Struct Tag", ft = GO_FT },
      {
        "<leader>gom",
        function()
          -- :GoMod does not exist; go.nvim ships GoModInit/Tidy/Vendor/Dnld/Graph/Why.
          vim.ui.select({ "Tidy", "Init", "Vendor", "Dnld", "Graph", "Why" }, { prompt = "go mod:" }, function(c)
            if c then
              try("go", vim.cmd, "GoMod" .. c)
            end
          end)
        end,
        desc = "Go Mod (pick subcommand)",
        ft = GO_FT,
      },
      {
        "<leader>got",
        function()
          local root = require("util.path").find_root() or vim.fn.getcwd()
          require("toolchain.task").run({
            cmd = "cd " .. vim.fn.shellescape(root) .. " && go test ./...",
            interactive = false,
          })
        end,
        desc = "Go test all",
        ft = GO_FT,
      },
      { "<leader>gof", "<cmd>GoTestFunc<cr>", desc = "Go test function", ft = GO_FT },
      { "<leader>goc", "<cmd>GoCoverage<cr>", desc = "Go coverage", ft = GO_FT },
      {
        "<leader>gog",
        function()
          require("toolchain.task").run({ cmd = "go generate ./...", interactive = false })
        end,
        desc = "Go Generate",
        ft = GO_FT,
      },
      {
        "<leader>goe",
        function()
          local ok_t = pcall(function()
            require("toolchain.task").run({ cmd = "go env", interactive = false })
          end)
          if not ok_t then
            local _, env_out = exec.capture({ "go", "env" })
            vim.notify(env_out ~= "" and env_out or "go env failed: is Go installed?", vim.log.levels.INFO)
          end
        end,
        desc = "Go Env",
        ft = GO_FT,
      },
      {
        "<leader>gov",
        function()
          require("toolchain.task").run({ cmd = "go vet ./...", interactive = false })
        end,
        desc = "Go Vet",
        ft = GO_FT,
      },
    },
  },
  shared.treesitter({ "go", "gomod", "gowork", "gosum" }),
}
