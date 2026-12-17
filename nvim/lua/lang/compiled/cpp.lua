-- lua/lang/compiled/cpp.lua — C++ / CMake development
--

local send_notice = require("util.notify").send
local flags = require("core.flags")
local shared = require("lang.shared")
local try = require("util.notify").try
local CMAKE_FT = { "cpp", "cmake" }

-- ── compile_commands.json auto-symlink ─────────────────────────────────────

vim.api.nvim_create_autocmd("FileType", {
  pattern = "cpp",
  once = true,
  group = vim.api.nvim_create_augroup("CppCompileCommands", { clear = true }),
  callback = function()
    vim.schedule(function()
      shared.symlink_compile_commands("cpp")
    end)
  end,
  desc = "Auto-symlink compile_commands.json from build dir to project root",
})

-- ── clangd: switch between header and implementation ───────────────────────
-- File scope, NOT a spec `init`: lazy keeps one `init` per plugin, so an
-- nvim-lspconfig init here was overwritten by other lang specs (silently dead).
--   <leader>ch — ClangdSwitchSourceHeader
vim.api.nvim_create_autocmd("LspAttach", {
  group = vim.api.nvim_create_augroup("ClangdSwitchHeader", { clear = true }),
  callback = function(e)
    local client = vim.lsp.get_client_by_id(e.data.client_id)
    if not client or client.name ~= "clangd" then
      return
    end
    if not vim.tbl_contains({ "c", "cpp" }, vim.bo[e.buf].filetype) then
      return
    end
    vim.keymap.set("n", "<leader>ch", "<cmd>ClangdSwitchSourceHeader<cr>", {
      buffer = e.buf,
      silent = true,
      desc = "C/C++ Switch header ↔ source (clangd)",
    })
  end,
  desc = "Register clangd switch-header keymap on attach",
})

-- ── cmake-tools ────────────────────────────────────────────────────────────

do
  local rt = require("toolchain.runner")
  rt.register("cpp", { run = rt.native("g++", "g++ / gcc-c++", "cpp_build_flags") })
end

require("util.buf_keymap").keys("cpp", {
  {
    -- Same path as <leader>'r (util.runner), which owns cpp_build_flags and the g++ check.
    "<leader>ccx",
    function()
      require("toolchain.runner").run_file()
    end,
    desc = "C++ Compile & Run single file (g++, no CMake)",
    ft = "cpp",
  },
}, "keys_lang_cpp")

return {
  {
    "Civitasv/cmake-tools.nvim",
    ft = CMAKE_FT,
    dependencies = "nvim-lua/plenary.nvim",
    opts = {
      cmake_command = "cmake",
      cmake_build_directory = flags.get("cmake_build_dir"),
      cmake_generate_options = { "-DCMAKE_EXPORT_COMPILE_COMMANDS=1" },
    },
    config = function(_, opts)
      local ok, err = pcall(function()
        require("cmake-tools").setup(opts)
      end)
      if not ok then
        send_notice(
          "cpp",
          "cmake-tools setup failed: " .. tostring(err) .. "\nRun :Lazy update cmake-tools.nvim",
          vim.log.levels.WARN
        )
      end
    end,
    keys = (function()
      local entries = {
        { "<leader>ccg", "CMakeGenerate", "CMake Generate" },
        { "<leader>ccb", "CMakeBuild", "CMake Build" },
        { "<leader>ccr", "CMakeRun", "CMake Run" },
        { "<leader>cct", "CMakeRunTest", "CMake Test" },
        { "<leader>ccc", "CMakeClean", "CMake Clean" },
        { "<leader>ccs", "CMakeSelectTarget", "CMake Select Target" },
      }
      local keys = {}
      for _, e in ipairs(entries) do
        table.insert(keys, {
          e[1],
          "<cmd>" .. e[2] .. "<cr>",
          desc = e[3],
          ft = CMAKE_FT,
        })
      end
      return keys
    end)(),
  },

  -- ── Raw g++ build + run (no CMake) ──────────────────────────────────────────
  --

  -- ── Neogen docstrings ──────────────────────────────────────────────────────

  {
    "danymat/neogen",
    optional = true,
    ft = { "cpp" },
    opts = {
      languages = {
        cpp = { template = { annotation_convention = "doxygen" } },
      },
    },
    keys = {
      {
        "<leader>ccd",
        function()
          try("cpp", function()
            require("neogen").generate()
          end)
        end,
        desc = "Generate Docstring (alias for <leader>xg)",
        ft = { "cpp" },
      },
    },
  },

  shared.treesitter({ "cpp", "cmake" }),
}
