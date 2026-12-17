-- lua/lang/compiled/c.lua — C language support
--

local send_notice = require("util.notify").send
local flags = require("core.flags")
local shared = require("lang.shared")

-- ── compile_commands.json detection ──────────────────────────────────────────

local function maybe_symlink()
  shared.symlink_compile_commands("c")
end

vim.api.nvim_create_autocmd("FileType", {
  pattern = "c",
  once = true,
  group = vim.api.nvim_create_augroup("CCompileCommandsInit", { clear = true }),
  callback = function()
    vim.schedule(maybe_symlink)
  end,
  desc = "Symlink compile_commands.json for C on first buffer open",
})

vim.api.nvim_create_autocmd("DirChanged", {
  group = vim.api.nvim_create_augroup("CCompileCommandsDir", { clear = true }),
  callback = function()
    -- Only act when a C file is currently open.
    for _, buf in ipairs(vim.api.nvim_list_bufs()) do
      if vim.api.nvim_buf_is_loaded(buf) and vim.bo[buf].filetype == "c" then
        vim.schedule(maybe_symlink)
        return
      end
    end
  end,
  desc = "Re-symlink compile_commands.json when working directory changes",
})

-- ── Snippets (queued; flushed once by completion.lua's LuaSnip config) ──
require("util.snippets").register("c", function(s, t, i, _, ref)
  return {
    s("main", {
      t({ "#include <stdio.h>", "#include <stdlib.h>", "", "int main(int argc, char *argv[]) {", "    " }),
      i(0, "return 0;"),
      t({ "", "}" }),
    }),
    s("guard", {
      t("#ifndef "),
      i(1, "HEADER_H"),
      t({ "", "#define " }),
      ref(1, "HEADER_H"),
      t({ "", "", "" }),
      i(0),
      t({ "", "", "#endif /* " }),
      ref(1, "HEADER_H"),
      t(" */"),
    }),
    s("struct", {
      t("typedef struct {"),
      t({ "", "    " }),
      i(1, "int member"),
      t(";"),
      t({ "", "} " }),
      i(2, "MyStruct"),
      t(";"),
    }),
    s("for", {
      t("for (int "),
      i(1, "i"),
      t(" = 0; "),
      ref(1, "i"),
      t(" < "),
      i(2, "n"),
      t("; "),
      ref(1, "i"),
      t("++) {"),
      t({ "", "    " }),
      i(0),
      t({ "", "}" }),
    }),
    s("malloc", {
      i(1, "Type"),
      t(" *"),
      i(2, "ptr"),
      t(" = malloc(sizeof("),
      ref(1, "Type"),
      t(") * "),
      i(3, "n"),
      t(");"),
      t({ "", "if (!" }),
      ref(2, "ptr"),
      t({ ") {", '    fprintf(stderr, "malloc failed\\n");', "    return NULL;", "}" }),
    }),
  }
end)

do
  local rt = require("toolchain.runner")
  rt.register("c", {
    run = rt.native("gcc", "gcc", "c_build_flags"),
    syntax = function(file)
      local gcc, why = rt.first_bin({ "gcc" }, "gcc")
      if not gcc then
        return nil, why
      end
      return rt.sq(gcc) .. " -Wall -Wextra -fsyntax-only " .. rt.sq(file)
    end,
  })
end

require("util.buf_keymap").keys("c", {
  {
    -- Same path as <leader>'r: util.runner owns the compiler check, the c_build_flags allow-list,
    -- the executable naming and the autosave. Keeping a second copy here let the two drift.
    "<leader>cb",
    function()
      require("toolchain.runner").run_file()
    end,
    desc = "C Build & Run (gcc)",
    ft = "c",
  },
  {
    "<leader>cm",
    function()
      shared.run_make()
    end,
    desc = "C Make",
    ft = "c",
  },
  {
    "<leader>csy",
    function()
      require("toolchain.runner").syntax_check()
    end,
    desc = "C Syntax Check",
    ft = "c",
  },
  -- ── CTest ─────────────────────────────────────────────────────────────
  {
    "<leader>ctt",
    function()
      if vim.fn.executable("ctest") ~= 1 then
        send_notice("c", "ctest not found — install CMake", vim.log.levels.ERROR)
        return
      end
      local ok_path, path = pcall(require, "util.path")
      local root = (ok_path and path.find_root()) or vim.fn.getcwd()
      local build_dir = flags.get("cmake_build_dir")
      if vim.fn.isdirectory(root .. "/" .. build_dir) ~= 1 then
        send_notice("c", "build/ not found — run <leader>ccb (CMake Build) first", vim.log.levels.WARN)
        return
      end
      require("toolchain.task").run({
        cmd = "cd "
          .. vim.fn.shellescape(root)
          .. " && ctest --test-dir "
          .. vim.fn.shellescape(build_dir)
          .. " --output-on-failure",
        interactive = false,
      })
    end,
    desc = "C CTest Run",
    ft = "c",
  },
  {
    "<leader>ctb",
    function()
      if vim.fn.executable("ctest") ~= 1 then
        send_notice("c", "ctest not found", vim.log.levels.ERROR)
        return
      end
      -- expected: the plugin may not be installed
      local ok_path, path = pcall(require, "util.path")
      local root = (ok_path and path.find_root()) or vim.fn.getcwd()
      local build_dir = flags.get("cmake_build_dir")
      require("toolchain.task").run({
        cmd = "cd "
          .. vim.fn.shellescape(root)
          .. " && cmake -B "
          .. vim.fn.shellescape(build_dir)
          .. " -DCMAKE_EXPORT_COMPILE_COMMANDS=1"
          .. " && cmake --build "
          .. vim.fn.shellescape(build_dir)
          .. " && ctest --test-dir "
          .. vim.fn.shellescape(build_dir)
          .. " --output-on-failure",
        interactive = false,
      })
    end,
    desc = "C CMake Build + CTest",
    ft = "c",
  },
}, "keys_lang_c")

return {
  -- ── clangd extensions ─────────────────────────────────────────────────────
  {
    "p00f/clangd_extensions.nvim",
    ft = { "c", "cpp" },
    opts = { ast = { role_icons = require("util.icons").ast } },
    config = function(_, opts)
      local ok = pcall(function()
        require("clangd_extensions").setup(opts)
      end)
      if not ok then
        vim.notify("clangd_extensions setup failed", vim.log.levels.WARN)
        return
      end
      vim.api.nvim_create_autocmd("LspAttach", {
        group = vim.api.nvim_create_augroup("ClangdInlayHints", { clear = true }),
        callback = function(e)
          local client = vim.lsp.get_client_by_id(e.data.client_id)
          if client and client.name == "clangd" and client.server_capabilities.inlayHintProvider then
            -- expected: this Neovim may not have the inlay hint API
            pcall(function()
              vim.lsp.inlay_hint.enable(true, { bufnr = e.buf })
            end)
          end
        end,
      })
    end,
  },

  shared.treesitter({ "c" }),

  -- ── Build + test keymaps ───────────────────────────────────────────────────

  -- ── Neogen docstrings ──────────────────────────────────────────────────────
  {
    "danymat/neogen",
    optional = true,
    ft = "c",
    opts = { languages = { c = { template = { annotation_convention = "doxygen" } } } },
  },
}
