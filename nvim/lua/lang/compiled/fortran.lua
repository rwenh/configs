-- lua/lang/compiled/fortran.lua — Fortran development
--

local shared = require("lang.shared")
local detect = require("toolchain.detect")
local path = require("util.path")

local CONFIG_NAME = ".fprettify.rc"
local DEFAULT_INDENT = 2

-- ── Filetypes ─────────────────────────────────────────────────────────────────
vim.filetype.add({
  extension = {
    f = "fortran",
    F = "fortran",
    f77 = "fortran",
    F77 = "fortran",
    f90 = "fortran",
    F90 = "fortran",
    f95 = "fortran",
    F95 = "fortran",
    f03 = "fortran",
    F03 = "fortran",
    f08 = "fortran",
    F08 = "fortran",
    f18 = "fortran",
    F18 = "fortran",
    ["for"] = "fortran",
    FOR = "fortran",
    fpp = "fortran",
  },
})

-- ── fprettify ─────────────────────────────────────────────────────────────────

---@param dir string
---@return boolean
local function config_applies(dir)
  if vim.fn.filereadable(vim.fn.expand("~/" .. CONFIG_NAME)) == 1 then
    return true
  end
  return path.find_up({ CONFIG_NAME }, dir) ~= nil
end

--- Arguments for in-place formatting of conform's temp copy. "$FILENAME" is conform's own token.
---@param file string  the file being formatted (the temp copy, which sits beside the buffer)
---@return string[]
local function fprettify_args(file)
  local args = {}
  if not config_applies(vim.fn.fnamemodify(file, ":h")) then
    args = { "--indent", tostring(DEFAULT_INDENT) }
  end
  table.insert(args, "$FILENAME")
  return args
end

-- ── Format buffer ─────────────────────────────────────────────────────────────
local function format_buffer()
  if not detect.require_bin("fprettify", "pip install fprettify") then
    return
  end
  require("util.format").run({})
end

-- ── Snippets (queued; flushed once by completion.lua's LuaSnip config) ──────────
require("util.snippets").register("fortran", function(s, t, i, _, ref)
  return {
    s("program", {
      t("program "),
      i(1, "name"),
      t({ "", "  implicit none", "  " }),
      i(2),
      t({ "", "end program " }),
      ref(1, "name"),
      i(0),
    }),
    s("subroutine", {
      t("subroutine "),
      i(1, "name"),
      t("("),
      i(2),
      t(")"),
      t({ "", "  implicit none", "  " }),
      i(3),
      t({ "", "end subroutine " }),
      ref(1, "name"),
      i(0),
    }),
    s("function", {
      i(1, "real"),
      t(" function "),
      i(2, "name"),
      t("("),
      i(3),
      t(")"),
      t({ "", "  implicit none", "  " }),
      i(0),
      t({ "", "end function " }),
      ref(2, "name"),
    }),
    s("do", {
      t("do "),
      i(1, "i"),
      t(" = "),
      i(2, "1"),
      t(", "),
      i(3, "n"),
      t({ "", "  " }),
      i(0),
      t({ "", "end do" }),
    }),
    s("module", {
      t("module "),
      i(1, "name"),
      t({ "", "  implicit none", "  " }),
      i(0),
      t({ "", "end module " }),
      ref(1, "name"),
    }),
    s("mpi_init", {
      t({
        "use mpi",
        "integer :: ierr, rank, nprocs",
        "call MPI_Init(ierr)",
        "call MPI_Comm_rank(MPI_COMM_WORLD, rank, ierr)",
        "call MPI_Comm_size(MPI_COMM_WORLD, nprocs, ierr)",
      }),
      i(0),
      t({ "", "call MPI_Finalize(ierr)" }),
    }),
  }
end)

do
  local rt = require("toolchain.runner")
  rt.register("fortran", {
    run = function(file)
      local gf, why = rt.first_bin({ "gfortran" }, "gfortran / gcc-fortran")
      if not gf then
        return nil, why
      end
      local dir = rt.cache_dir("fortran-run")
      local exe = dir .. "/" .. vim.fn.fnamemodify(file, ":t:r")
      return ("%s %s -J %s -o %s %s && %s"):format(
        gf,
        rt.build_flags("fortran_build_flags"),
        rt.sq(dir),
        rt.sq(exe),
        rt.sq(file),
        rt.sq(exe)
      )
    end,
    syntax = function(file)
      local gf, why = rt.first_bin({ "gfortran" }, "gfortran / gcc-fortran")
      if not gf then
        return nil, why
      end
      return ("%s -fsyntax-only -J %s %s"):format(rt.sq(gf), rt.sq(rt.cache_dir("fortran-run")), rt.sq(file))
    end,
  })
end

require("util.buf_keymap").keys("fortran", {
  {
    "<leader>ftb",
    function()
      require("toolchain.runner").run_file()
    end,
    desc = "Fortran Build & Run",
    ft = "fortran",
  },
  {
    "<leader>ftc",
    function()
      require("toolchain.runner").syntax_check()
    end,
    desc = "Fortran Check Syntax",
    ft = "fortran",
  },
  {
    "<leader>ftm",
    function()
      shared.run_make()
    end,
    desc = "Fortran Make",
    ft = "fortran",
  },
  { "<leader>ftf", format_buffer, desc = "Fortran Format (fprettify)", ft = "fortran" },
}, "keys_lang_fortran")

return {
  -- ── Conform: fprettify ────────────────────────────────────────────────────
  {
    "stevearc/conform.nvim",
    optional = true,
    opts = function(_, opts)
      opts.formatters = opts.formatters or {}
      opts.formatters.fprettify = {
        command = "fprettify",
        args = function(_, ctx)
          return fprettify_args(ctx.filename)
        end,
        stdin = false,
        condition = function()
          return vim.fn.executable("fprettify") == 1
        end,
      }
    end,
  },

  shared.treesitter({ "fortran" }),

  -- ── Build and check keymaps ───────────────────────────────────────────────
}
