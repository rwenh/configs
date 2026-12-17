-- lua/lang/jvm/kotlin.lua — Kotlin development
--
-- Owns: Kotlin build, run, test and Spring Boot keymaps, KDoc through Neogen, and :KotlinDoctor.
-- The language server and debug adapter are wired in lsp.lua and dap.lua.
-- Escape hatch: vim.g.kotlin_spring_cache_ttl (seconds; 0 disables the Spring detection cache).
--

local send_notice = require("util.notify").send
local shared = require("lang.shared")
local jvm = require("lang.jvm.jvm_helpers")
local flags = require("core.flags")
local cache = require("util.cache")

local WARN, INFO = vim.log.levels.WARN, vim.log.levels.INFO

---@param name string
---@param min  integer
---@return integer
local function int_flag(name, min)
  return math.floor(flags.at_least(name, min))
end

-- ── Project ───────────────────────────────────────────────────────────────────

---@return string
local function project_root()
  -- expected: the plugin may not be installed
  local ok, path = pcall(require, "util.path")
  return (ok and path.find_root()) or vim.fn.getcwd()
end

local _spring = cache.new({ name = "kotlin.spring", ttl = 300 })

---@param root string
---@return boolean
local function is_spring(root)
  local ttl = int_flag("kotlin_spring_cache_ttl", 0)
  if ttl == 0 then
    return jvm.is_spring_project(root)
  end
  local hit, value = _spring:lookup(root)
  if hit then
    return value
  end
  value = jvm.is_spring_project(root)
  _spring:set(root, value, nil, ttl)
  return value
end

-- ── Single-file builds (no Gradle or Maven project) ───────────────────────────

---@param file string
---@return string jar  under stdpath("cache"), never beside the source
local function single_file_jar(file)
  local dir = vim.fn.stdpath("cache") .. "/kotlin-run"
  vim.fn.mkdir(dir, "p")
  return string.format("%s/%s-%s.jar", dir, vim.fn.sha256(file):sub(1, 12), vim.fn.fnamemodify(file, ":t:r"))
end

---@param file string
---@param run  boolean
---@return string
local function single_file_cmd(file, run)
  local jar = single_file_jar(file)
  local cmd = string.format("kotlinc %s -include-runtime -d %s", vim.fn.shellescape(file), vim.fn.shellescape(jar))
  if run then
    cmd = cmd .. " && java -jar " .. vim.fn.shellescape(jar)
  end
  return cmd
end

---@param file string
---@return string
local function compile_only(file)
  return single_file_cmd(file, false)
end

---@param file string
---@return string
local function compile_and_run(file)
  return single_file_cmd(file, true)
end

-- ── Dispatch ──────────────────────────────────────────────────────────────────

--- Run a logical task for the current project. Without a Gradle or Maven build, `fallback` (if given)
--- builds the current file instead.
---@param task        JvmTask
---@param interactive boolean
---@param fallback    (fun(file: string): string)|nil
local function dispatch(task, interactive, fallback)
  local cmd, err = jvm.command(project_root(), task)
  if not cmd and fallback then
    local file = vim.api.nvim_buf_get_name(0)
    if file ~= "" then
      cmd = fallback(file)
    end
  end
  if not cmd then
    send_notice("kotlin", tostring(err) .. ". kotlinc is needed for single-file builds.", WARN)
    return
  end
  require("toolchain.task").run({ cmd = cmd, interactive = interactive })
end

---@param task JvmTask
---@param interactive boolean
local function spring(task, interactive)
  local root = project_root()
  if not is_spring(root) then
    send_notice("kotlin", "no Spring Boot dependency declared in " .. vim.fn.fnamemodify(root, ":~"), WARN)
    return
  end
  dispatch(task, interactive, nil)
end

---@param kind "func"|"class"
---@return fun()
local function kdoc(kind)
  return function()
    local ok, neogen = pcall(require, "neogen")
    if not ok then
      send_notice("kotlin", "neogen is not loadable — :Lazy install neogen", WARN)
      return
    end
    local ok2, err = pcall(neogen.generate, { type = kind })
    if not ok2 then
      send_notice("kotlin", "KDoc: " .. tostring(err), WARN)
    end
  end
end

-- ── Doctor ────────────────────────────────────────────────────────────────────

local function doctor()
  local root = project_root()
  local mason = require("toolchain.mason")
  local detected, why = jvm.detect_tool(root)
  local tool = detected and (detected.kind .. " (" .. detected.exe .. ")") or "none"
  local spring_declared = is_spring(root)
  local rows = {}
  local function row(ok, label, detail)
    rows[#rows + 1] = string.format("  %s %-22s %s", ok and "✓" or "✗", label, detail or "")
  end

  row(detected ~= nil, "build tool", detected and tool or (why or "no Gradle or Maven build file"))
  row(spring_declared, "spring boot", spring_declared and "declared in the build file" or "not declared")
  row(vim.fn.executable("kotlinc") == 1, "kotlinc", "needed for single-file builds")
  row(mason.bin_ok("kotlin-language-server"), "kotlin-language-server", "LSP — :MasonInstall kotlin-language-server")
  row(mason.bin_ok("kotlin-debug-adapter"), "kotlin-debug-adapter", "DAP — :MasonInstall kotlin-debug-adapter")
  row(mason.bin_ok("ktlint"), "ktlint", "formatter — :MasonInstall ktlint")

  local out = { "Kotlin doctor — " .. vim.fn.fnamemodify(root, ":~") }
  vim.list_extend(out, rows)
  vim.notify(table.concat(out, "\n"), INFO)
end

vim.api.nvim_create_user_command("KotlinDoctor", doctor, {
  desc = "Report Kotlin build, Spring Boot and tooling status",
})

-- ── Keymaps ───────────────────────────────────────────────────────────────────

local function kt(lhs, fn, desc)
  return { lhs, fn, desc = desc, ft = "kotlin" }
end

local function keys()
  return {
    kt("<leader>ktb", function()
      dispatch("build", false, compile_only)
    end, "Kotlin build"),
    kt("<leader>ktt", function()
      dispatch("test", false, nil)
    end, "Kotlin test"),
    kt("<leader>ktr", function()
      dispatch("run", true, compile_and_run)
    end, "Kotlin run"),
    kt("<leader>kts", function()
      spring("bootRun", true)
    end, "Kotlin Spring Boot run"),
    kt("<leader>ktS", function()
      spring("bootJar", false)
    end, "Kotlin Spring Boot package"),
    kt("<leader>ktd", kdoc("func"), "Kotlin generate KDoc (function)"),
    kt("<leader>ktD", kdoc("class"), "Kotlin generate KDoc (class)"),
  }
end

-- ── Specs ─────────────────────────────────────────────────────────────────────

do
  local rt = require("toolchain.runner")
  rt.register("kotlin", {
    run = function(file)
      local kc, why = rt.first_bin({ "kotlinc" }, "https://kotlinlang.org/docs/command-line.html")
      if not kc then
        return nil, why
      end
      local java, why2 = rt.first_bin({ "java" }, "java / openjdk (e.g. java-17-openjdk-devel or equivalent)")
      if not java then
        return nil, why2
      end
      local jar = rt.cache_dir("kotlin-run")
        .. "/"
        .. vim.fn.fnamemodify(file, ":t:r")
        .. "-"
        .. vim.fn.sha256(file):sub(1, 8)
        .. ".jar"
      return ("%s %s -include-runtime -d %s && %s -jar %s"):format(kc, rt.sq(file), rt.sq(jar), java, rt.sq(jar))
    end,
  })
end

require("util.buf_keymap").keys("kotlin", keys(), "keys_lang_kotlin")

return {
  shared.treesitter({ "kotlin" }),
}
