-- lua/lang/jvm/java.lua — Java development (nvim-jdtls)
--
-- Owns: the jdtls client, java-debug and java-test bundles, Java refactor, test and Spring Boot
-- keymaps, and Neogen Javadoc. Escape hatch: vim.g.jdtls_heap_mb (initial heap of the jdtls JVM).
--

local send_notice = require("util.notify").send
local bkm = require("util.buf_keymap")
local jvm = require("lang.jvm.jvm_helpers")

---@param name string
---@param min  integer
---@return integer
-- ── Facts ─────────────────────────────────────────────────────────────────────
---@return integer|nil
---@param cb fun(major: integer|nil)  runs on the main loop
---@return { root: string, launcher: string|nil, config_dir: string }
---@return { debug: string[], test: string[] }
---@param major integer|nil
---@return table
---@param f table
---@return { level: integer, msg: string }[]
-- Messages shown on the previous check. Only new ones are notified, so every attach stays quiet.
---@type table<string, true>
--- Notify on the transition into each problem. Returns true when a blocking problem is present.
---@param list { level: integer, msg: string }[]
---@return boolean blocking
---@param root string
---@return string
local F = require("lang.jvm.java_facts_helpers")
local ERROR = F.ERROR
local WARN = F.WARN
local INFO = F.INFO
local int_flag = F.int_flag
local java_major = F.java_major
local java_major_async = F.java_major_async
local facts = F.facts
local problems = F.problems
local report = F.report
local workspace_for = F.workspace_for

-- ── Keymap helpers ────────────────────────────────────────────────────────────

---@param fn   fun(opts: any)
---@param opts any
local function call(fn, opts)
  local ok, err = pcall(fn, opts)
  if not ok then
    send_notice("java", tostring(err), WARN)
  end
end

--- Refactors read the '< and '> marks, which only update when visual mode ends. Leave it first.
---@param fn fun(opts: any)
---@return fun()
local function visual_call(fn)
  return function()
    vim.api.nvim_feedkeys(vim.keycode("<Esc>"), "nx", false)
    call(fn, { visual = true })
  end
end

---@param bufnr integer
---@param jdtls table
local function ensure_dap(bufnr, jdtls)
  if vim.b[bufnr].jdtls_dap_ready then
    return
  end

  local ok, err = pcall(function()
    jdtls.setup_dap({ hotcodereplace = "auto" }) -- idempotent: returns early once the adapter exists
    require("jdtls.dap").setup_dap_main_class_configs()
  end)
  if ok then
    vim.b[bufnr].jdtls_dap_ready = true
  else
    send_notice("java", "debug setup failed: " .. tostring(err), WARN)
  end
end

---@param root     string
---@param task     JvmTask
---@param interactive boolean
---@param opts     table|nil
local function run_jvm_task(root, task, interactive, opts)
  local cmd, err = jvm.command(root, task)
  if not cmd then
    send_notice("java", err, WARN)
    return
  end
  if interactive then
    require("toolchain.task").run(vim.tbl_extend("force", { cmd = cmd, interactive = true }, opts or {}))
  else
    require("toolchain.task").run({ cmd = cmd, interactive = false })
  end
end

---@param bufnr    integer
---@param jdtls    table
---@param root     string
---@param has_test boolean
---@param is_spring boolean
---@return table[]
local function keymap_specs(bufnr, jdtls, root, has_test, is_spring)
  local maps = {
    {
      "n",
      "<leader>jvo",
      function()
        call(jdtls.organize_imports)
      end,
      "Java organize imports",
    },
    {
      "n",
      "<leader>jvv",
      function()
        call(jdtls.extract_variable, { visual = false })
      end,
      "Java extract variable",
    },
    { "v", "<leader>jvv", visual_call(jdtls.extract_variable), "Java extract variable (selection)" },
    {
      "n",
      "<leader>jvc",
      function()
        call(jdtls.extract_constant, { visual = false })
      end,
      "Java extract constant",
    },
    { "v", "<leader>jvc", visual_call(jdtls.extract_constant), "Java extract constant (selection)" },
    { "v", "<leader>jvm", visual_call(jdtls.extract_method), "Java extract method (selection)" },
    {
      "n",
      "<leader>jvR",
      function()
        local ok, err = pcall(jdtls.update_project_config)
        if ok then
          send_notice("java", "project config reloaded", INFO)
        else
          send_notice("java", "reload failed: " .. tostring(err), WARN)
        end
      end,
      "Java reload project config",
    },
  }

  if has_test then
    vim.list_extend(maps, {
      {
        "n",
        "<leader>jvt",
        function()
          ensure_dap(bufnr, jdtls)
          call(jdtls.test_class, { bufnr = bufnr })
        end,
        "Java test class",
      },
      {
        "n",
        "<leader>jvn",
        function()
          ensure_dap(bufnr, jdtls)
          call(jdtls.test_nearest_method, { bufnr = bufnr })
        end,
        "Java test nearest method",
      },
    })
  end

  if is_spring then
    vim.list_extend(maps, {
      {
        "n",
        "<leader>jvs",
        function()
          run_jvm_task(root, "bootRun", true, nil)
        end,
        "Java Spring Boot run",
      },
      {
        "n",
        "<leader>jvS",
        function()
          run_jvm_task(root, "bootJar", false, nil)
        end,
        "Java Spring Boot package",
      },
    })
  end

  return maps
end

---@param root     string
---@param jdtls    table
---@param has_test boolean
---@param is_spring boolean
---@return fun(client: table, bufnr: integer)
local function make_on_attach(root, jdtls, has_test, is_spring)
  return function(_, bufnr)
    -- Buffer-local and re-registered on every attach, so re-attaching replaces rather than duplicates.
    bkm.batch(bufnr, keymap_specs(bufnr, jdtls, root, has_test, is_spring))
    vim.api.nvim_create_autocmd("LspDetach", {
      group = vim.api.nvim_create_augroup("JdtlsDetach_" .. bufnr, { clear = true }),
      buffer = bufnr,
      once = true,
      callback = function(ev)
        local client = ev.data and vim.lsp.get_client_by_id(ev.data.client_id)
        if client and client.name == "jdtls" then
          vim.b[bufnr].jdtls_started = nil
        end
      end,
      desc = "Let the next Java open of this buffer attach jdtls again",
    })
  end
end

---@param f table
---@param root string
---@param jdtls table
---@param has_test boolean
---@param is_spring boolean
---@return table
local function build_config(f, root, jdtls, has_test, is_spring)
  local heap = int_flag("jdtls_heap_mb", 256)
  local bundle_list = vim.list_extend(vim.deepcopy(f.debug), f.test)
  return {
    cmd = {
      "java",
      "-Declipse.application=org.eclipse.jdt.ls.core.id1",
      "-Dosgi.bundles.defaultStartLevel=4",
      "-Declipse.product=org.eclipse.jdt.ls.core.product",
      "-Dlog.protocol=true",
      "-Dlog.level=WARNING",
      "-Xms" .. heap .. "m",
      "--add-modules=ALL-SYSTEM",
      "--add-opens",
      "java.base/java.util=ALL-UNNAMED",
      "--add-opens",
      "java.base/java.lang=ALL-UNNAMED",
      "-jar",
      f.jdtls.launcher,
      "-configuration",
      f.jdtls.config_dir,
      "-data",
      workspace_for(root),
    },
    root_dir = root,
    settings = {
      java = {
        signatureHelp = { enabled = true },
        completion = { enabled = true },
        format = { enabled = true },
      },
    },
    init_options = { bundles = bundle_list },
    on_attach = make_on_attach(root, jdtls, has_test, is_spring),
  }
end

---@param buf   integer
---@param f     table
---@param jdtls table
local function attach(buf, f, jdtls)
  if report(problems(f)) then
    return
  end

  local dir = vim.fn.fnamemodify(vim.api.nvim_buf_get_name(buf), ":p:h")
  local root = require("util.path").find_root(dir) or dir
  local config = build_config(f, root, jdtls, #f.test > 0, jvm.is_spring_project(root))

  -- The buffer goes in start_opts, the third argument to start_or_attach.
  local ok, err = pcall(jdtls.start_or_attach, config, nil, { bufnr = buf })
  if ok then
    vim.b[buf].jdtls_started = true
  else
    vim.notify(
      string.format(
        "[java] jdtls failed to start: %s\nIf the workspace is corrupt, remove %s and reopen.",
        tostring(err),
        workspace_for(root)
      ),
      WARN
    )
  end
end

--- Attach jdtls to one buffer. Idempotent until that buffer's jdtls client detaches.
---@param buf integer
local function start_for_buffer(buf)
  if not vim.api.nvim_buf_is_valid(buf) then
    return
  end
  if vim.bo[buf].buftype ~= "" or vim.bo[buf].filetype ~= "java" then
    return
  end
  if vim.b[buf].jdtls_started then
    return
  end

  local ok_jdtls, jdtls = pcall(require, "jdtls")
  if not ok_jdtls then
    send_notice("java", "nvim-jdtls is not loadable — :Lazy install nvim-jdtls", ERROR)
    return
  end

  java_major_async(function(major)
    -- Re-check: a second FileType may have attached this buffer while the probe ran.
    if not vim.api.nvim_buf_is_valid(buf) or vim.b[buf].jdtls_started then
      return
    end
    attach(buf, facts(major), jdtls)
  end)
end

-- ── Doctor ────────────────────────────────────────────────────────────────────

local function doctor()
  local f = facts(java_major())
  local rows = {}
  local function row(ok, label, detail)
    rows[#rows + 1] = string.format("  %s %-14s %s", ok and "✓" or "✗", label, detail or "")
  end

  row(f.java, "java", f.java and (f.major and ("major " .. f.major) or "version unknown") or "missing")
  row(f.javac, "javac", f.javac and "found" or "missing — a JDK is needed, not just a JRE")
  row(
    f.jdtls.launcher ~= nil,
    "jdtls",
    f.jdtls.launcher or ("missing under " .. f.jdtls.root .. " — :MasonInstall jdtls")
  )
  row(vim.fn.isdirectory(f.jdtls.config_dir) == 1, "jdtls config", f.jdtls.config_dir)
  row(#f.debug > 0, "java-debug", #f.debug > 0 and f.debug[1] or "missing — :MasonInstall java-debug-adapter")
  row(#f.test > 0, "java-test", #f.test > 0 and (#f.test .. " bundle(s)") or "missing — :MasonInstall java-test")

  local blocking = false
  for _, p in ipairs(problems(f)) do
    if p.level == ERROR then
      blocking = true
    end
  end

  local out = { "Java doctor" }
  vim.list_extend(out, rows)
  vim.notify(table.concat(out, "\n"), blocking and ERROR or INFO)
end

vim.api.nvim_create_user_command("JavaDoctor", doctor, {
  desc = "Report jdtls, JDK and debug/test bundle status",
})

-- ── Specs ─────────────────────────────────────────────────────────────────────

do
  local rt = require("toolchain.runner")
  rt.register("java", {
    run = function(file)
      local java, why = rt.first_bin({ "java" }, "java / openjdk (e.g. java-17-openjdk-devel or equivalent)")
      if not java then
        return nil, why
      end
      return rt.sq(java) .. " " .. rt.sq(file)
    end,
  })
end

return {
  {
    "mfussenegger/nvim-jdtls",
    ft = "java",
    dependencies = { "mfussenegger/nvim-dap", "williamboman/mason.nvim" },
    config = function()
      vim.api.nvim_create_autocmd("FileType", {
        pattern = "java",
        group = vim.api.nvim_create_augroup("JdtlsAttach", { clear = true }),
        callback = function(e)
          start_for_buffer(e.buf)
        end,
      })

      -- The buffer that triggered lazy-loading may not replay FileType, so cover every loaded Java buffer.
      -- The per-buffer guard makes a double call harmless.
      for _, buf in ipairs(vim.api.nvim_list_bufs()) do
        if vim.api.nvim_buf_is_loaded(buf) then
          start_for_buffer(buf)
        end
      end
    end,
  },

  -- ── Neogen: Javadoc ────────────────────────────────────────────────────────
  {
    "danymat/neogen",
    optional = true,
    ft = "java",
    opts = { languages = { java = { template = { annotation_convention = "javadoc" } } } },
    keys = {
      {
        "<leader>jvg",
        function()
          call(function()
            require("neogen").generate()
          end)
        end,
        desc = "Java generate Javadoc",
        ft = "java",
      },
    },
  },
}
