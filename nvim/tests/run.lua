-- tests/run.lua — unit tests for the pure modules. Needs no plugins and no network.
--
--   nvim --headless -u NONE -l tests/run.lua
--
-- Exits 1 when any test fails. Each test is independent; a failure names the test and the assertion.

local root = vim.fn.fnamemodify(debug.getinfo(1, "S").source:sub(2), ":p:h:h")
vim.opt.rtp:prepend(root)

local results = { passed = 0, failed = {} }

local function case(name, fn)
  local ok, err = xpcall(fn, debug.traceback)
  if ok then
    results.passed = results.passed + 1
  else
    results.failed[#results.failed + 1] = name .. "\n    " .. tostring(err):gsub("\n", "\n    ")
  end
end

local function eq(got, want, msg)
  if not vim.deep_equal(got, want) then
    error(("%s: expected %s, got %s"):format(msg or "eq", vim.inspect(want), vim.inspect(got)), 2)
  end
end

local function truthy(v, msg)
  if not v then
    error(msg or "expected a true value", 2)
  end
end

local function tmpdir(name)
  local dir = vim.fn.tempname() .. "-" .. name
  vim.fn.mkdir(dir, "p")
  return dir
end

local function touch(path)
  vim.fn.mkdir(vim.fn.fnamemodify(path, ":h"), "p")
  vim.fn.writefile({ "x" }, path)
end

-- ── util.cache ───────────────────────────────────────────────────────────

local cache = require("util.cache")

case("cache: a stored nil is a hit", function()
  local c = cache.new({ ttl = 60 })
  c:set("k", nil)
  local hit, v = c:lookup("k")
  eq(hit, true, "hit")
  eq(v, nil, "value")
end)

case("cache: a changed signature is a miss", function()
  local c = cache.new({ ttl = 60 })
  c:set("k", "v", "sig-a")
  eq((c:lookup("k", "sig-b")), false, "stale signature")
  c:set("k", "v", "sig-a") -- a mismatch evicts the entry, so set it again
  eq(select(2, c:lookup("k", "sig-a")), "v", "matching signature")
end)

case("cache: ttl 0 expires at once", function()
  local c = cache.new({ ttl = 0 })
  c:set("k", "v")
  eq((c:lookup("k")), false, "expired")
end)

case("cache: memo computes once while the file is unchanged", function()
  local c = cache.new({ ttl = 60 })
  local file = tmpdir("memo") .. "/f"
  touch(file)
  local calls = 0
  local function compute()
    calls = calls + 1
    return "result"
  end
  eq(c:memo("k", file, compute), "result")
  eq(c:memo("k", file, compute), "result")
  eq(calls, 1, "compute calls")
end)

case("cache: clear_all empties the store", function()
  local c = cache.new({ ttl = 60 })
  c:set("a", 1)
  c:clear_all()
  eq((c:lookup("a")), false, "after clear")
end)

-- ── util.path ────────────────────────────────────────────────────────────

local path = require("util.path")

case("path: a repository bounds the walk; a stray primary marker above it is ignored", function()
  local base = tmpdir("bound")
  touch(base .. "/outer/go.mod") -- stray primary above the repository
  vim.fn.mkdir(base .. "/outer/repo/.git", "p")
  vim.fn.mkdir(base .. "/outer/repo/sub", "p")
  eq(path.find_root(base .. "/outer/repo/sub"), base .. "/outer/repo", "root")
end)

case("path: a primary marker inside the repository wins over the repository root", function()
  local base = tmpdir("primary")
  vim.fn.mkdir(base .. "/repo/.git", "p")
  touch(base .. "/repo/pyproject.toml")
  vim.fn.mkdir(base .. "/repo/src", "p")
  eq(path.find_root(base .. "/repo/src"), base .. "/repo", "root")
end)

case("path: nested primary below the repository root is the project", function()
  local base = tmpdir("nested")
  vim.fn.mkdir(base .. "/repo/.git", "p")
  touch(base .. "/repo/services/api/Cargo.toml")
  vim.fn.mkdir(base .. "/repo/services/api/src", "p")
  eq(path.find_root(base .. "/repo/services/api/src"), base .. "/repo/services/api", "root")
end)

-- ── util.dburl (pure helpers) ────────────────────────────────────────────

local dburl = require("util.dburl")

case("dburl: dotenv lines: plain, export, quoted, comment, unclosed quote", function()
  eq({ dburl.parse_dotenv_line("DATABASE_URL=postgres://h/db") }, { "DATABASE_URL", "postgres://h/db" })
  eq({ dburl.parse_dotenv_line('export K="a b"') }, { "K", "a b" })
  eq({ dburl.parse_dotenv_line("K='x' # note") }, { "K", "x" })
  eq({ dburl.parse_dotenv_line("# only a comment") }, { nil, nil })
  eq({ dburl.parse_dotenv_line('K="unclosed') }, { nil, nil })
end)

case("dburl: validate_url accepts a scheme and rejects spaces, no scheme, and empty", function()
  truthy((dburl.validate_url("postgres://u@h/db")), "valid url")
  eq((dburl.validate_url("has space://x")), false, "whitespace")
  eq((dburl.validate_url("no-scheme-here")), false, "no scheme")
  eq((dburl.validate_url("")), false, "empty")
end)

case("dburl: dialect from the scheme", function()
  eq(dburl.dialect("postgresql://h/db"), "pg")
  eq(dburl.dialect("mariadb://h/db"), "mysql")
  eq(dburl.dialect("sqlite:///tmp/x.db"), "sqlite")
  eq(dburl.dialect("redis://h"), nil)
end)

-- ── lang.vhdl (pure parser) ──────────────────────────────────────────────

local vhdl = require("lang.hdl.vhdl_helpers")

case("vhdl: comment stripping keeps dashes inside strings and character literals", function()
  eq(vhdl.strip_comment("a <= b; -- note"), "a <= b; ")
  eq(vhdl.strip_comment('s := "--";'), 's := "--";')
  eq(vhdl.strip_comment("c <= '\"'; -- note"), "c <= '\"'; ")
end)

case("vhdl: entity ports and generics are parsed", function()
  local lines = {
    "entity counter is",
    "  generic (WIDTH : integer := 8; DEPTH : natural);",
    "  port (",
    "    clk, rst : in std_logic;",
    "    q : out std_logic_vector(WIDTH - 1 downto 0)",
    "  );",
    "end entity counter;",
  }
  local name, ports, generics, err = vhdl.parse_entity(lines)
  eq(name, "counter", "name")
  eq(err, nil, "err")
  eq(#ports, 3, "port count")
  eq(ports[1].name, "clk")
  eq(ports[3].dir, "out")
  eq(generics[1].default, "8", "default")
  eq(generics[2].default, nil, "no default")
end)

case("vhdl: placeholder values for known types, nil for unknown", function()
  eq(vhdl.placeholder("integer"), "0")
  eq(vhdl.placeholder("std_logic_vector(7 downto 0)"), "(others => '0')")
  eq(vhdl.placeholder("my_pkg.t_record"), nil)
end)

case("vhdl: an unknown generic type leaves a <value> marker and is reported", function()
  local _, unresolved = vhdl.testbench("core", {}, { { name = "CFG", typ = "my_pkg.t_cfg", default = nil } })
  eq(unresolved, { "CFG" })
end)

-- ── util.jsonc ───────────────────────────────────────────────────────────

local jsonc = require("util.jsonc")

case("jsonc: comments and trailing commas removed; // inside strings kept", function()
  local obj, err = jsonc.decode('{"url":"http://x", // c\n "a":[1,2,], /* b */ "k": 1,}')
  eq(err, nil, "err")
  eq(obj.url, "http://x", "url")
  eq(obj.a, { 1, 2 }, "array")
  eq(obj.k, 1, "k")
end)

-- ── util.exec ────────────────────────────────────────────────────────────

local exec = require("toolchain.detect")

case("exec: build flags are cut to the allow-list and reported as changed", function()
  local clean, changed = exec.sanitize_build_flags('-Wall $(rm) "x"')
  eq(clean, "-Wall rm x", "clean")
  eq(changed, true, "changed")
end)

case("exec: clean build flags pass through unchanged", function()
  local clean, changed = exec.sanitize_build_flags("-O2 -std=c11")
  eq(clean, "-O2 -std=c11", "clean")
  eq(changed, false, "changed")
end)

-- ── util.platform / packages / jvm / cobol ───────────────────────────────

local platform = require("toolchain.platform")
case("platform: an unknown tool gets the generic install hint", function()
  eq(platform.install_hint("definitely-not-a-tool"), "install definitely-not-a-tool")
end)

local packages = require("toolchain.packages")
case("packages: the real registry is well-formed", function()
  eq(packages.validate().ok, true, "validate")
  eq(packages.bin("clangd"), "clangd", "bin")
  truthy(vim.tbl_contains(packages.get("extras"), "vale"), "extras include vale")
end)

local jvm = require("lang.jvm.jvm_helpers")
case("jvm: every Gradle goal has a Maven counterpart", function()
  eq(jvm.validate(), {}, "issues")
end)

case("jvm: test bundles drop the non-bundle jars", function()
  eq(jvm.filter_test_bundles({ "/x/jacocoagent.jar", "/x/a.jar" }), { "/x/a.jar" })
end)

case("jvm: an empty directory has no build tool and says why", function()
  local tool, why = jvm.detect_tool(tmpdir("jvm-empty"))
  eq(tool, nil, "tool")
  truthy(type(why) == "string", "reason")
end)

local cobol = require("lang.compiled.cobol_helpers")
case("cobol: dialect from a marker file, then from JCL, then the default", function()
  local marked = tmpdir("cob-marker")
  vim.fn.writefile({ "mf" }, marked .. "/.cobol-dialect")
  eq({ cobol.detect_dialect(marked) }, { "mf", "marker" })
  local jcl = tmpdir("cob-jcl")
  touch(jcl .. "/JOB.jcl")
  eq({ cobol.detect_dialect(jcl) }, { "ibm", "jcl" })
  eq({ cobol.detect_dialect(tmpdir("cob-none")) }, { "default", "default" })
end)

-- ── util.runner / core.flags ─────────────────────────────────────────────

local runner = require("toolchain.runner")
case("runner: core registers no language; each language spec registers its own", function()
  eq(runner.supports("lua"), false, "lua is registered by lang/scripting/lua.lua, not by core")
  eq(runner.supports("cobol"), false, "cobol is registered by its spec")
  require("lang.scripting.lua")
  eq(runner.supports("lua"), true, "lang.scripting.lua registers lua")
end)

case("runner: every language filetype is registered by its own spec", function()
  for _, m in ipairs({
    "lang.scripting.shell",
    "lang.web.javascript",
    "lang.web.typescript",
    "lang.compiled.go",
    "lang.compiled.rust",
    "lang.compiled.c",
    "lang.compiled.cpp",
    "lang.jvm.java",
    "lang.jvm.kotlin",
    "lang.scripting.ruby",
    "lang.scripting.elixir",
    "lang.scripting.julia",
    "lang.compiled.zig",
    "lang.compiled.nim",
    "lang.compiled.fortran",
    "lang.scripting.python",
    "lang.compiled.cobol",
    "lang.hdl.vhdl",
  }) do
    require(m)
  end
  for _, ft in ipairs({
    "lua",
    "sh",
    "bash",
    "javascript",
    "javascriptreact",
    "typescript",
    "typescriptreact",
    "go",
    "rust",
    "c",
    "cpp",
    "java",
    "kotlin",
    "ruby",
    "elixir",
    "julia",
    "zig",
    "nim",
    "fortran",
    "python",
    "cobol",
    "vhdl",
  }) do
    eq(runner.supports(ft), true, ft)
  end
end)

case("runner: a registered filetype runs through its own function", function()
  runner.register("zz-testlang", {
    run = function(file)
      return "run " .. file
    end,
  })
  eq(runner.supports("zz-testlang"), true, "supported")
  vim.bo.filetype = "zz-testlang"
  eq(runner.resolve_run("/x/y.zz"), "run /x/y.zz", "resolved through the registration")
  eq((pcall(runner.register, "zz-bad", {})), false, "a spec without run is rejected")
end)

local flags = require("core.flags")
case("flags: an unset escape hatch reads as its registry default; a wrong type falls back", function()
  eq(flags.get("format_timeout_ms"), 3000, "unset")
  eq(flags.get("disable_tint"), false, "a false default is kept")
  vim.g.format_timeout_ms = 1500
  eq(flags.get("format_timeout_ms"), 1500, "a set value is returned")
  vim.g.format_timeout_ms = "soon"
  eq(flags.get("format_timeout_ms"), 3000, "a wrong type falls back to the default")
  vim.g.format_timeout_ms = nil
  truthy(flags.by_name["mason_install_timeout_ms"], "registered")
  eq(flags.type_issues(), {}, "type issues")
end)

case("flags: every registry default evaluates and has its declared type", function()
  for _, spec in ipairs(flags.list) do
    local v = flags.default(spec.name)
    if v ~= nil then
      eq(type(v), spec.type, spec.name)
    end
  end
end)

case("flags: set rejects unregistered names and wrong types, and round-trips", function()
  eq((pcall(flags.set, "no_such_flag", 1)), false, "unregistered")
  eq((pcall(flags.set, "format_timeout_ms", "x")), false, "wrong type")
  flags.set("format_timeout_ms", 2000)
  eq(flags.get("format_timeout_ms"), 2000, "round trip")
  flags.set("format_timeout_ms", nil)
  eq(flags.get("format_timeout_ms"), 3000, "cleared back to the default")
end)

case("flags: at_least keeps numbers at or above the minimum", function()
  vim.g.path_max_walk_depth = 0
  eq(flags.at_least("path_max_walk_depth", 1), 20, "below the minimum uses the default")
  vim.g.path_max_walk_depth = 7
  eq(flags.at_least("path_max_walk_depth", 1), 7, "above the minimum is kept")
  vim.g.path_max_walk_depth = nil
end)

case("flags: is_set tells a user value from the default", function()
  eq(flags.is_set("octo_timeout_ms"), false, "unset")
  vim.g.octo_timeout_ms = 5000
  eq(flags.is_set("octo_timeout_ms"), true, "set")
  vim.g.octo_timeout_ms = nil
end)

-- ── util.reload (hot-swap safety) ───────────────────────────────────────

local reload = require("core.reload")
case("reload: a module other modules keep from load time is found by users_of", function()
  truthy(#reload.users_of("util.cache") > 0, "cache has load-time users")
  truthy(#reload.users_of("toolchain.runner") > 0, "language specs hold the runner, so :Reload refuses it")
end)

case("flags: a wrong-typed value names the flag, the value, the expected type and the default", function()
  vim.g.format_timeout_ms = "soon"
  local issues = flags.type_issues()
  eq(#issues, 1, "one issue")
  truthy(issues[1]:find("format_timeout_ms", 1, true), "names the flag")
  truthy(issues[1]:find('"soon"', 1, true), "shows the invalid value")
  truthy(issues[1]:find("expected number", 1, true), "states the expected type")
  truthy(issues[1]:find("Using the default: 3000", 1, true), "states the default in use")
  vim.g.format_timeout_ms = nil
end)

case("flags: report() shows one startup warning and names every bad flag", function()
  local shown = {}
  local orig = vim.notify
  vim.notify = function(msg, level)
    shown[#shown + 1] = { msg = msg, level = level }
  end
  vim.g.format_timeout_ms = true
  vim.g.disable_tint = "yes"
  local lines = flags.report()
  vim.notify = orig
  vim.g.format_timeout_ms = nil
  vim.g.disable_tint = nil
  eq(#lines, 2, "two issues returned")
  eq(#shown, 1, "one notice")
  eq(shown[1].level, vim.log.levels.WARN, "warning level")
  truthy(
    shown[1].msg:find("format_timeout_ms", 1, true) and shown[1].msg:find("disable_tint", 1, true),
    "names both flags"
  )
end)

case("flags: a clean configuration shows no startup notice", function()
  local shown = 0
  local orig = vim.notify
  vim.notify = function()
    shown = shown + 1
  end
  flags.report()
  vim.notify = orig
  eq(shown, 0, "no notice")
end)

case("flags: a wrong-typed read falls back to the default and warns once for the same bad value", function()
  local shown = {}
  local orig = vim.notify
  vim.notify = function(msg)
    shown[#shown + 1] = msg
  end
  local function mine()
    local n = 0
    for _, m in ipairs(shown) do
      if m:find("unique-marker-7", 1, true) then
        n = n + 1
      end
    end
    return n
  end
  vim.g.format_timeout_ms = "unique-marker-7"
  eq(flags.get("format_timeout_ms"), 3000, "fallback")
  eq(flags.get("format_timeout_ms"), 3000, "fallback again")
  vim.wait(500, function()
    return mine() > 0
  end, 10)
  vim.notify = orig
  vim.g.format_timeout_ms = nil
  eq(mine(), 1, "one warning for the same bad value")
end)

case("notify: every notice carries its tag and level", function()
  local notify = require("util.notify")
  local seen = {}
  local orig = vim.notify
  vim.notify = function(msg, level)
    seen[#seen + 1] = { msg = msg, level = level }
  end
  notify.send("java", "organise", vim.log.levels.WARN)
  notify.for_tag("rest", vim.log.levels.ERROR)("bad request")
  vim.notify = orig
  eq(seen[1].msg, "[java] organise", "tag and text")
  eq(seen[1].level, vim.log.levels.WARN, "level")
  eq(seen[2].msg, "[rest] bad request", "bound tag")
  eq(seen[2].level, vim.log.levels.ERROR, "bound default level")
end)

case("diagnostics: the configuration applies at setup, before any server attaches", function()
  require("config.diagnostics").setup()
  local cfg = vim.diagnostic.config()
  eq(cfg.virtual_text.prefix, "●", "virtual text prefix")
  eq(cfg.float.border, "rounded", "float border")
  eq(cfg.severity_sort, true, "severity sort")
end)

case("buf_keymap: language keys are buffer-local to their filetype", function()
  require("lang.compiled.c")
  local buf = vim.api.nvim_create_buf(false, true)
  vim.api.nvim_set_current_buf(buf)
  vim.bo[buf].filetype = "c"
  eq(vim.fn.maparg("<leader>cb", "n", false, true).buffer, 1, "the C run key is set in the C buffer")
  vim.api.nvim_buf_delete(buf, { force = true })
end)

case(
  "dap overlay: applying and clearing restores each filetype, including one registered outside the defaults",
  function()
    local overlay = require("util.dap_overlay")
    local dap = { configurations = {} }
    local ov = overlay.new(dap)
    local py = { { name = "py" } }
    local zig = { { name = "registered-by-zig-spec" } }
    ov.set_default("python", py)
    dap.configurations.zig = zig
    local names = ov.apply({ python = { { name = "project-py" } }, zig = { { name = "project-zig" } }, junk = "x" })
    eq(names, { "python", "zig" }, "both replaced, the non-table ignored")
    eq(dap.configurations.python[1].name, "project-py", "the overlay is shown")
    ov.clear()
    eq(dap.configurations.python, py, "the python default comes back")
    eq(dap.configurations.zig, zig, "the zig registration comes back")
  end
)

local function trust_file(file)
  local buf = vim.fn.bufadd(file)
  vim.fn.bufload(buf)
  vim.secure.trust({ action = "allow", bufnr = buf })
  vim.api.nvim_buf_delete(buf, { force = true })
end

case("project templates: a template removed from .overseer.lua disappears; only a trusted file is read", function()
  local dir = vim.fn.tempname()
  vim.fn.mkdir(dir, "p")
  local file = dir .. "/.overseer.lua"
  vim.fn.writefile({
    'return { { name = "build-x", builder = function() return {} end }, { name = "test-x", builder = function() return {} end } }',
  }, file)
  trust_file(file)
  local templates = require("util.project_templates")
  local function names()
    local out = {}
    for _, t in ipairs(templates.for_root(dir)) do
      out[#out + 1] = t.name
    end
    return out
  end
  eq(names(), { "build-x", "test-x" }, "both templates while the file says so")
  vim.fn.writefile({ 'return { { name = "build-x", builder = function() return {} end } }' }, file)
  trust_file(file) -- trust follows the content: an edit is trusted again
  eq(names(), { "build-x" }, "the removed template is gone")
  eq(#templates.provider().generator(), 0, "outside a project the provider offers nothing")
end)

-- ── lang.python and the database wiring ─────────────────────────────────────────

local pylib = require("lang.scripting.python_helpers")
case("python: precedence is pinned, active venv, project venv, pyenv, then PATH", function()
  local present = {
    ["/pin/python"] = true,
    ["/act/bin/python"] = true,
    ["/proj/.venv/bin/python"] = true,
    ["/pyenv/versions/3.12/bin/python"] = true,
    ["/usr/bin/python3"] = true,
  }
  local env = {
    pinned = "/pin/python",
    virtualenv = "/act",
    root = "/proj",
    pyenv_root = "/pyenv",
    pyenv_version = "3.12",
    windows = false,
    exepath = function(name)
      return name == "python3" and "/usr/bin/python3" or ""
    end,
    executable = function(p)
      return present[p] == true
    end,
    realpath = function(p)
      return p
    end,
  }
  local got = {}
  for _, c in ipairs(pylib.candidates(env)) do
    got[#got + 1] = c.path
  end
  eq(got, {
    "/pin/python",
    "/act/bin/python",
    "/proj/.venv/bin/python",
    "/pyenv/versions/3.12/bin/python",
    "/usr/bin/python3",
  }, "order")
  eq(pylib.runnable(env), "/pin/python", "runnable is the first candidate")
end)

case("python: one real interpreter reached by two paths is listed once; missing paths are skipped", function()
  local env = {
    virtualenv = "/act",
    root = "/proj",
    windows = false,
    exepath = function(name)
      return name == "python3" and "/usr/bin/python3" or ""
    end,
    executable = function(p)
      return p == "/act/bin/python" or p == "/usr/bin/python3"
    end,
    realpath = function(p)
      return p == "/act/bin/python" and "/usr/bin/python3" or p
    end,
  }
  local got = {}
  for _, c in ipairs(pylib.candidates(env)) do
    got[#got + 1] = c.path
  end
  eq(got, { "/act/bin/python" }, "deduplicated by real path")
end)

case("python: the REPL never resolves a relative name", function()
  local exists = function()
    return true
  end
  local no_ipython = function(name)
    return name == "python3" and "/usr/bin/python3" or ""
  end
  eq(
    pylib.repl_command("python3", { executable = exists, exepath = no_ipython }),
    { "/usr/bin/python3" },
    "a provisional name falls back to PATH, never ./ipython"
  )
  eq(
    pylib.repl_command("/venv/bin/python", {
      executable = function(p)
        return p == "/venv/bin/ipython"
      end,
      exepath = no_ipython,
    }),
    { "/venv/bin/ipython", "--no-autoindent" },
    "the verified environment's ipython"
  )
  eq(
    pylib.repl_command("python3", {
      executable = exists,
      exepath = function(n)
        return n == "ipython" and "/opt/ipython" or ""
      end,
    }),
    { "/opt/ipython", "--no-autoindent" },
    "ipython from PATH"
  )
end)

case("database: the connection follows project changes and buffer entry", function()
  require("lang.data.database")
  local events = {}
  for _, a in ipairs(vim.api.nvim_get_autocmds({ group = "DbConnectionSync" })) do
    events[a.event] = true
  end
  truthy(events.DirChanged and events.BufEnter, "DirChanged and BufEnter are registered")
end)

case("vhdl: the ghdl work library lives in the cache", function()
  local dir = require("lang.hdl.vhdl_helpers").workdir()
  truthy(dir:find("vhdl-work", 1, true), "path")
  eq(vim.fn.isdirectory(dir), 1, "created")
end)

-- ── util.secure and util.projconf: the trust gate ───────────────────────────────

local secure = require("util.secure")
local projconf = require("util.projconf")

-- A stand-in for Neovim's trust prompt, for the duration of fn. Every prompt is counted. A file is trusted only when
-- the user has allowed its exact content, because trust follows the content: an edit is asked about again.
-- The real prompt would block a headless run, so only the prompt is replaced; the gate itself runs unchanged.
local function with_prompt(fn)
  local orig = vim.secure.read
  local allowed, prompts = {}, 0
  vim.secure.read = function(p)
    prompts = prompts + 1
    local text = table.concat(vim.fn.readfile(p), "\n")
    if allowed[text] then
      return text
    end
    return nil
  end
  local api = {
    allow = function(text)
      allowed[text] = true
    end,
    prompts = function()
      return prompts
    end,
  }
  local ok, err = pcall(fn, api)
  vim.secure.read = orig
  if not ok then
    error(err, 0)
  end
end

local function new_project()
  local dir = vim.fn.tempname()
  vim.fn.mkdir(dir, "p")
  return dir
end

local function write_project_file(dir, text)
  vim.fn.writefile({ text }, dir .. "/.nvim-dap.lua")
end

case("trust: a project file nobody has allowed is not run, and the reason says so", function()
  local dir = new_project()
  write_project_file(dir, "return { python = {} }")
  with_prompt(function(p)
    local res = projconf.load(dir, ".nvim-dap.lua")
    eq(res.ok, false, "not run")
    eq(res.absent, false, "present, so not absent")
    truthy(res.reason:find("not trusted", 1, true), "the reason names the trust gate")
    eq(p.prompts(), 1, "asked once")
  end)
end)

case("trust: an allowed project file is run and its value is used", function()
  local dir = new_project()
  local text = 'return { python = { { name = "attach" } } }'
  write_project_file(dir, text)
  with_prompt(function(p)
    p.allow(text)
    local res = projconf.load(dir, ".nvim-dap.lua")
    eq(res.ok, true, "ok")
    eq(res.value.python[1].name, "attach", "the value")
  end)
end)

case("trust: a declined file is asked about once, not on every load", function()
  local dir = new_project()
  write_project_file(dir, "return {}")
  with_prompt(function(p)
    projconf.load(dir, ".nvim-dap.lua")
    local res = projconf.load(dir, ".nvim-dap.lua")
    eq(res.ok, false, "still not run")
    eq(p.prompts(), 1, "the decision is kept")
  end)
end)

case("trust: a trusted file's value stays cached until the file changes", function()
  local dir = new_project()
  local text = "return { go = {} }"
  write_project_file(dir, text)
  with_prompt(function(p)
    p.allow(text)
    projconf.load(dir, ".nvim-dap.lua")
    projconf.load(dir, ".nvim-dap.lua")
    eq(p.prompts(), 1, "one prompt for two loads")
  end)
end)

case("trust: an edited file is asked about again, and the old approval does not carry over", function()
  local dir = new_project()
  local first = "return { python = {} }"
  write_project_file(dir, first)
  with_prompt(function(p)
    p.allow(first)
    eq(projconf.load(dir, ".nvim-dap.lua").ok, true, "trusted as written")
    write_project_file(dir, "return { python = {}, java = {} }")
    local res = projconf.load(dir, ".nvim-dap.lua")
    eq(res.ok, false, "the edit is not trusted")
    eq(p.prompts(), 2, "asked again after the change")
  end)
end)

case("trust: recheck asks again about a declined file", function()
  local dir = new_project()
  write_project_file(dir, "return {}")
  with_prompt(function(p)
    projconf.load(dir, ".nvim-dap.lua")
    projconf.recheck()
    projconf.load(dir, ".nvim-dap.lua")
    eq(p.prompts(), 2, "asked again after recheck")
  end)
end)

case("trust: a decision made after a decline takes effect on the next load", function()
  local dir = new_project()
  local text = "return { python = {} }"
  write_project_file(dir, text)
  local state = new_project() -- a scratch state directory: the trust database lives here, never the real one
  local orig_stdpath = vim.fn.stdpath
  vim.fn.stdpath = function(what)
    if what == "state" then
      return state
    end
    return orig_stdpath(what)
  end
  local ok, err = pcall(function()
    with_prompt(function(p)
      eq(projconf.load(dir, ".nvim-dap.lua").ok, false, "declined at first")
      p.allow(text)
      vim.fn.writefile({ "allowed" }, state .. "/trust") -- what :trust does to the database
      eq(projconf.load(dir, ".nvim-dap.lua").ok, true, "trusted on the next load, without :ProjConfRecheck")
    end)
  end)
  vim.fn.stdpath = orig_stdpath
  if not ok then
    error(err, 0)
  end
end)

case(
  "trust: each project file is decided on its own, so identical files in two projects are both asked about",
  function()
    local a, b = new_project(), new_project()
    write_project_file(a, "return {}")
    write_project_file(b, "return {}")
    with_prompt(function(p)
      projconf.load(a, ".nvim-dap.lua")
      projconf.load(b, ".nvim-dap.lua")
      eq(p.prompts(), 2, "one prompt per project")
    end)
  end
)

case("trust: a project with no overlay file is absent, and nothing is prompted", function()
  local dir = new_project()
  with_prompt(function(p)
    local res = projconf.load(dir, ".nvim-dap.lua")
    eq(res.absent, true, "absent")
    eq(p.prompts(), 0, "never prompted")
  end)
end)

case("trust: a project root that does not exist is absent", function()
  local res = projconf.load(vim.fn.tempname() .. "-missing", ".nvim-dap.lua")
  eq(res.absent, true, "absent")
end)

case("trust: project configs are enabled by default and off when the flag says so", function()
  eq(secure.enabled(), true, "enabled by default")
  vim.g.disable_project_configs = true
  local off = secure.enabled()
  vim.g.disable_project_configs = nil
  eq(off, false, "off with the flag")
end)

case("trust: with vim.g.disable_project_configs set, the file is not read and not prompted", function()
  local dir = new_project()
  write_project_file(dir, "return {}")
  vim.g.disable_project_configs = true
  local ok, err = pcall(with_prompt, function(p)
    local res = projconf.load(dir, ".nvim-dap.lua")
    eq(res.absent, true, "treated as absent")
    eq(p.prompts(), 0, "the file is not read")
  end)
  vim.g.disable_project_configs = nil
  if not ok then
    error(err, 0)
  end
end)

case("projconf: a file that returns something other than a table is rejected by name", function()
  local dir = new_project()
  local text = 'return "nope"'
  write_project_file(dir, text)
  with_prompt(function(p)
    p.allow(text)
    local res = projconf.load(dir, ".nvim-dap.lua")
    eq(res.ok, false, "rejected")
    eq(res.reason, "returns string instead of a table", "the reason")
  end)
end)

case("projconf: a caller's validator decides what shape is acceptable", function()
  local dir = new_project()
  local text = "return {}"
  write_project_file(dir, text)
  local function needs_name(v)
    if v.name then
      return true
    end
    return false, "needs a name"
  end
  with_prompt(function(p)
    p.allow(text)
    local res = projconf.load(dir, ".nvim-dap.lua", needs_name)
    eq(res.ok, false, "rejected")
    eq(res.reason, "needs a name", "the validator's reason")
  end)
end)

case("projconf: a syntax error is reported as a parse error, not raised", function()
  local dir = new_project()
  local text = "return {"
  write_project_file(dir, text)
  with_prompt(function(p)
    p.allow(text)
    local res = projconf.load(dir, ".nvim-dap.lua")
    eq(res.ok, false, "not ok")
    truthy(res.reason:find("parse error", 1, true), "named as a parse error")
  end)
end)

case("projconf: an error raised inside the file is reported with its message, not raised", function()
  local dir = new_project()
  local text = 'error("boom")'
  write_project_file(dir, text)
  with_prompt(function(p)
    p.allow(text)
    local res = projconf.load(dir, ".nvim-dap.lua")
    eq(res.ok, false, "not ok")
    truthy(res.reason:find("boom", 1, true), "the message is kept")
  end)
end)

-- ── dap overlay: when a project's configurations apply and clear ─────────────────

local dap_overlay = require("util.dap_overlay")

case("dap sync: applying a project's overlay replaces the defaults, and leaving the project restores them", function()
  local dap = { configurations = {} }
  local ov = dap_overlay.new(dap)
  local py = { { name = "launch" } }
  ov.set_default("python", py)
  local function load()
    return { ok = true, absent = false, value = { python = { { name = "project" } } } }
  end
  local status, names = ov.sync("/work/a", "sig-1", load)
  eq(status, "applied", "applied")
  eq(names, { "python" }, "named")
  eq(dap.configurations.python[1].name, "project", "the project's configuration shows")
  local left = ov.sync(nil, nil, load)
  eq(left, "cleared", "leaving the project clears")
  eq(dap.configurations.python, py, "the default is back")
end)

case("dap sync: an unchanged project file is not loaded again, and a changed one is", function()
  local dap = { configurations = {} }
  local ov = dap_overlay.new(dap)
  local loads = 0
  local function load()
    loads = loads + 1
    return { ok = true, absent = false, value = { go = {} } }
  end
  ov.sync("/work/a", "sig-1", load)
  local again = ov.sync("/work/a", "sig-1", load)
  eq(again, "unchanged", "nothing to do")
  eq(loads, 1, "loaded once")
  ov.sync("/work/a", "sig-2", load)
  eq(loads, 2, "a changed file is loaded again")
end)

case("dap sync: a rejected overlay leaves the defaults showing and reports why", function()
  local dap = { configurations = {} }
  local ov = dap_overlay.new(dap)
  local py = { { name = "launch" } }
  ov.set_default("python", py)
  local status, reason = ov.sync("/work/a", "sig-1", function()
    return { ok = false, absent = false, reason = "not trusted — run `:trust` on that file to allow it" }
  end)
  eq(status, "rejected", "rejected")
  truthy(reason:find("not trusted", 1, true), "the reason is passed on")
  eq(dap.configurations.python, py, "the defaults still show")
end)

case("dap sync: a project with no overlay file is cleared without a message", function()
  local dap = { configurations = {} }
  local ov = dap_overlay.new(dap)
  local status = ov.sync("/work/a", "absent", function()
    return { ok = false, absent = true }
  end)
  eq(status, "cleared", "cleared, not rejected")
end)

case("dap sync: switching projects clears the previous overlay before the next applies", function()
  local dap = { configurations = {} }
  local ov = dap_overlay.new(dap)
  local py = { { name = "launch" } }
  ov.set_default("python", py)
  local function project(configs)
    return function()
      return { ok = true, absent = false, value = configs }
    end
  end
  ov.sync("/work/a", "sig-a", project({ python = { { name = "a-attach" } } }))
  ov.sync("/work/b", "sig-b", project({ zig = { { name = "b-build" } } }))
  eq(dap.configurations.python, py, "project a's python is gone and the default is back")
  eq(dap.configurations.zig[1].name, "b-build", "project b's zig shows")
end)

case("dap sync: a default recorded while a project is open shows once the project is left", function()
  local dap = { configurations = {} }
  local ov = dap_overlay.new(dap)
  ov.set_default("python", { { name = "old" } })
  ov.sync("/work/a", "sig-a", function()
    return { ok = true, absent = false, value = { python = { { name = "project" } } } }
  end)
  local newer = { { name = "new" } }
  ov.set_default("python", newer)
  eq(dap.configurations.python[1].name, "project", "the project still shows")
  ov.sync(nil, nil, function() end)
  eq(dap.configurations.python, newer, "the newer default shows after leaving")
end)

case("notify.try: a failure is reported under its tag, and pcall's result is still returned", function()
  local try = require("util.notify").try
  local seen = {}
  local real = vim.notify
  vim.notify = function(msg)
    seen[#seen + 1] = msg
  end
  local ok, res = try("probe", function()
    error("boom")
  end)
  local ok2, val = try("probe", function()
    return 5
  end)
  vim.notify = real
  eq(ok, false, "a failure is not ok")
  truthy(res ~= nil, "the error is returned")
  truthy(#seen > 0 and tostring(seen[1]):find("boom", 1, true) ~= nil, "the failure is reported")
  eq(ok2, true, "success is ok")
  eq(val, 5, "the value is returned")
end)

-- ── shared helpers: util.exec, util.fs, flags.int_at_least, path.root_or_cwd ───

case("exec.capture: a successful run returns trimmed stdout and code 0", function()
  local ok, out, code = require("util.exec").capture({ "sh", "-c", "printf '  hi  \\n'" })
  eq({ ok, out, code }, { true, "hi", 0 }, "success")
end)

case("exec.capture: a missing program is a failed run with code -1, not an error", function()
  local ok, out, code = require("util.exec").capture({ "no-such-program-for-tests" })
  eq({ ok, out, code }, { false, "", -1 }, "missing program")
end)

case("exec.capture: a nonzero exit keeps its code and reports failure", function()
  local ok, _, code = require("util.exec").capture({ "sh", "-c", "exit 3" })
  eq({ ok, code }, { false, 3 }, "exit code")
end)

case("exec.capture: a run past its timeout is a failed run", function()
  local ok = require("util.exec").capture({ "sleep", "5" }, { timeout = 200 })
  eq(ok, false, "timed out")
end)

case("fs.is_file: true for a readable file, false for a directory and a missing path", function()
  local fs = require("util.fs")
  local dir = tmpdir("fs")
  local file = dir .. "/present.txt"
  touch(file)
  eq(fs.is_file(file), true, "file")
  eq(fs.is_file(dir), false, "directory")
  eq(fs.is_file(dir .. "/missing"), false, "missing")
end)

case("flags.int_at_least: floors a number and falls back to the default below the minimum", function()
  local core_flags = require("core.flags")
  core_flags.set("format_timeout_ms", 1500.9)
  eq(core_flags.int_at_least("format_timeout_ms", 1000), 1500, "floored")
  core_flags.set("format_timeout_ms", 10)
  eq(core_flags.int_at_least("format_timeout_ms", 1000), core_flags.default("format_timeout_ms"), "below the minimum")
  core_flags.set("format_timeout_ms", nil)
end)

case("path.root_or_cwd: the project root when a marker exists, the working directory otherwise", function()
  local path_mod = require("util.path")
  local project = tmpdir("root")
  vim.fn.mkdir(project .. "/.git", "p")
  vim.fn.mkdir(project .. "/src/deep", "p")
  eq(path_mod.root_or_cwd(project .. "/src/deep"), project, "walks up to the marker")
  eq(path_mod.root_or_cwd(tmpdir("bare")), vim.fn.getcwd(), "no marker falls back to the working directory")
end)

-- ── TypeScript server locator ─────────────────────────────────────────────────

case("tsserver_path finds a project-local tsserver.js", function()
  local detect = require("toolchain.detect")
  local project = tmpdir("ts-local")
  local file = project .. "/node_modules/typescript/lib/tsserver.js"
  touch(file)
  eq(detect.tsserver_path(project), file, "a local install is found")
end)

case("tsserver_path is nil when no tsserver.js is reachable", function()
  local detect = require("toolchain.detect")
  local saved = vim.env.PATH
  vim.env.PATH = tmpdir("empty-path") -- no tsc or tsserver on PATH
  local ok, found = pcall(detect.tsserver_path, tmpdir("no-ts"))
  vim.env.PATH = saved
  truthy(ok, "must not raise when nothing is installed")
  eq(found, nil, "nothing reachable gives nil")
end)

-- ── util: limits, safe_setup, quotes ─────────────────────────────────────────

case("limits: the size label follows vim.g.large_file_bytes", function()
  local limits = require("util.limits")
  local saved = vim.g.large_file_bytes
  vim.g.large_file_bytes = 2 * 1024 * 1024
  eq(limits.large_file_bytes(), 2 * 1024 * 1024, "bytes come from the flag")
  eq(limits.large_file_label(), "2 MB", "whole megabytes read as MB")
  vim.g.large_file_bytes = 500 * 1024
  eq(limits.large_file_label(), "500 KB", "smaller sizes read as KB")
  vim.g.large_file_bytes = -1
  truthy(limits.large_file_bytes() >= 1, "an invalid value falls back to a positive default")
  vim.g.large_file_bytes = saved
end)

case("safe_setup: a failing setup returns false and reports once", function()
  local safe = require("util.safe_setup")
  local seen = {}
  local saved_notify = vim.notify
  vim.notify = function(msg)
    seen[#seen + 1] = msg
  end
  local name = "probe-" .. tostring(vim.uv.hrtime())
  eq(safe.run(name, function() end), true, "a clean setup returns true")
  eq(
    safe.run(name .. "-bad", function()
      error("boom")
    end, "run :Lazy"),
    false,
    "a failing setup returns false"
  )
  safe.run(name .. "-bad", function()
    error("boom again")
  end)
  vim.notify = saved_notify
  eq(#seen, 1, "a second failure for the same name is not reported again")
  truthy(seen[1]:find("fix: run :Lazy", 1, true) ~= nil, "the fix hint is included")
end)

case("quotes: formatted adds the author unless the quote is anonymous", function()
  local quotes = require("util.quotes")
  eq(
    quotes.formatted({ text = "Keep it simple.", author = "Anon", category = "craft" }),
    "Keep it simple.\n— Anon",
    "named author is appended"
  )
  eq(
    quotes.formatted({ text = "Ship it.", author = "anonymous", category = "craft" }),
    "Ship it.",
    "anonymous is omitted"
  )
end)

case("quotes: random honours the category and falls back for an unknown one", function()
  local quotes = require("util.quotes")
  for _ = 1, 20 do
    eq(quotes.random("systems").category, "systems", "a category filter is respected")
  end
  eq(quotes.random("no-such-category"), quotes.quotes[1], "an unknown category falls back to the first quote")
end)

case("quotes: session returns the stored quote once one is set", function()
  local quotes = require("util.quotes")
  local saved = vim.g.nvim_session_quote_text
  vim.g.nvim_session_quote_text = "stored"
  vim.g.nvim_session_quote_author = "Test"
  vim.g.nvim_session_quote_category = nil
  local q = quotes.session()
  eq(q.text, "stored", "the stored text is reused")
  eq(q.category, "craft", "a missing category defaults to craft")
  vim.g.nvim_session_quote_text = saved
end)

-- ── lang/web: tsconfig lookup and barrel lists ──────────────────────────────

case("ts barrel_lines exports source files only, once per stem, sorted", function()
  local ts = require("lang.web.ts_helpers")
  local dir = tmpdir("barrel")
  for _, name in ipairs({
    "b.tsx",
    "a.ts",
    "a.tsx",
    "index.ts",
    "c.test.ts",
    "d.spec.tsx",
    "e.stories.ts",
    "types.d.ts",
    "readme.md",
  }) do
    touch(dir .. "/" .. name)
  end
  eq(ts.barrel_lines(dir), { 'export * from "./a";', 'export * from "./b";' }, "barrel lines")
end)

case("ts find_tsconfig prefers tsconfig.json and returns nil when there is none", function()
  local ts = require("lang.web.ts_helpers")
  local proj = tmpdir("tsconfig-find")
  eq(ts.find_tsconfig(proj), nil, "empty directory has no tsconfig")
  touch(proj .. "/tsconfig.app.json")
  eq(ts.find_tsconfig(proj), proj .. "/tsconfig.app.json", "a candidate is found")
  touch(proj .. "/tsconfig.json")
  eq(ts.find_tsconfig(proj), proj .. "/tsconfig.json", "tsconfig.json wins over the others")
end)

case("ts load_tsconfig merges a relative extends, child values winning", function()
  local ts = require("lang.web.ts_helpers")
  local proj = tmpdir("tsconfig-extends")
  vim.fn.writefile({ '{ "compilerOptions": { "strict": true, "target": "ES2020" } }' }, proj .. "/tsconfig.base.json")
  vim.fn.writefile(
    { '{ "extends": "./tsconfig.base", "compilerOptions": { "target": "ES2022" } }' },
    proj .. "/tsconfig.json"
  )
  local cfg = ts.load_tsconfig(proj .. "/tsconfig.json")
  eq(cfg.compilerOptions.strict, true, "inherited option is merged in")
  eq(cfg.compilerOptions.target, "ES2022", "the child's own value is kept")
end)

case("ts load_tsconfig skips a package extends and a child that sets paths", function()
  local ts = require("lang.web.ts_helpers")
  local proj = tmpdir("tsconfig-skip")
  vim.fn.writefile({ '{ "compilerOptions": { "strict": true } }' }, proj .. "/tsconfig.base.json")
  vim.fn.writefile({ '{ "extends": "@tsconfig/node20/tsconfig.json" }' }, proj .. "/pkg.json")
  eq(ts.load_tsconfig(proj .. "/pkg.json").compilerOptions, nil, "a package extends is not followed")
  vim.fn.writefile(
    { '{ "extends": "./tsconfig.base.json", "compilerOptions": { "paths": { "@/*": ["src/*"] } } }' },
    proj .. "/paths.json"
  )
  eq(
    ts.load_tsconfig(proj .. "/paths.json").compilerOptions.strict,
    nil,
    "a child with paths keeps its own options only"
  )
end)

-- ── toolchain.treesitter ─────────────────────────────────────────────────────

case("treesitter: bundled parsers load, unknown names do not", function()
  local ts = require("toolchain.treesitter")
  truthy(ts.parser_available("lua"), "lua ships with Neovim 0.13")
  eq(ts.parser_available("no_such_language_xyz"), false, "an unknown language is not available")
end)

case("treesitter: disabled_reason names the rule that applies", function()
  local ts = require("toolchain.treesitter")
  local buf = vim.api.nvim_create_buf(false, true)
  eq(ts.disabled_reason(buf, "lua"), nil, "nothing rules out a fresh buffer")
  local saved = vim.g.ts_disable
  vim.g.ts_disable = { "lua" }
  eq(ts.disabled_reason(buf, "lua"), "disabled by the ts_disable flag", "the flag wins")
  vim.g.ts_disable = saved
  vim.b[buf].large_file = true
  eq(ts.disabled_reason(buf, "lua"), "large file", "large files are off")
  vim.b[buf].large_file = nil
  vim.b[buf].ts_disabled_lua = true
  eq(ts.disabled_reason(buf, "lua"), "toggled off for this buffer", "the per-buffer toggle is respected")
  vim.api.nvim_buf_delete(buf, { force = true })
end)


-- ── report ────────────────────────────────────────────────────────────────────

print(("tests: %d passed, %d failed"):format(results.passed, #results.failed))
if #results.failed > 0 then
  for _, f in ipairs(results.failed) do
    print("FAIL " .. f)
  end
  os.exit(1)
end
