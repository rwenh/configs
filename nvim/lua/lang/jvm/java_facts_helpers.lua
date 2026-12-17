-- lua/lang/jvm/java_facts_helpers.lua — what the Java setup can see on this machine: the JDK version, the jdtls
-- layout, its debug and test bundles, and the problems it reports. Moved out of lang/jvm/java.lua without change;
-- java.lua re-binds the names it uses.

local send_notice = require("util.notify").send
local cache = require("util.cache")
local jvm = require("lang.jvm.jvm_helpers")
local platform = require("toolchain.platform")
local flags = require("core.flags")

local MIN_JAVA = 17
local JAVA_TTL_S = 600
local BUNDLE_TTL_S = 60
local ERROR, WARN, INFO = vim.log.levels.ERROR, vim.log.levels.WARN, vim.log.levels.INFO

---@param name string
---@param min  integer
---@return integer
local function int_flag(name, min)
  return math.floor(flags.at_least(name, min))
end

-- ── Facts ─────────────────────────────────────────────────────────────────────

local _java = cache.new({ name = "java.version", ttl = JAVA_TTL_S })

---@return integer|nil
local function java_major()
  local hit, major = _java:lookup("major")
  if hit then
    return major
  end

  if vim.fn.executable("java") == 1 then
    -- expected: java may not be installed, and the report then shows no JDK
    local ok, res = pcall(function()
      return vim.system({ "java", "-version" }, { text = true, timeout = 5000 }):wait()
    end)
    if ok and res then
      -- `java -version` writes to stderr. "1.8.0" is Java 8; "17.0.2" is Java 17.
      local text = (res.stderr or "") .. (res.stdout or "")
      major = tonumber(text:match('version "1%.(%d+)') or text:match('version "(%d+)'))
    end
  end

  _java:set("major", major)
  return major
end

---@param cb fun(major: integer|nil)  runs on the main loop
local function java_major_async(cb)
  local hit, major = _java:lookup("major")
  if hit then
    return vim.schedule(function()
      cb(major)
    end)
  end

  if vim.fn.executable("java") ~= 1 then
    _java:set("major", nil)
    return vim.schedule(function()
      cb(nil)
    end)
  end

  vim.system({ "java", "-version" }, { text = true, timeout = 5000 }, function(res)
    local text = (res.stderr or "") .. (res.stdout or "")
    local found = tonumber(text:match('version "1%.(%d+)') or text:match('version "(%d+)'))
    _java:set("major", found)
    vim.schedule(function()
      cb(found)
    end)
  end)
end

---@return { root: string, launcher: string|nil, config_dir: string }
local function jdtls_layout()
  local root = require("toolchain.mason").pkg("jdtls")
  local launcher = vim.fn.glob(root .. "/plugins/org.eclipse.equinox.launcher_*.jar", false, true)[1]
  local os_name = (vim.uv.os_uname() or {}).sysname or "Linux"
  local flavour = os_name:find("Windows") and "config_win" or (os_name == "Darwin" and "config_mac" or "config_linux")
  return { root = root, launcher = launcher, config_dir = root .. "/" .. flavour }
end

local _bundles = cache.new({ name = "java.bundles", ttl = BUNDLE_TTL_S })

---@return { debug: string[], test: string[] }
local function bundles()
  local hit, cached = _bundles:lookup("bundles")
  if hit then
    return cached
  end

  local mason = require("toolchain.mason")
  local value = {
    debug = vim.fn.glob(
      mason.pkg("java-debug-adapter") .. "/extension/server/com.microsoft.java.debug.plugin-*.jar",
      false,
      true
    ),
    test = jvm.filter_test_bundles(vim.fn.glob(mason.pkg("java-test") .. "/extension/server/*.jar", false, true)),
  }
  _bundles:set("bundles", value)
  return value
end

---@param major integer|nil
---@return table
local function facts(major)
  local b = bundles()
  return {
    java = vim.fn.executable("java") == 1,
    javac = vim.fn.executable("javac") == 1,
    major = major,
    jdtls = jdtls_layout(),
    debug = b.debug,
    test = b.test,
  }
end

---@param f table
---@return { level: integer, msg: string }[]
local function problems(f)
  local out = {}
  local function add(level, msg)
    out[#out + 1] = { level = level, msg = msg }
  end

  if not f.java then
    add(ERROR, "java is not on PATH. Install a JDK " .. MIN_JAVA .. "+: " .. platform.install_hint("java"))
  elseif not f.major then
    add(WARN, "could not read a version from `java -version`; jdtls may fail to start")
  elseif f.major < MIN_JAVA then
    add(ERROR, string.format("java %d is too old for jdtls (needs %d+). Install a newer JDK.", f.major, MIN_JAVA))
  end

  if f.java and not f.javac then
    add(WARN, "javac not found: jdtls needs a JDK, not a JRE. Install: " .. platform.install_hint("javac"))
  end
  if not f.jdtls.launcher then
    add(ERROR, "jdtls is not installed. Run: :MasonInstall jdtls")
  elseif vim.fn.isdirectory(f.jdtls.config_dir) ~= 1 then
    add(ERROR, "jdtls has no config directory for this OS: " .. f.jdtls.config_dir .. "\nRun: :MasonInstall jdtls")
  end
  if #f.debug == 0 then
    add(
      WARN,
      "java-debug-adapter is not installed, so Java debugging is unavailable. Run: :MasonInstall java-debug-adapter"
    )
  end
  if #f.test == 0 then
    add(
      INFO,
      "java-test is not installed, so <leader>jvt and <leader>jvn are unavailable. Run: :MasonInstall java-test"
    )
  end

  return out
end

-- Messages shown on the previous check. Only new ones are notified, so every attach stays quiet.
---@type table<string, true>
local _shown = {}

--- Notify on the transition into each problem. Returns true when a blocking problem is present.
---@param list { level: integer, msg: string }[]
---@return boolean blocking
local function report(list)
  local now, blocking = {}, false
  for _, p in ipairs(list) do
    now[p.msg] = true
    if p.level == ERROR then
      blocking = true
    end
    if not _shown[p.msg] then
      send_notice("java", p.msg, p.level)
    end
  end
  _shown = now
  return blocking
end

---@param root string
---@return string
local function workspace_for(root)
  return vim.fn.stdpath("data") .. "/jdtls-workspace/" .. vim.fn.sha256(root)
end

-- The names java.lua re-binds.
local M = {}
M.ERROR = ERROR
M.WARN = WARN
M.INFO = INFO
M.int_flag = int_flag
M.java_major = java_major
M.java_major_async = java_major_async
M.facts = facts
M.problems = problems
M.report = report
M.workspace_for = workspace_for

return M
