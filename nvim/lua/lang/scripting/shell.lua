-- lua/lang/scripting/shell.lua — shell scripts: run with bash, and run a selection through bash.
local rt = require("toolchain.runner")
for _, ft in ipairs({ "sh", "bash" }) do
  rt.register(ft, { ext = "sh", run = rt.interpreted("bash", nil), selection = rt.selection_of({ "bash" }) })
end

return {}
