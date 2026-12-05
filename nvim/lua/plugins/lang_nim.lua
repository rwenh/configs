-- lua/plugins/lang_nim.lua — Nim: compile and run a file with `nim c -r`.
local rt = require("util.runner")
rt.register("nim", { run = rt.interpreted("nim", "https://nim-lang.org/install.html", "c -r") })

return {}
