-- lua/lang/compiled/nim.lua — Nim: compile and run a file with `nim c -r`.
local rt = require("toolchain.runner")
rt.register("nim", { run = rt.interpreted("nim", "https://nim-lang.org/install.html", "c -r") })

return {}
