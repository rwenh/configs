-- lua/lang/scripting/julia.lua — Julia: run a file or a selection with the julia interpreter.
local rt = require("toolchain.runner")
local hint = "https://julialang.org/downloads/"
rt.register(
  "julia",
  { ext = "jl", run = rt.interpreted("julia", hint), selection = rt.selection_of({ "julia" }, hint) }
)

return {}
