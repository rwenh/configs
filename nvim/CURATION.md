# Docs curation

Each file has one job. Other files link to it instead of repeating it. README
and KEYMAPS are maintained by hand; the MANIFEST tables are generated from the
code. The code is the source for every fact the docs state.

| File | Job | Source of truth |
|------|-----|-----------------|
| MANIFEST.md | identity, external tools, pinning, project files; the flags and
plugins tables are generated | `lazy-lock.json` (versions), `lua/core/flags.lua`
(flags), `lua/plugins/` and `lua/lang/` (plugins) |
| README.md | what it is, install, first use, layout, verification, design, troubleshooting | the code |
| TESTING.md | what each check and probe proves, what none of them prove, how to run them, the last recorded run | `scripts/check.sh`, `scripts/runtime.sh`, `scripts/runtime/` |
| complexity.md | module sizes, startup time, mapping counts, the split plan
for large modules | the measurements listed in the file; refresh them when they
move |
| KEYMAPS.md | every key, by context | `lua/config/keymaps.lua` and `lua/plugins/` |

## Generated tables

- `scripts/gen_docs.lua` rewrites the two regions of MANIFEST.md between `BEGIN GENERATED` and `END GENERATED` markers. It reads `lua/core/flags.lua` and the plugin spec files, so it runs on a fresh checkout with no install.
- Regenerate after changing a spec or a flag: `nvim --headless -u NONE "+luafile scripts/gen_docs.lua"`.
- Check without writing: `GEN_DOCS=check nvim --headless -u NONE "+luafile scripts/gen_docs.lua"` (exit 1 if stale).
- README and KEYMAPS are still maintained by hand. The generator never writes
them.
- `scripts/check_docs.lua` checks KEYMAPS.md against the bindings and lazy-lock.json against the specs. `scripts/check_graph.lua` checks requires, spec registration and escape hatches. Both run in `scripts/check.sh`.

## Open

- A full docs rewrite is a batch of its own. This batch corrected only the entries it changed.
