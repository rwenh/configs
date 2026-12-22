#!/usr/bin/env bash
# scripts/runtime.sh — run the headless runtime probes against this config. The first run restores the locked
# plugins into a private data directory, so it needs network access. A probe whose tool is not installed is
# SKIPPED; any probe that reports FAIL makes this script exit non-zero.

set -u
ROOT="$(cd "$(dirname "$0")/.." && pwd)"
NVIM="${NVIM:-nvim}"
WORK="${RUNTIME_WORK:-${TMPDIR:-/tmp}/nvim-runtime}"

mkdir -p "$WORK/config" "$WORK/state" "$WORK/cache"
ln -sfn "$ROOT" "$WORK/config/nvim"
export XDG_CONFIG_HOME="$WORK/config"
export XDG_DATA_HOME="${RUNTIME_DATA:-$WORK/data}"
export XDG_STATE_HOME="$WORK/state"
export XDG_CACHE_HOME="$WORK/cache"

if [ ! -d "$XDG_DATA_HOME/nvim/lazy/lazy.nvim" ]; then
  echo "[runtime] first run: restoring locked plugins into $XDG_DATA_HOME ..."
  "$NVIM" --headless "+Lazy! restore" +qa >"$WORK/restore.log" 2>&1
fi

failed=0

smoke() {
  if timeout 300 "$NVIM" --headless -u "$ROOT/scripts/startup_smoke.lua" >"$WORK/smoke.log" 2>&1; then
    echo "[PASS] startup smoke (all plugin specs register)"
  else
    echo "[FAIL] startup smoke (see $WORK/smoke.log)"
    failed=1
  fi
}

probe() {
  local name=$1
  shift
  local out="$WORK/$name.out"
  rm -f "$out"
  # The trailing qa! makes sure a probe that hits a Lua error still exits instead of waiting.
  PROBE_OUT="$out" timeout 400 "$NVIM" --headless "$@" -c "qa!" >"$WORK/$name.log" 2>&1
  local status="FAIL"
  local result
  result="$(grep '^RESULT ' "$out" 2>/dev/null | tail -1)"
  case "$result" in
    "RESULT PASS") status="PASS" ;;
    "RESULT SKIP") status="SKIP" ;;
  esac
  echo "[$status] $name"
  if [ -f "$out" ]; then
    grep -v '^RESULT ' "$out" | sed 's/^/    /'
  else
    echo "    no result file; see $WORK/$name.log"
  fi
  [ "$status" = "FAIL" ] && failed=1
}

smoke
# kulala.nvim asks for a license token with inputsecret() when the tree-sitter CLI is present. Headless runs have no
# terminal, so the prompt would loop. A placeholder token stops the prompt; kulala's own download then fails harmlessly.
export KULALA_CORE_LICENSE_TOKEN="${KULALA_CORE_LICENSE_TOKEN:-runtime-probe}"
probe lsp -c "lua dofile('$ROOT/scripts/runtime/lsp_probe.lua')"
probe format -c "lua dofile('$ROOT/scripts/runtime/format_probe.lua')"
probe matchup -c "lua dofile('$ROOT/scripts/runtime/matchup_probe.lua')"
probe treesitter -c "lua dofile('$ROOT/scripts/runtime/treesitter_probe.lua')"
probe keymaps --cmd "lua dofile('$ROOT/scripts/runtime/keymap_hook.lua')" \
  -c "lua dofile('$ROOT/scripts/runtime/keymap_trace.lua')"

if [ "$failed" -eq 0 ]; then
  echo "runtime: no failures"
else
  echo "runtime: at least one probe failed"
fi
exit "$failed"
