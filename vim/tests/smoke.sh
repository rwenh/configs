#!/usr/bin/env bash
# Smoke test for vimspire. Builds a throwaway HOME, installs the plugins the
# vimrc declares, and checks:
#   - startup prints no messages, and :Vimspire doctor reports every plugin
#     installed and no key declared twice
#   - context.vim reads the blacklists the vimrc sets (fern, terminal)
#   - sticky context is off in a big buffer and back on in a small one
#     (needs tmux; skipped without it)
# Needs network (for git clone and :PlugInstall), git, curl and Vim 8.2+.
#
# Usage: tests/smoke.sh [path/to/.vimrc]
set -u

here=$(cd "$(dirname "$0")/.." && pwd)
vimrc=${1:-$here/.vimrc}
work=$(mktemp -d)
session="vimspire-smoke-$$"
export WORK=$work
export HOME=$work/home
cleanup() { tmux kill-session -t "$session" 2>/dev/null; rm -rf "$work"; }
trap cleanup EXIT

mkdir -p "$HOME/.vim/local" "$HOME/.vim/autoload"
cp "$vimrc" "$HOME/.vimrc"
cp "$here/before.vim" "$here/after.vim" "$HOME/.vim/local/"

fails=0
pass() { printf 'ok    %s\n' "$1"; }
fail() { printf 'FAIL  %s\n' "$1"; fails=$((fails + 1)); }
vimrun() { vim -es -i NONE -u "$HOME/.vimrc" "$@" >/dev/null 2>&1; }

# 1. vim-plug, at the commit the vimrc pins, then the declared plugins
git clone -q https://github.com/junegunn/vim-plug "$work/vp" \
  && git -C "$work/vp" checkout -q 4c4e56b5f7384369927a075804b6a17de7644edd \
  && cp "$work/vp/plug.vim" "$HOME/.vim/autoload/plug.vim" \
  || { fail "fetch vim-plug"; exit 1; }
vimrun -c 'PlugInstall --sync' -c 'qa!'

# 2. startup output, and the values the checks below need
cat > "$work/startup.vim" <<'VIMEOF'
let s:bl = get(get(g:, 'context', {}), 'filetype_blacklist', {})
let s:tl = get(get(g:, 'context', {}), 'buftype_blacklist', {})
call writefile(split(execute('messages'), "\n") + [
  \ 'os=' . get(g:, 'vimspire_os', 'unset'),
  \ 'ctx_fern=' . (has_key(s:bl, 'fern') ? 1 : 0),
  \ 'ctx_terminal=' . (has_key(s:tl, 'terminal') ? 1 : 0)],
  \ $WORK . '/startup.txt')
VIMEOF
vimrun -c "source $work/startup.vim" -c 'qa!'
if [ ! -f "$work/startup.txt" ]; then
  fail "startup probe did not run (the vimrc raised an error at startup)"
else
  if grep -v '^os=\|^ctx_' "$work/startup.txt" | grep -q .; then
    fail "startup printed messages: $(grep -v '^os=\|^ctx_' "$work/startup.txt" | head -1)"
  else
    pass "startup prints no messages"
  fi
  if grep -q '^os=\(linux\|wsl\|macos\|other\)$' "$work/startup.txt"; then
    pass "platform detected"
  else
    fail "platform not detected"
  fi
fi

# 3. doctor: every declared plugin installed, no duplicate keys
vimrun -c 'Vimspire doctor' -c "call writefile(getline(1,'\$'), '$work/doctor.txt')" -c 'qa!'
if grep -q 'every declared plugin is installed' "$work/doctor.txt" 2>/dev/null; then
  pass "all declared plugins installed"
else
  fail "some declared plugins are missing (see :Vimspire doctor)"
fi
if grep -q 'declared twice' "$work/doctor.txt" 2>/dev/null; then
  fail "a key is declared twice"
else
  pass "no key declared twice"
fi

# 4. context.vim reads the blacklists the vimrc sets
if [ -f "$work/startup.txt" ]; then
  if grep -q '^ctx_fern=1$' "$work/startup.txt"; then
    pass "context.vim reads g:context_filetype_blacklist"
  else
    fail "context.vim ignores g:context_filetype_blacklist"
  fi
  if grep -q '^ctx_terminal=1$' "$work/startup.txt"; then
    pass "context.vim reads g:context_buftype_blacklist"
  else
    fail "context.vim ignores g:context_buftype_blacklist"
  fi
fi

# 5. sticky context in a big buffer (tmux only)
if ! command -v tmux >/dev/null 2>&1; then
  printf 'skip  sticky-context check: tmux not found\n'
else
  awk 'BEGIN { for (i = 0; i < 40000; i++) printf "def f%d(a):  return a  # filler line\n", i }' > "$work/big.py"
  printf 'x = 1\n' > "$work/small.py"
  cat > "$work/ctx.vim" <<'VIMEOF'
call writefile(['big=' . get(b:, 'vimspire_big', 0), 'active=' . context#util#active()], $WORK . '/ctx.txt')
VIMEOF
  send() { tmux send-keys -t "$session" -l "$1"; tmux send-keys -t "$session" Enter; sleep 1; }
  probe() { rm -f "$work/ctx.txt"; send ":source $work/ctx.vim"; tr '\n' ' ' < "$work/ctx.txt" 2>/dev/null; }
  tmux new-session -d -s "$session" -x 120 -y 40 "HOME=$HOME vim -u $HOME/.vimrc $work/big.py"
  sleep 5
  send ':1wincmd w'
  got=$(probe)
  if [ "$got" = 'big=1 active=0 ' ]; then
    pass "big buffer at startup: sticky context off"
  else
    fail "big buffer at startup: expected 'big=1 active=0', got '$got'"
  fi
  send ":e $work/small.py"
  got=$(probe)
  if [ "$got" = 'big=0 active=1 ' ]; then
    pass "small buffer in the same window: sticky context on"
  else
    fail "small buffer: expected 'big=0 active=1', got '$got'"
  fi
fi

echo
if [ "$fails" -eq 0 ]; then echo "all checks passed"; else echo "$fails check(s) failed"; fi
[ "$fails" -eq 0 ]
