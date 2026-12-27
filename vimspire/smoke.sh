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
# Keep this file in the vimspire folder, beside .vimrc, before.vim and after.vim.
# Usage: ./smoke.sh [path/to/.vimrc]
#        bash /path/to/vimspire/smoke.sh      (works from any directory)
set -u

here=$(cd "$(dirname "$0")" && pwd)
vimrc=${1:-$here/.vimrc}

# Preflight: stop with a clear message before anything is created or changed.
for hook in before.vim after.vim; do
  if [ ! -f "$here/$hook" ]; then
    echo "smoke: cannot find $hook in $here" >&2
    echo "smoke: keep smoke.sh beside .vimrc, before.vim and after.vim" >&2
    exit 2
  fi
done
if [ ! -f "$vimrc" ]; then
  echo "smoke: no vimrc at $vimrc" >&2
  exit 2
fi
for tool in vim git curl; do
  if ! command -v "$tool" >/dev/null 2>&1; then
    echo "smoke: $tool is not installed" >&2
    exit 2
  fi
done
vim_ver=$(vim --version 2>/dev/null | sed -n '1s/.*IMproved \([0-9][0-9]*\.[0-9][0-9]*\).*/\1/p')
if ! awk -v v="$vim_ver" 'BEGIN { split(v, a, "."); exit !(a[1] > 8 || (a[1] == 8 && a[2] >= 2)) }'; then
  echo "smoke: Vim 8.2 or newer is needed (found: ${vim_ver:-none})" >&2
  exit 2
fi

printf 'info  %s\n' "$(vim --version | head -n 1)"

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

# 1. vim-plug, at the commit the vimrc pins, then the declared plugins.
#    The pin is read from the vimrc so the two cannot drift apart.
pin=$(grep -o 'vim-plug/[0-9a-f]\{40\}' "$vimrc" | head -1 | cut -d/ -f2)
if [ -z "$pin" ]; then
  fail "no vim-plug commit pin found in $vimrc"
  exit 1
fi
git clone -q https://github.com/junegunn/vim-plug "$work/vp" \
  && git -C "$work/vp" checkout -q "$pin" \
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
# :messages can begin with a line of Vim's own text ("Messages maintainer: ...").
# That line is ignored, and so is anything a plain Vim start (-u NONE) prints.
# Only the lines that the vimrc or its plugins add are counted.
cat > "$work/plain.vim" <<'VIMEOF'
call writefile(split(execute('messages'), "\n"), $WORK . '/plain.txt')
VIMEOF
: > "$work/plain.txt"
vim -es -i NONE -u NONE -c "source $work/plain.vim" -c 'qa!' >/dev/null 2>&1
vimrun -c "source $work/startup.vim" -c 'qa!'
if [ ! -f "$work/startup.txt" ]; then
  fail "startup probe did not run (the vimrc raised an error at startup)"
else
  extra=$(grep -v '^Messages maintainer: ' "$work/startup.txt" | grep -vxF -f "$work/plain.txt" | grep -v '^os=\|^ctx_' | grep . || true)
  if [ -n "$extra" ]; then
    fail "startup printed messages that a plain Vim start does not:"
    printf '%s\n' "$extra" | sed 's/^/        /'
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
  # WORK and HOME go on the command line: a tmux server that is already running
  # does not pass this script's environment to new sessions.
  tmux new-session -d -s "$session" -x 120 -y 40 "env WORK=$work HOME=$HOME vim -u $HOME/.vimrc $work/big.py"
  sleep 5
  send() { tmux send-keys -t "$session" -l "$1"; tmux send-keys -t "$session" Enter; }
  # Wait up to 10 s for the probe file, instead of a fixed sleep after each key.
  probe() {
    rm -f "$work/ctx.txt"
    send ":source $work/ctx.vim"
    for _ in $(seq 1 10); do
      [ -s "$work/ctx.txt" ] && break
      sleep 1
    done
    tr '\n' ' ' 2>/dev/null < "$work/ctx.txt"
  }
  # On first start coc may open a "[Coc Extensions]" window and take focus, so
  # move to the window that shows the big buffer before the first probe.
  send ":call win_gotoid(bufwinid('big.py'))"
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
