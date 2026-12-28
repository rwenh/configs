#!/usr/bin/env bash
# Start each language server for real, open a sample file, and check two things:
# the server attaches, and saving the file runs the formatter.  A language whose
# server is not installed is skipped with a message, so the script can run on a
# machine that has only some of them.  Each language runs in its own Emacs, so a
# slow server cannot delay another.
set -eu

root="$(cd "$(dirname "$0")/.." && pwd)"
emacs_bin="${EMACS:-emacs}"
work="$(mktemp -d)"
trap 'rm -rf "$work"' EXIT

failed=0
check() { # name server file contents want
  local name="$1" server="$2" file="$3" contents="$4" want="$5"
  if ! command -v "$server" >/dev/null 2>&1; then
    echo "SKIP $name: $server is not installed"
    return
  fi
  local dir="$work/$name"
  mkdir -p "$dir"
  (cd "$dir" && git init -q)
  printf '%b' "$contents" > "$dir/$file"
  if "$emacs_bin" -Q --batch \
       --eval "(setq user-emacs-directory \"$root/\")" \
       -l "$root/early-init.el" -l "$root/init.el" \
       -L "$root/scripts" -l language-check \
       --eval "(language-check-run \"$name\" \"$dir/$file\" \"$want\")" \
       > "$work/$name.log" 2>&1; then
    grep "LANGUAGE-CHECK" "$work/$name.log" || echo "PASS $name"
  else
    echo "FAIL $name"
    grep -v "highlight-indent-guides" "$work/$name.log" | tail -5
    failed=1
  fi
}

check python pylsp hello.py 'x  =  1\nprint( "hi" )\n' 'x = 1'
check typescript typescript-language-server hello.ts 'const x  =  1\nconsole.log( x )\n' 'const x = 1;'
check c clangd hello.c 'int main(){int x=1;return x;}\n' 'int x = 1;'
check go gopls hello.go 'package main\nfunc main(){x:=1;_=x}\n' 'x := 1'

exit "$failed"
