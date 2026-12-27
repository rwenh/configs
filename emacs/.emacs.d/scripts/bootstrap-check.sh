#!/bin/sh
# scripts/bootstrap-check.sh: start from an empty folder, clone straight.el at the
# pinned commit, and check that the bootstrap ends ready.  This is the first run
# on a new machine, so it is checked in a clean folder rather than in the
# repository's own straight/ folder.  Needs the network; CI runs it in the
# network job.

set -eu

root=$(cd "$(dirname "$0")/.." && pwd)
cd "$root"
emacs=${EMACS:-emacs}
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT

"$emacs" -Q --batch -L emacspire/kernel \
  --eval "(setq user-emacs-directory \"$work/\")" \
  -l emacspire-kernel -l emacspire-bootstrap \
  --eval '(progn
            (setq straight-initial-recipe-repositories nil)
            (emacspire-bootstrap-ensure)
            (unless (eq emacspire-bootstrap-state (quote ready))
              (message "BOOTSTRAP-CHECK not ready: %S" emacspire-bootstrap-state)
              (kill-emacs 1))
            (message "BOOTSTRAP-CHECK ready from an empty folder"))'
