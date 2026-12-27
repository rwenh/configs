#!/bin/sh
# scripts/compile-check.sh: byte-compile every module with full warnings, after a
# boot with the packages installed.  Only then are the symbols that packages
# provide known to the compiler, so this check does not need the reduced warning
# set that check.sh uses for package modules.  It needs the network, because the
# packages must be installed.  CI runs it after boot-check.sh.

set -eu

root=$(cd "$(dirname "$0")/.." && pwd)
cd "$root"
emacs=${EMACS:-emacs}

"$emacs" -Q --batch \
  --eval "(setq user-emacs-directory \"$root/\")" \
  -l early-init.el -l init.el \
  --eval '(let ((failed nil))
            (setq byte-compile-error-on-warn t)
            (dolist (file (directory-files-recursively
                           (expand-file-name "emacspire" user-emacs-directory) "\\.el$"))
              (unless (byte-compile-file file)
                (push file failed)))
            (dolist (file failed)
              (message "COMPILE-CHECK failed: %s" file))
            (kill-emacs (if failed 1 0)))'
status=$?
find emacspire -name '*.elc' -delete
if [ "$status" -ne 0 ]; then
  echo "COMPILE-CHECK found warnings or errors" >&2
  exit 1
fi
echo "COMPILE-CHECK ok: every module compiles with full warnings"
