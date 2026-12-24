#!/bin/sh
# scripts/boot-check.sh: boot the whole configuration with packages installed.
#
#   1. install: the first boot installs what the configuration needs.  It must
#      finish with no module failures and no runtime errors.
#   2. budget: a second boot, with everything installed, must start within
#      EMACSPIRE_BOOT_BUDGET seconds (default 2.0).  The first boot pays for the
#      installation, so the budget measures only what every later start costs.
#
# It needs the network, because straight.el installs the packages.  CI runs it
# with EMACSPIRE_NETWORK_TESTS=1.

set -eu

root=$(cd "$(dirname "$0")/.." && pwd)
cd "$root"
emacs=${EMACS:-emacs}
budget=${EMACSPIRE_BOOT_BUDGET:-2.0}

boot() {
  "$emacs" -Q --batch \
    --eval "(setq user-emacs-directory \"$root/\")" \
    -l early-init.el -l init.el \
    --eval '(progn
              (run-hooks (quote emacs-startup-hook))
              (dolist (entry emacspire-module-errors)
                (message "BOOT-CHECK module failed: %s: %s" (car entry) (cdr entry)))
              (dolist (entry emacspire-runtime-errors)
                (message "BOOT-CHECK runtime error: [%s] %s" (car entry) (cdr entry)))
              (unless emacspire-packages-ready
                (error "BOOT-CHECK packages were not ready"))
              (when (or emacspire-module-errors emacspire-runtime-errors)
                (kill-emacs 1))
              (message "BOOT-CHECK ok: %s" (emacspire-health-summary)))' 2>&1
}

echo "==> install boot"
boot > /dev/null
echo "==> measured boot (budget ${budget}s)"
output=$(boot)
echo "$output" | grep "BOOT-CHECK" || true
# A warning at startup is a defect, even when the boot itself succeeds.
if echo "$output" | grep -q "Warning ("; then
  echo "BOOT-CHECK unexpected warning at startup:" >&2
  echo "$output" | grep "Warning (" >&2
  exit 1
fi
seconds=$(echo "$output" | sed -n 's/.*Lisp init \([0-9.]*\)s.*/\1/p' | tail -1)
if [ -z "$seconds" ]; then
  echo "BOOT-CHECK could not read the start time" >&2
  exit 1
fi
if ! awk -v s="$seconds" -v b="$budget" 'BEGIN { exit !(s + 0 <= b + 0) }'; then
  echo "BOOT-CHECK over budget: started in ${seconds}s, budget ${budget}s" >&2
  exit 1
fi
echo "BOOT-CHECK within budget: ${seconds}s (budget ${budget}s)"
