#!/bin/sh
# scripts/check.sh: the single gate for local work and CI.
#
#   1. byte-compile every module.  Modules without packages are strict: any
#      warning is an error.  Modules that use packages are compiled with
#      test/compile-stubs.el, and warnings about package-provided symbols are
#      suppressed, since those cannot be resolved without the packages.
#   2. run the ERT suites (network tests run only when EMACSPIRE_NETWORK_TESTS is set;
#      real-tool tests, which run an installed spell checker, only when
#      EMACSPIRE_REAL_TOOL_TESTS is set, and then fail rather than skip if it is missing)
#   3. validate the shipped config.yml against the schema
#   4. boot init.el in safe mode, and check that docs/KEYS.md matches the registry
#   5. with EMACSPIRE_NETWORK_TESTS set: bootstrap straight.el from an empty
#      folder, boot with packages installed, then compile every module with
#      full warnings against those packages (no suppressed warnings)
#
# Usage: scripts/check.sh            (EMACS=/path/to/emacs to choose a binary)

set -eu

root=$(cd "$(dirname "$0")/.." && pwd)
cd "$root"
emacs=${EMACS:-emacs}
load_path="-L emacspire/kernel -L emacspire/core -L emacspire/ui -L emacspire/editing -L emacspire/completion -L emacspire/ide -L emacspire/tools -L emacspire/workflows -L emacspire/languages -L emacspire/keys -L emacspire/inspect"

echo "==> 1/4 byte-compiling emacspire/"
strict=$(grep -L '(use-package ' $(find emacspire -name '*.el') || true)
relaxed=$(grep -l '(use-package ' $(find emacspire -name '*.el') || true)
# shellcheck disable=SC2086
"$emacs" -Q --batch $load_path \
  --eval '(setq byte-compile-error-on-warn t)' \
  -f batch-byte-compile $strict
# shellcheck disable=SC2086
"$emacs" -Q --batch $load_path -l test/compile-stubs.el \
  --eval '(setq byte-compile-error-on-warn t byte-compile-warnings (quote (not unresolved free-vars)))' \
  -f batch-byte-compile $relaxed
find emacspire -name '*.elc' -delete

echo "==> 2/4 running tests"
# Every test file matching the pattern runs, so a new file cannot be left out.
set --
for file in test/emacspire-*-test.el; do
  [ -e "$file" ] || continue
  set -- "$@" -l "$file"
done
[ "$#" -gt 0 ] || { echo "no test files found" >&2; exit 1; }
"$emacs" -Q --batch -l test/emacspire-test-helper.el "$@" -f ert-run-tests-batch-and-exit

echo "==> 3/4 validating config.yml"
"$emacs" -Q --batch -L emacspire/kernel -l emacspire/kernel/emacspire-config.el --eval "
(let ((problems (emacspire-config-validate \"config.yml\")))
  (dolist (problem problems) (message \"config.yml: %s\" problem))
  (when problems (kill-emacs 1)))"

echo "==> 4/4 safe-mode boot, and docs/KEYS.md is current"
EMACSPIRE_SAFE=1 "$emacs" -Q --batch \
  --eval "(setq user-emacs-directory \"$root/\")" \
  -l early-init.el -l init.el \
  --eval '(unless emacspire-safe-mode (error "safe mode was not entered"))'
generated=$(mktemp)
./scripts/gen-keys.sh "$generated"
if ! diff -u docs/KEYS.md "$generated"; then
  echo "docs/KEYS.md is stale: run scripts/gen-keys.sh docs/KEYS.md" >&2
  exit 1
fi
rm -f "$generated"

if [ -n "${EMACSPIRE_NETWORK_TESTS:-}" ]; then
  echo "==> 5/5 bootstrap from an empty folder, full boot, full-warning compile"
  ./scripts/bootstrap-check.sh
  ./scripts/boot-check.sh
  ./scripts/compile-check.sh
fi

echo "all checks passed"
