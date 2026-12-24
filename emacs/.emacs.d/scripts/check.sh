#!/bin/sh
# scripts/check.sh: the single gate for local work and CI.
#
#   1. byte-compile every module.  Modules without packages are strict: any
#      warning is an error.  Modules that use packages are compiled with
#      test/compile-stubs.el, and warnings about package-provided symbols are
#      suppressed, since those cannot be resolved without the packages.
#   2. run the ERT suites (network tests run only when EMACSPIRE_NETWORK_TESTS is set)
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
load_path="-L lisp/kernel -L lisp/util -L lisp/ui -L lisp/editing -L lisp/completion -L lisp/tools -L lisp/lang -L lisp/keys -L lisp/diagnostics"

echo "==> 1/4 byte-compiling lisp/"
strict=$(grep -L '(use-package ' $(find lisp -name '*.el') || true)
relaxed=$(grep -l '(use-package ' $(find lisp -name '*.el') || true)
# shellcheck disable=SC2086
"$emacs" -Q --batch $load_path \
  --eval '(setq byte-compile-error-on-warn t)' \
  -f batch-byte-compile $strict
# shellcheck disable=SC2086
"$emacs" -Q --batch $load_path -l test/compile-stubs.el \
  --eval '(setq byte-compile-error-on-warn t byte-compile-warnings (quote (not unresolved free-vars)))' \
  -f batch-byte-compile $relaxed
find lisp -name '*.elc' -delete

echo "==> 2/4 running tests"
"$emacs" -Q --batch \
  -l test/emacspire-test-helper.el \
  -l test/emacspire-kernel-test.el \
  -l test/emacspire-config-test.el \
  -l test/emacspire-safety-test.el \
  -l test/emacspire-modules-test.el \
  -l test/emacspire-batch2-test.el \
  -l test/emacspire-lang-test.el \
  -l test/emacspire-diagnostics-test.el \
  -l test/emacspire-calibration-test.el \
  -l test/emacspire-modes-test.el \
  -l test/emacspire-audit-test.el \
  -l test/emacspire-bootstrap-test.el \
  -l test/emacspire-devops-test.el \
  -l test/emacspire-git-test.el \
  -l test/emacspire-format-test.el \
  -l test/emacspire-hooks-test.el \
  -f ert-run-tests-batch-and-exit

echo "==> 3/4 validating config.yml"
"$emacs" -Q --batch -L lisp/kernel -l lisp/kernel/emacspire-config.el --eval "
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
