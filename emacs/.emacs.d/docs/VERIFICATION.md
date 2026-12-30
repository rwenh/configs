# Verification of the open items

Each item was run in the build environment, not on a developer's machine. Results
are written as they happened, including the failures.

## 1. Debug adapter: failed to reach a stop

- Language and runtime: Python 3.12.3, debugpy 1.8.23, dap-python through dap-mode.
- Sample: a three-function file, with a breakpoint on the first line of `add`.
- What works: the adapter starts and answers the Debug Adapter Protocol. A client
  that talks to debugpy directly gets the `initialize` and `launch` replies, and the
  debuggee process starts.
- What fails: the dap-mode session stays `pending`. It never reaches the initialised
  state, so no thread stops at the breakpoint, and stepping and variable inspection
  were not reached.
- Cause: not established. dap-python's default debugger is the legacy `ptvsd`; setting
  it to `debugpy` got past the first error, but not past the handshake.
- Next step: pin a dap-mode revision known to work with debugpy 1.8, then repeat the
  session in `emacs --daemon` (batch Emacs could not run the session's event loop).

## 2. Terraform: not run

- The Terraform release host is not reachable from the build environment, and
  `terraform` is not in the system archive, so the official binary could not be
  obtained. Running `terraform version`, `init` and `validate` against a stand-in would
  not verify the binary the setup uses, so none were run.
- To verify on a machine that can reach HashiCorp: in a scratch project with one
  `null_resource`, run `terraform version`, `terraform init` and `terraform validate`.
  Run `terraform apply` only in a disposable environment, after reading the plan.

## 3. Terminal and REST

- eshell: a typed `echo` ran and its output came back. No setup needed.
- vterm: works, after its native module was built. The first-use path does not build
  the module: it needs `cmake`, `libtool-bin` and `libvterm-dev`, and a build step
  that the configuration does not run. Opening vterm first reports that the module is
  not compiled. Also, rebuilding the straight build folder deletes a module copied
  into it, so the module has to be built where straight does not remove it.
- REST: restclient sent a `GET` to a local test endpoint and received `200 OK` with the
  expected body. The endpoint was `python3 -m http.server` on 127.0.0.1, serving one
  file.

## 4. CI lock artifact: not done

- The artifact comes from a successful run of the repository-root workflow, on GitHub.
  This environment cannot reach the repository's CI runs, so the artifact was not
  downloaded and nothing was committed.
- When the artifact is available: check that it is `emacspire.lock.el`, that it holds
  only `(name . commit)` pairs for the installed packages, and that it has no tokens,
  passwords or keys (search for `token`, `password`, `secret`, `key`). Then commit it as
  it is. Do not regenerate or edit it by hand.

## 5. Deferred cleanup

- The pair wrappers and the config schema are unchanged, as asked. Any refactor of them
  should change one thing at a time, with the gate after each change.

## Second round

### Terminal: vterm first use, fixed and verified

- The first-use path now checks what the build needs before it downloads anything:
  `cmake`, `libtoolize`, and the `vterm.h` header. A missing one stops with the install
  line for it. Verified on a machine without `cmake` and `libvterm-dev`: the error
  named both, and no download started.
- The native module is built once, in straight's repository folder, and that folder
  is kept on the load path. A failed build leaves its log at `var/vterm-build.log`.
- Verified from a fresh export of the committed tree, with no packages installed: the
  first use installed vterm, built the module, opened `vterm-mode`, and ran a command.
  After a daemon restart, vterm opened again without a new build.
- Requirements on Debian or Ubuntu: `cmake`, `libtool-bin`, `libvterm-dev`.

### Debug adapter: still does not stop at the breakpoint

- dap-mode 0.8 (the newest release, April 2024), rebuilt through straight: the session
  stays `pending`.
- debugpy 1.6.7 with dap-mode 0.8: also `pending`. So the debugpy version is not the
  cause.
- The debuggee waits at launch, and no `configurationDone` was seen. No thread stops,
  so stepping and variable inspection were not reached.
- debugpy 1.8.23 answers `initialize` and `launch` when a client talks to it directly.
- Not established: where the handshake stops. `dap-print-io` produced no log buffer in
  this run. The next step is a raw client that records the order of `initialized`,
  `launch` and `configurationDone`, then comparing it with dap-mode's sequence.

### Repository archive: verified from a clean extraction

- Extracted over a fresh pull of your `main` (commit 9bc5238), with the old tree
  removed first: the gate passes, 277 tests with none unexpected.
- Your `main` has the workflow at `emacs/.github/workflows/emacspire.yml`. GitHub reads
  workflows only from `<repo root>/.github/workflows/`, so this file will not run. It
  needs moving to the repository root.

### CI lock artifact: blocked

- The GitHub API returned HTTP 403 (rate limit) to this environment. Artifact download
  also needs credentials, and none are available here.
- Nothing was downloaded or committed. Once the workflow runs from the repository root,
  download the `emacspire-lock` artifact from the run in the Actions page, check that it
  holds only `(name . commit)` pairs with no tokens, passwords or keys, and commit it
  unchanged.

### Terraform: still blocked

- The official release host is not reachable from here. Nothing new was run.

## Recalibration pass: lock, debugger and REST

- **Lock covers every package.** The old `lock` recorded only the packages one boot had registered. Measured in a scratch copy with the same installed state: 73 entries. The new `lock` installs every language package and the on-demand packages (dap-mode, restclient, vterm, org-roam) first, then records 110 entries. `bin/emacspire sync` only boots the configuration and installs nothing, so the lock job runs `lock` directly.
- **Lock check.** `scripts/lock-check.el` refuses a lock whose entries are not (name . 40-character commit) pairs, that repeats a name, that holds a credential-like string (the text is never printed), or whose names differ from the packages in `straight/repos`. Tested on a good lock and four bad ones.
- **Not yet verified in CI.** Three repositories are on hosts this sandbox cannot reach: `zig-mode` and `git-timemachine` (codeberg.org) and `shrink-path` (gitlab.com). The sandbox run used local stand-in repositories for them, so the lock's contents for those three are not real. CI reaches those hosts, but if one is down the lock job fails by design.
- **Debugger.** `dap-python` now sets `dap-python-debugger` to debugpy when it loads. Before that, dap-mode 0.8 defaulted to ptvsd, which this configuration never installs. A live session has not been run.
- **Handshake order, checked against dap-mode 0.8 source.** A raw client against debugpy 1.8.23 reaches a breakpoint stop when it sends `initialize`, then `launch` from the initialize response, then `setBreakpoints` and `configurationDone` after `initialized`. Waiting for `initialized` before `launch` deadlocks, because debugpy sends `initialized` only after `launch`. dap-mode 0.8 sends its requests in the working order, so the order alone does not explain the hang. The remaining suspects are the ptvsd default and the session setup; the next check is dap-mode run in Emacs with the adapter's input and output logged.
- **REST.** `test/emacspire-rest-test.el` covers the scratch buffer and the missing-package error, so REST is graded Opus.
- **Gate.** `scripts/check.sh` passes on Emacs 29.3 with 284 tests, none unexpected.
- **Still open:** a passing CI run and its `emacspire-lock` artifact, the live debug session, and Terraform verification from a machine that can reach the release host.

## Audit pass, 2026-12-30

- **Gate, Emacs 29.3 (Ubuntu 24.04 package).** `scripts/check.sh` passes: 308 tests, 305 as expected, 0 unexpected, 3 skipped, safe-mode boot and KEYS.md current.
- **Degraded boot, git hidden from PATH.** No module errors, packages not ready, menus and terminal not loaded at startup, research and devops loaded, and keys such as `C-c t v` and `C-c f g` bound through autoloads.
- **Package boot.** The first boot installs 66 repositories. The second reaches Lisp init in 0.48 seconds. Two modules did not load, because gitlab.com and codeberg.org do not resolve from this sandbox. CI can reach them.
- **Not run here:** Emacs 29.4 and 30.1 (CI runs them), the language servers and formatters live (CI runs them), Terraform, debugpy and a breakpoint session, and any real `.envrc`.
- **CI pins.** The language tools in the workflow are pinned to typescript-language-server 6.1.0, typescript 5.9.3, prettier 3.10.3, python-lsp-server 1.15.0 and black 26.12.0. Each was at least two weeks old on 2026-12-30.
