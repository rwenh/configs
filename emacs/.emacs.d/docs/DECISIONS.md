# Decisions for emacspire

This page records what was decided, and what is still open, for the items the audit
left to a choice. A decision here is the default that stands until someone changes it.

## Built, and why

- **Writing mode** (`workflows/emacspire-writing.el`): wrapped prose, spell checking when
  available, and a word count. Needs no package. Review mode and templates are optional
  and not built.
- **Per-project settings** (`.emacspire.yml`): only for the settings read while editing
  or saving. Settings read at startup stay global, because a project file cannot yet
  change them before the mode is set. This is a real limit, and it is stated in the file.
- **Language servers in CI** (`scripts/language-check.sh`): Python, TypeScript, C and Go
  are checked live. Rust and Java have no server in the CI image and are skipped.

## Decided by you

- **Evil mode (Vim keys): no.** Not built, and it stays out unless that changes.
- **AI assistant: off.** Not built.
- **Offline documentation: on.** Built: dash-docs, with the docsets in `docs.docsets` (default: Python_3, TypeScript, Go, C). Search is `C-c H s`; installing a docset is `C-c H i`, which needs the network once. Here the docset host is not reachable, so the download is not verified in this environment.
- **Ligatures: off.** Not built.
- **Breadcrumbs: on.** Built: the breadcrumb package in the header line, switched by `ui.breadcrumbs`.

## Open: needs your decision

- **Evil mode (Vim keys).** Not built. Default: no. If your audience expects Vim keys,
  it is an opt-in layer (`keys/emacspire-evil.el`, off by default) with its own keymap
  over the `C-c` registry. It is the largest difference from Doom Emacs, so it should be
  decided, not added by default.
- **AI assistant.** Not built. Default: no. If built, the rules are: off by default; the
  API key comes only from an environment variable, never from `config.yml`; no buffer
  content is sent without a command the user runs; one command shows exactly what would
  be sent.

## Decided not to add (for now)

- **Forge (pull requests inside Emacs).** Not reintroduced. It needs a token and a
  forge service, and it is heavy for a configuration that does not yet have a review
  workflow. Revisit it after review mode exists.
- **Optional apps (calendar, RSS, mail, PDF, Jupyter).** Not added. Each one adds packages
  and start-up time. Add one when you use it.

## Deferred from the code-debt list

- Collapsing the five pair wrappers into one command. Changing it would change key
  bindings, so it waits for a decision on the key layout.
- Moving the config schema out of `emacspire-config.el`. Safe but large; it is the next refactor
  when the schema grows.

## Decided in the 2026-12-30 audit

- **Plaintext `~/.netrc` is no longer a default credential source.** It is read whenever it exists, so the shipped setting now lists only `~/.authinfo.gpg`. Add `~/.netrc` yourself if you rely on it; the security audit warns while it is listed.
- **Saved Terraform plans live in `var/devops/`.** They are removed when the apply ends, when it is declined or quit, at exit, and by a sweep at the next start.

## Open after the audit

- **Native-comp job cap.** The default (`performance.native-comp-jobs: 0`) is capped at four. An explicit number in config.yml is used as given. Decide whether the cap should apply to explicit values too.
- **Commit `emacspire.lock.el`** from the CI artifact. Until then packages follow git HEAD, and the bootstrap stays Opus.
