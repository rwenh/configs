#!/bin/sh
# Regenerate docs/KEYS.md from the key registry.  Safe mode is enough: every
# registered command is defined without straight.el, so no network is needed.
set -eu
root=$(cd "$(dirname "$0")/.." && pwd)
cd "$root"
EMACSPIRE_SAFE=1 "${EMACS:-emacs}" -Q --batch \
  --eval "(setq user-emacs-directory \"$root/\")" \
  -l early-init.el -l init.el \
  --eval "(with-temp-file \"$1\"
            (insert \"# Key map\\n\\n\"
                    \"Generated from the registry in emacspire/keys/emacspire-keys.el by\\n\"
                    \"scripts/gen-keys.sh.  Do not edit by hand.\\n\\n\"
                    (emacspire-keys-markdown)))"
