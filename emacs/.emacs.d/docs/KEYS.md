# Key map

Generated from the registry in emacspire/keys/emacspire-keys.el by
scripts/gen-keys.sh.  Do not edit by hand.

| Key | Command | What it does |
|---|---|---|
| `C-.` | `embark-act` | Act on the thing at point |
| `C-/` | `undo-tree-undo` | Undo |
| `C-:` | `avy-goto-char-timer` | Jump to a character |
| `C-=` | `er/expand-region` | Expand the region |
| `C->` | `mc/mark-next-like-this` | Mark the next occurrence |
| `C-S-<backspace>` | `emacspire-text-kill-line-backward` | Kill back to indentation |
| `C-`` | `popper-toggle` | Show or hide the last popup window |
| `C-a` | `emacspire-text-smart-beginning-of-line` | Smart beginning of line |
| `C-c F d` | `emacspire-files-delete-file-and-buffer` | Delete the file of this buffer |
| `C-c F r` | `emacspire-files-rename-file-and-buffer` | Rename the file of this buffer |
| `C-c F s` | `emacspire-files-scratch-buffer-for-mode` | Scratch buffer for a major mode |
| `C-c H i` | `dash-docs-install-docset` | Install an offline docset (one network download) |
| `C-c H s` | `dash-docs-search` | Search the offline docsets |
| `C-c O` | `emacspire-text-open-line-above` | Open a line above |
| `C-c R` | `emacspire-config-reload` | Reload config.yml |
| `C-c T t` | `treemacs` | Show or hide the project file tree |
| `C-c W c` | `emacspire-writing-count` | Word and character count |
| `C-c W w` | `emacspire-writing-toggle` | Writing mode: wrapped prose, spell check |
| `C-c a` | `org-agenda` | Org agenda |
| `C-c b c` | `emacspire-database-connect` | Connect to a database |
| `C-c c` | `org-capture` | Org capture |
| `C-c d` | `emacspire-text-insert-date` | Insert the date (C-u: time) |
| `C-c e a` | `eglot-code-actions` | Code actions |
| `C-c e d` | `flymake-show-buffer-diagnostics` | Show diagnostics |
| `C-c e f` | `apheleia-format-buffer` | Format the buffer |
| `C-c e r` | `eglot-rename` | Rename the symbol |
| `C-c f g` | `emacspire-search-project-grep` | Search the project |
| `C-c f l` | `emacspire-search-occur-long-lines` | List long lines |
| `C-c f t` | `emacspire-search-occur-todos` | List TODO comments |
| `C-c f u` | `emacspire-search-occur-urls` | List web addresses |
| `C-c g b` | `magit-blame-addition` | Blame, inline |
| `C-c g f` | `magit-file-dispatch` | Git commands for this file |
| `C-c g g` | `magit-status` | Git status |
| `C-c g k` | `git-link` | Link to this line on the forge |
| `C-c g l` | `magit-log-current` | Git log for this file |
| `C-c h i` | `emacspire-menu-inspect` | Inspection menu |
| `C-c h s` | `emacspire-menu-text-scale` | Text size menu |
| `C-c h w` | `emacspire-menu-window` | Window menu |
| `C-c i D` | `emacspire-doctor` | Doctor: every check, with a fix for each problem |
| `C-c i R` | `emacspire-recovery-restore-last-good` | Restore the last good config |
| `C-c i T` | `emacspire-theme-select` | Pick a theme |
| `C-c i c` | `emacspire-config-show` | Show the active configuration |
| `C-c i d` | `emacspire-diagnose` | Diagnostic report |
| `C-c i e` | `emacspire-config-edit` | Edit config.yml |
| `C-c i h` | `emacspire-health-show` | Health report |
| `C-c i k` | `emacspire-keys-show` | List every emacspire key |
| `C-c i l` | `emacspire-telemetry-show` | Local boot log |
| `C-c i m` | `emacspire-theme-toggle` | Toggle dark and light theme |
| `C-c i p` | `emacspire-profiler-toggle` | Start or stop the profiler |
| `C-c i r` | `emacspire-profiler-report` | Last profiler report |
| `C-c i s` | `emacspire-safety-show` | Security audit |
| `C-c i t` | `emacspire-timeline` | Module load timeline |
| `C-c i x` | `emacspire-spot-check` | Spot-check the key map and modules |
| `C-c j` | `emacspire-palette` | Command palette: every emacspire command |
| `C-c k a` | `emacspire-devops-terraform-apply` | Terraform apply (asks first) |
| `C-c k d` | `emacspire-devops-docker` | Docker |
| `C-c k k` | `emacspire-devops-kubernetes` | Kubernetes |
| `C-c k p` | `emacspire-devops-terraform-plan` | Terraform plan |
| `C-c k v` | `emacspire-devops-terraform-validate` | Terraform validate |
| `C-c k x` | `emacspire-devops-docker-prune` | Docker prune (asks first) |
| `C-c l` | `org-store-link` | Store an Org link |
| `C-c n b` | `emacspire-notes-toggle-backlinks` | Show backlinks |
| `C-c n f` | `emacspire-notes-find` | Find or create a note |
| `C-c n i` | `emacspire-notes-insert` | Insert a note link |
| `C-c o` | `emacspire-text-open-line-below` | Open a line below |
| `C-c p o` | `emacspire-project-open` | Open a git project from project.search-paths |
| `C-c q` | `emacspire-rest-scratch` | HTTP scratch buffer |
| `C-c r j` | `jump-to-register` | Jump to a register |
| `C-c r l` | `list-registers` | List registers |
| `C-c r s` | `emacspire-registers-store-quick-files` | Store quick-file registers |
| `C-c s b` | `flyspell-buffer` | Spell-check the buffer |
| `C-c s c` | `flyspell-auto-correct-word` | Correct the word before point |
| `C-c s s` | `ispell-word` | Spell-check the word |
| `C-c t e` | `emacspire-terminal-eshell` | Open an eshell |
| `C-c t v` | `emacspire-terminal-vterm` | Open a vterm terminal |
| `C-c v f` | `emacspire-windows-new-frame-with-buffer` | Show the buffer in a new frame |
| `C-c v k` | `emacspire-windows-kill-side-windows` | Close side windows |
| `C-c v s` | `emacspire-windows-split-sensibly` | Split sensibly |
| `C-c v t` | `emacspire-windows-toggle-split-direction` | Toggle the split direction |
| `C-c v w` | `emacspire-windows-swap-buffers` | Swap with the next window |
| `C-c w k` | `persp-kill` | Close workspace |
| `C-c w n` | `persp-next` | Next workspace |
| `C-c w p` | `persp-prev` | Previous workspace |
| `C-c w r` | `persp-rename` | Rename workspace |
| `C-c w s` | `persp-switch` | Switch workspace |
| `C-c x c` | `emacspire-lang-run` | Run the file |
| `C-c x d` | `emacspire-debug-start` | Debug the file |
| `C-c x n` | `emacspire-test-at-point` | Test the function at point |
| `C-c x p` | `emacspire-test-project` | Test the project |
| `C-c x r` | `emacspire-repl-start` | Start or show the REPL |
| `C-c x s` | `emacspire-repl-send-region` | Send the region to the REPL |
| `C-c x t` | `emacspire-test-file` | Test the file |
| `C-c y` | `emacspire-text-copy-file-name` | Copy the file name (C-u: relative) |
| `C-c z` | `emacspire-text-monocle` | Zoom to one window |
| `C-h .` | `helpful-at-point` | Describe what is at point |
| `C-h f` | `helpful-callable` | Describe a function |
| `C-h k` | `helpful-key` | Describe a key |
| `C-h o` | `helpful-symbol` | Describe any symbol |
| `C-h v` | `helpful-variable` | Describe a variable |
| `C-x b` | `consult-buffer` | Switch buffer |
| `C-x v t` | `git-timemachine` | Walk through the file's history |
| `M-+` | `tempel-complete` | Expand a snippet |
| `M-<down>` | `move-text-down` | Move the line down |
| `M-<up>` | `move-text-up` | Move the line up |
| `M-`` | `popper-cycle` | Cycle through the popup windows |
| `M-g g` | `consult-goto-line` | Go to a line |
| `M-g i` | `consult-imenu` | Jump to a definition |
| `M-s l` | `consult-line` | Search this buffer |
| `M-y` | `consult-yank-pop` | Yank from the kill history |

## Stock commands replaced

Each key below is bound to a different command than stock Emacs uses.  Every
such override is listed here on purpose, with the reason.

| Key | Stock command | Replacement | Why |
|---|---|---|---|
| `C-a` | `move-beginning-of-line` | `emacspire-text-smart-beginning-of-line` | Toggles between the first non-blank character and column 0. |
| `C-/` | `undo` | `undo-tree-undo` | undo-tree keeps every branch of the history, so no undo is lost. |
| `C-x b` | `switch-to-buffer` | `consult-buffer` | Consult shows a live preview of each buffer as you choose. |
| `M-y` | `yank-pop` | `consult-yank-pop` | Consult previews the kill ring as you move through it. |
| `M-g g` | `goto-line` | `consult-goto-line` | Consult previews the target line as you type the number. |
| `M-g i` | `imenu` | `consult-imenu` | Consult previews each definition as you choose it. |
| `C-S-<backspace>` | `kill-whole-line` | `emacspire-text-kill-line-backward` | Kills back to the indentation rather than the whole line. |
| `C-h f` | `describe-function` | `helpful-callable` | Shows the source and every reference, not only the docstring. |
| `C-h v` | `describe-variable` | `helpful-variable` | Shows the value, where it is set, and its documentation together. |
| `C-h k` | `describe-key` | `helpful-key` | Shows the command a key runs, with its source. |
| `C-h o` | `describe-symbol` | `helpful-symbol` | Describes any symbol, whatever it is bound to. |
| `M-`` | `tmm-menubar` | `popper-cycle` | Cycles the popup windows.  The menu bar stays on F10. |
| `C-h .` | `display-local-help` | `helpful-at-point` | Describes whatever is at point, with its source. |
