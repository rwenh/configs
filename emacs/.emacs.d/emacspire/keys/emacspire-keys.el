;;; emacspire-keys.el --- The one registry of global key bindings -*- lexical-binding: t; -*-

;;; Commentary:

;; Every global command binding in emacspire is declared here with
;; `emacspire-keys-define'.  Declaring a key records it, which lets the whole
;; map be printed (`emacspire-keys-show'), checked for conflicts, and turned
;; into documentation (`emacspire-keys-markdown').  A key whose command is not
;; loaded is skipped and listed as skipped, never bound to nothing.
;;
;; Commands are named with a quoted symbol, not #', so this file compiles
;; without the packages that provide them.
;;
;; Scheme: one lowercase mnemonic prefix per area.  C-c i inspects emacspire,
;; C-c e is code intelligence, C-c g is git, C-c w is workspaces, C-c v is
;; windows, C-c r is registers, C-c s is spelling, C-c f is find.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'emacspire-config)

(declare-function which-key-add-key-based-replacements "which-key")

(require 'emacspire-kernel)

(defvar emacspire-keys--bindings nil
  "List of (KEY COMMAND LABEL), most recently defined first.")

(defvar emacspire-keys--conflicts nil
  "List of (KEY OLD NEW) for keys declared twice with different commands.")

(defvar emacspire-keys--skipped nil
  "List of (KEY . COMMAND) whose command was not loaded when declared.")

(defconst emacspire-keys-overrides
  '(("C-a" move-beginning-of-line emacspire-text-smart-beginning-of-line
     "Toggles between the first non-blank character and column 0.")
    ("C-/" undo undo-tree-undo
     "undo-tree keeps every branch of the history, so no undo is lost.")
    ("C-x b" switch-to-buffer consult-buffer
     "Consult shows a live preview of each buffer as you choose.")
    ("M-y" yank-pop consult-yank-pop
     "Consult previews the kill ring as you move through it.")
    ("M-g g" goto-line consult-goto-line
     "Consult previews the target line as you type the number.")
    ("M-g i" imenu consult-imenu
     "Consult previews each definition as you choose it.")
    ("C-S-<backspace>" kill-whole-line emacspire-text-kill-line-backward
     "Kills back to the indentation rather than the whole line.")
    ("C-h f" describe-function helpful-callable
     "Shows the source and every reference, not only the docstring.")
    ("C-h v" describe-variable helpful-variable
     "Shows the value, where it is set, and its documentation together.")
    ("C-h k" describe-key helpful-key
     "Shows the command a key runs, with its source.")
    ("C-h o" describe-symbol helpful-symbol
     "Describes any symbol, whatever it is bound to.")
    ("M-`" tmm-menubar popper-cycle
     "Cycles the popup windows.  The menu bar stays on F10.")
    ("C-h ." display-local-help helpful-at-point
     "Describes whatever is at point, with its source."))
  "Global keys whose stock Emacs command this configuration replaces.
Each entry is (KEY STOCK REPLACEMENT WHY).  A replacement that is not listed
here is recorded as a runtime error, so no override goes unnoticed.")

(defvar emacspire-keys--displaced nil
  "List of (KEY STOCK COMMAND): global keys this registry rebound from stock.")

(defun emacspire-keys--listed-p (displacement)
  "Non-nil when DISPLACEMENT is one that `emacspire-keys-overrides' lists."
  (cl-some (lambda (override)
             (and (equal (nth 0 override) (nth 0 displacement))
                  (eq (nth 1 override) (nth 1 displacement))
                  (eq (nth 2 override) (nth 2 displacement))))
           emacspire-keys-overrides))

(defun emacspire-keys-unlisted-displacements ()
  "Return the stock replacements that `emacspire-keys-overrides' does not list."
  (cl-remove-if #'emacspire-keys--listed-p emacspire-keys--displaced))

(defun emacspire-keys--note-displacement (key command)
  "Note when binding KEY to COMMAND replaces a stock command in the global map.
A replacement that `emacspire-keys-overrides' does not list is recorded as a
runtime error.  Binding the same command again, as a reload does, changes
nothing."
  (let ((stock (lookup-key global-map (kbd key))))
    (when (and stock (symbolp stock) (not (eq stock command)))
      (let ((displacement (list key stock command)))
        (push displacement emacspire-keys--displaced)
        (unless (emacspire-keys--listed-p displacement)
          (emacspire--record-runtime-error
           "keys" (format "%s replaces stock %s with %s, which is not listed in emacspire-keys-overrides"
                          key stock command)))))))

(defun emacspire-keys-define (key command &optional label map)
  "Record KEY for COMMAND, under LABEL, and bind it when COMMAND is loaded.
When MAP names a keymap variable, the key is bound in that map instead of the
global map, so it works only where the map is active.  Every declared key is
recorded, so the documentation is the same whatever is loaded.  Only the
binding is skipped, when COMMAND or MAP is missing.  Return non-nil when bound."
  (let ((existing (cl-find-if (lambda (binding)
                                (and (equal (nth 0 binding) key)
                                     (equal (nth 3 binding) map)))
                              emacspire-keys--bindings)))
    (when (and existing (not (eq (nth 1 existing) command)))
      (push (list key (nth 1 existing) command) emacspire-keys--conflicts)))
  (setq emacspire-keys--bindings
        (cons (list key command label map)
              (cl-remove-if (lambda (binding)
                              (and (equal (nth 0 binding) key)
                                   (equal (nth 3 binding) map)))
                            emacspire-keys--bindings)))
  (if (and command (fboundp command) (or (null map) (boundp map)))
      (progn
        (if map
            (define-key (symbol-value map) (kbd key) command)
          (progn
            (emacspire-keys--note-displacement key command)
            (global-set-key (kbd key) command)))
        t)
    (push (cons key command) emacspire-keys--skipped)
    nil))

(defun emacspire-keys-label-prefix (prefix label)
  "Name the key sequence PREFIX LABEL in which-key, once which-key has loaded."
  (with-eval-after-load 'which-key
    (which-key-add-key-based-replacements prefix label)))

(defun emacspire-keys-table ()
  "Return the recorded bindings as (KEY COMMAND LABEL), sorted by key."
  (sort (copy-sequence emacspire-keys--bindings)
        (lambda (a b) (string< (car a) (car b)))))

(defun emacspire-keys-markdown ()
  "Return the key map as Markdown, then the stock commands it replaces."
  (concat "| Key | Command | What it does |\n|---|---|---|\n"
          (mapconcat (lambda (binding)
                       (format "| `%s` | `%s` | %s |"
                               (nth 0 binding) (nth 1 binding) (or (nth 2 binding) "")))
                     (emacspire-keys-table) "\n")
          "\n\n## Stock commands replaced\n\n"
          "Each key below is bound to a different command than stock Emacs uses.  Every\n"
          "such override is listed here on purpose, with the reason.\n\n"
          "| Key | Stock command | Replacement | Why |\n|---|---|---|---|\n"
          (mapconcat (lambda (override)
                       (format "| `%s` | `%s` | `%s` | %s |"
                               (nth 0 override) (nth 1 override)
                               (nth 2 override) (nth 3 override)))
                     emacspire-keys-overrides "\n")
          "\n"))

(defun emacspire-keys-skipped ()
  "Return the (KEY . COMMAND) pairs whose command is not loaded right now."
  emacspire-keys--skipped)

(defun emacspire-keys-show ()
  "Show the key map, any conflicts, and any keys skipped for a missing command."
  (interactive)
  (with-current-buffer (get-buffer-create "*emacspire keys*")
    (let ((inhibit-read-only t))
      (erase-buffer)
      (insert (format "%d bindings\n\n" (length emacspire-keys--bindings)))
      (dolist (binding (emacspire-keys-table))
        (insert (format "  %-12s %-36s %s\n" (nth 0 binding) (nth 1 binding)
                        (or (nth 2 binding) ""))))
      (when emacspire-keys--conflicts
        (insert "\nConflicts (last definition wins):\n")
        (dolist (conflict emacspire-keys--conflicts)
          (insert (format "  %s: %s replaced by %s\n"
                          (nth 0 conflict) (nth 1 conflict) (nth 2 conflict)))))
      (when emacspire-keys--skipped
        (insert "\nSkipped (command not loaded):\n")
        (dolist (skip emacspire-keys--skipped)
          (insert (format "  %s -> %s\n" (car skip) (cdr skip)))))
      (special-mode))
    (pop-to-buffer (current-buffer))))

(defconst emacspire-keys--lsp-commands
  '((rename . eglot-rename)
    (actions . eglot-code-actions)
    (diagnostics . flymake-show-buffer-diagnostics))
  "The Eglot command behind each language-server action.
This mirrors `emacspire-lsp-command', so the key map can be documented even when
the language-server module is not loaded.  A test keeps them equal.")

;; Diagnostics, metrics and the other tools stay off the boot path: their commands
;; load on first use.
(autoload 'emacspire-spot-check "emacspire-spot-check" nil t)
(autoload 'emacspire-diagnose "emacspire-diagnose" nil t)
(autoload 'emacspire-profiler-toggle "emacspire-diagnose" nil t)
(autoload 'emacspire-profiler-report "emacspire-diagnose" nil t)
(autoload 'emacspire-telemetry-show "emacspire-telemetry" nil t)
(autoload 'emacspire-rest-scratch "emacspire-rest" nil t)
(autoload 'emacspire-palette "emacspire-palette" nil t)
(autoload 'emacspire-doctor "emacspire-doctor" nil t)
(autoload 'emacspire-writing-toggle "emacspire-writing" nil t)
(autoload 'emacspire-writing-count "emacspire-writing" nil t)

;; Tools that load on first use: their public functions are autoloaded here, so a key
;; can name them before the module is loaded.  None of these four modules does any
;; work at load time, which is what makes this safe.
(autoload 'emacspire-database-connect "emacspire-database" nil t)
(autoload 'emacspire-database-connections "emacspire-database" nil nil)
(autoload 'emacspire-database-repl "emacspire-database" nil nil)
(autoload 'emacspire-debug-start "emacspire-debug" nil t)
(autoload 'emacspire-repl-pick "emacspire-repl" nil nil)
(autoload 'emacspire-repl-send-region "emacspire-repl" nil t)
(autoload 'emacspire-repl-start "emacspire-repl" nil t)
(autoload 'emacspire-test-at-point "emacspire-test-runner" nil t)
(autoload 'emacspire-test-file "emacspire-test-runner" nil t)
(autoload 'emacspire-test-project "emacspire-test-runner" nil t)
(autoload 'emacspire-terminal-vterm "emacspire-terminal" nil t)
(autoload 'emacspire-terminal-eshell "emacspire-terminal" nil t)
(autoload 'emacspire-menu-window "emacspire-menus" nil t)
(autoload 'emacspire-menu-text-scale "emacspire-menus" nil t)
(autoload 'emacspire-menu-inspect "emacspire-menus" nil t)

(defun emacspire-keys--lsp (action)
  "Return the Eglot command for ACTION."
  (cdr (assq action emacspire-keys--lsp-commands)))

(defun emacspire-keys-declare-defaults ()
  "Declare every key emacspire provides.  Commands that are not loaded are skipped."
  ;; Files and buffers, and the open-line and palette commands
  (emacspire-keys-define "C-c F r" 'emacspire-files-rename-file-and-buffer "Rename the file of this buffer")
  (emacspire-keys-define "C-c F d" 'emacspire-files-delete-file-and-buffer "Delete the file of this buffer")
  (emacspire-keys-define "C-c F s" 'emacspire-files-scratch-buffer-for-mode "Scratch buffer for a major mode")
  (emacspire-keys-label-prefix "C-c F" "files")
  (emacspire-keys-define "C-c O" 'emacspire-text-open-line-above "Open a line above")
  (emacspire-keys-define "C-c j" 'emacspire-palette "Command palette: every emacspire command")
  ;; Popups and the project tree
  (emacspire-keys-define "C-`" 'popper-toggle "Show or hide the last popup window")
  (emacspire-keys-define "M-`" 'popper-cycle "Cycle through the popup windows")
  (emacspire-keys-define "C-c T t" 'treemacs "Show or hide the project file tree")
  (emacspire-keys-define "C-c W w" 'emacspire-writing-toggle "Writing mode: wrapped prose, spell check")
  (emacspire-keys-define "C-c W c" 'emacspire-writing-count "Word and character count")
  ;; Offline documentation (dash-docs), searched without a network once a docset is installed
  (emacspire-keys-define "C-c H s" 'dash-docs-search "Search the offline docsets")
  (emacspire-keys-define "C-c H i" 'dash-docs-install-docset "Install an offline docset (one network download)")
  ;; Help: helpful replaces the built-in commands when the package is installed
  (emacspire-keys-define "C-h f" 'helpful-callable "Describe a function")
  (emacspire-keys-define "C-h v" 'helpful-variable "Describe a variable")
  (emacspire-keys-define "C-h k" 'helpful-key "Describe a key")
  (emacspire-keys-define "C-h o" 'helpful-symbol "Describe any symbol")
  (emacspire-keys-define "C-h ." 'helpful-at-point "Describe what is at point")
  ;; Configuration and inspection
  (emacspire-keys-define "C-c R" 'emacspire-config-reload "Reload config.yml")
  (emacspire-keys-define "C-c i h" 'emacspire-health-show "Health report")
  (emacspire-keys-define "C-c i s" 'emacspire-safety-show "Security audit")
  (emacspire-keys-define "C-c i c" 'emacspire-config-show "Show the active configuration")
  (emacspire-keys-define "C-c i e" 'emacspire-config-edit "Edit config.yml")
  (emacspire-keys-define "C-c i t" 'emacspire-timeline "Module load timeline")
  (emacspire-keys-define "C-c i k" 'emacspire-keys-show "List every emacspire key")
  (emacspire-keys-define "C-c i m" 'emacspire-theme-toggle "Toggle dark and light theme")
  (emacspire-keys-define "C-c i T" 'emacspire-theme-select "Pick a theme")
  (emacspire-keys-define "C-c i R" 'emacspire-recovery-restore-last-good "Restore the last good config")
  (emacspire-keys-label-prefix "C-c i" "emacspire inspect")
  ;; Text and files
  (emacspire-keys-define "C-a" 'emacspire-text-smart-beginning-of-line "Smart beginning of line")
  (emacspire-keys-define "C-S-<backspace>" 'emacspire-text-kill-line-backward "Kill back to indentation")
  (emacspire-keys-define "C-c o" 'emacspire-text-open-line-below "Open a line below")
  (emacspire-keys-define "C-c d" 'emacspire-text-insert-date "Insert the date (C-u: time)")
  (emacspire-keys-define "C-c y" 'emacspire-text-copy-file-name "Copy the file name (C-u: relative)")
  (emacspire-keys-define "C-c z" 'emacspire-text-monocle "Zoom to one window")
  ;; Editing
  (emacspire-keys-define "C-/" 'undo-tree-undo "Undo")
  (emacspire-keys-define "C-=" 'er/expand-region "Expand the region")
  (emacspire-keys-define "C-:" 'avy-goto-char-timer "Jump to a character")
  (emacspire-keys-define "M-<up>" 'move-text-up "Move the line up")
  (emacspire-keys-define "M-<down>" 'move-text-down "Move the line down")
  (emacspire-keys-define "C->" 'mc/mark-next-like-this "Mark the next occurrence")
  ;; Find
  (emacspire-keys-define "C-c f g" 'emacspire-search-project-grep "Search the project")
  (emacspire-keys-define "C-c f u" 'emacspire-search-occur-urls "List web addresses")
  (emacspire-keys-define "C-c f l" 'emacspire-search-occur-long-lines "List long lines")
  (emacspire-keys-define "C-c f t" 'emacspire-search-occur-todos "List TODO comments")
  (emacspire-keys-label-prefix "C-c f" "find")
  ;; Completion
  (emacspire-keys-define "C-x b" 'consult-buffer "Switch buffer")
  (emacspire-keys-define "C-." 'embark-act "Act on the thing at point")
  (emacspire-keys-define "M-y" 'consult-yank-pop "Yank from the kill history")
  (emacspire-keys-define "M-g g" 'consult-goto-line "Go to a line")
  (emacspire-keys-define "M-g i" 'consult-imenu "Jump to a definition")
  (emacspire-keys-define "M-s l" 'consult-line "Search this buffer")
  (emacspire-keys-define "M-+" 'tempel-complete "Expand a snippet")
  ;; Spelling
  (emacspire-keys-define "C-c s s" 'ispell-word "Spell-check the word")
  (emacspire-keys-define "C-c s b" 'flyspell-buffer "Spell-check the buffer")
  (emacspire-keys-define "C-c s c" 'flyspell-auto-correct-word "Correct the word before point")
  (emacspire-keys-label-prefix "C-c s" "spelling")
  ;; Windows
  (emacspire-keys-define "C-c v s" 'emacspire-windows-split-sensibly "Split sensibly")
  (emacspire-keys-define "C-c v t" 'emacspire-windows-toggle-split-direction "Toggle the split direction")
  (emacspire-keys-define "C-c v w" 'emacspire-windows-swap-buffers "Swap with the next window")
  (emacspire-keys-define "C-c v f" 'emacspire-windows-new-frame-with-buffer "Show the buffer in a new frame")
  (emacspire-keys-define "C-c v k" 'emacspire-windows-kill-side-windows "Close side windows")
  (emacspire-keys-label-prefix "C-c v" "windows")
  ;; Registers
  (emacspire-keys-define "C-c r s" 'emacspire-registers-store-quick-files "Store quick-file registers")
  (emacspire-keys-define "C-c r j" 'jump-to-register "Jump to a register")
  (emacspire-keys-define "C-c r l" 'list-registers "List registers")
  (emacspire-keys-label-prefix "C-c r" "registers")
  ;; Git
  (emacspire-keys-define "C-c g g" 'magit-status "Git status")
  (emacspire-keys-define "C-c g l" 'magit-log-current "Git log for this file")
  (emacspire-keys-define "C-c g f" 'magit-file-dispatch "Git commands for this file")
  (when (emacspire-config-get "git.blame" t)
    (emacspire-keys-define "C-c g b" 'magit-blame-addition "Blame, inline"))
  (emacspire-keys-define "C-c g k" 'git-link "Link to this line on the forge")
  (emacspire-keys-define "C-x v t" 'git-timemachine "Walk through the file's history")
  (emacspire-keys-label-prefix "C-c g" "git")
  ;; Code: the commands follow the language client in use
  (emacspire-keys-define "C-c e r" (emacspire-keys--lsp 'rename) "Rename the symbol")
  (emacspire-keys-define "C-c e a" (emacspire-keys--lsp 'actions) "Code actions")
  (emacspire-keys-define "C-c e d" (emacspire-keys--lsp 'diagnostics) "Show diagnostics")
  (emacspire-keys-define "C-c e f" 'apheleia-format-buffer "Format the buffer")
  (emacspire-keys-label-prefix "C-c e" "code")
  ;; Workspaces
  (emacspire-keys-define "C-c w s" 'persp-switch "Switch workspace")
  (emacspire-keys-define "C-c w k" 'persp-kill "Close workspace")
  (emacspire-keys-define "C-c w n" 'persp-next "Next workspace")
  (emacspire-keys-define "C-c w p" 'persp-prev "Previous workspace")
  (emacspire-keys-define "C-c w r" 'persp-rename "Rename workspace")
  (emacspire-keys-label-prefix "C-c w" "workspaces")
  ;; Language tools: bound in every language buffer, not globally
  (emacspire-keys-define "C-c x c" 'emacspire-lang-run "Run the file"
                         'emacspire-lang-mode-map)
  (emacspire-keys-define "C-c x r" 'emacspire-repl-start "Start or show the REPL"
                         'emacspire-lang-mode-map)
  (emacspire-keys-define "C-c x s" 'emacspire-repl-send-region
                         "Send the region to the REPL" 'emacspire-lang-mode-map)
  (emacspire-keys-define "C-c x t" 'emacspire-test-file "Test the file"
                         'emacspire-lang-mode-map)
  (emacspire-keys-define "C-c x p" 'emacspire-test-project "Test the project"
                         'emacspire-lang-mode-map)
  (emacspire-keys-define "C-c x n" 'emacspire-test-at-point
                         "Test the function at point" 'emacspire-lang-mode-map)
  (emacspire-keys-define "C-c x d" 'emacspire-debug-start "Debug the file"
                         'emacspire-lang-mode-map)
  (emacspire-keys-label-prefix "C-c x" "language tools")
  ;; Notes, HTTP, databases, DevOps, terminals and menus
  (emacspire-keys-define "C-c n f" 'emacspire-notes-find "Find or create a note")
  (emacspire-keys-define "C-c n i" 'emacspire-notes-insert "Insert a note link")
  (emacspire-keys-define "C-c n b" 'emacspire-notes-toggle-backlinks "Show backlinks")
  (emacspire-keys-label-prefix "C-c n" "notes")
  (emacspire-keys-define "C-c q" 'emacspire-rest-scratch "HTTP scratch buffer")
  (emacspire-keys-define "C-c b c" 'emacspire-database-connect "Connect to a database")
  (emacspire-keys-define "C-c k d" 'emacspire-devops-docker "Docker")
  (emacspire-keys-define "C-c k k" 'emacspire-devops-kubernetes "Kubernetes")
  (emacspire-keys-define "C-c k p" 'emacspire-devops-terraform-plan "Terraform plan")
  (emacspire-keys-define "C-c k v" 'emacspire-devops-terraform-validate "Terraform validate")
  (emacspire-keys-define "C-c k a" 'emacspire-devops-terraform-apply "Terraform apply (asks first)")
  (emacspire-keys-define "C-c k x" 'emacspire-devops-docker-prune "Docker prune (asks first)")
  (emacspire-keys-label-prefix "C-c k" "devops")
  (emacspire-keys-define "C-c t v" 'emacspire-terminal-vterm "Open a vterm terminal")
  (emacspire-keys-define "C-c t e" 'emacspire-terminal-eshell "Open an eshell")
  (emacspire-keys-label-prefix "C-c t" "terminals")
  (emacspire-keys-define "C-c h w" 'emacspire-menu-window "Window menu")
  (emacspire-keys-define "C-c h s" 'emacspire-menu-text-scale "Text size menu")
  (emacspire-keys-define "C-c h i" 'emacspire-menu-inspect "Inspection menu")
  (emacspire-keys-label-prefix "C-c h" "menus")
  ;; Diagnostics
  (emacspire-keys-define "C-c i x" 'emacspire-spot-check "Spot-check the key map and modules")
  (emacspire-keys-define "C-c i d" 'emacspire-diagnose "Diagnostic report")
  (emacspire-keys-define "C-c i D" 'emacspire-doctor "Doctor: every check, with a fix for each problem")
  (emacspire-keys-define "C-c i p" 'emacspire-profiler-toggle "Start or stop the profiler")
  (emacspire-keys-define "C-c i r" 'emacspire-profiler-report "Last profiler report")
  (emacspire-keys-define "C-c i l" 'emacspire-telemetry-show "Local boot log")
  ;; Metrics
  ;; Projects
  (emacspire-keys-define "C-c p o" 'emacspire-project-open
                         "Open a git project from project.search-paths")
  (emacspire-keys-label-prefix "C-c p" "projects")
  ;; Org
  (emacspire-keys-define "C-c a" 'org-agenda "Org agenda")
  (emacspire-keys-define "C-c c" 'org-capture "Org capture")
  (emacspire-keys-define "C-c l" 'org-store-link "Store an Org link"))

(emacspire-keys-declare-defaults)

(provide 'emacspire-keys)
;;; emacspire-keys.el ends here
