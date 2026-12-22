;;; emacspire-batch2-test.el --- Tests for the phase 2 modules -*- lexical-binding: t; -*-

;;; Code:

(require 'emacspire-test-helper)
(require 'emacspire-config)
(require 'emacspire-recovery)
(require 'emacspire-text)
(require 'emacspire-windows)
(require 'emacspire-registers)
(require 'emacspire-pairs)
(require 'emacspire-search)
(require 'emacspire-spelling)
(require 'emacspire-lsp)
(require 'emacspire-format)
(require 'emacspire-completion)
(require 'emacspire-git)
(require 'emacspire-look)
(require 'emacspire-dashboard)
(require 'emacspire-workspace)

;;;; Recovery

(ert-deftest emacspire-recovery-counts-a-crash-from-a-dead-process ()
  (let* ((emacspire-recovery-directory (emacspire-test-temp-dir))
         (kill-emacs-hook kill-emacs-hook)
         (emacspire-recovery-previous-crashed nil))
    (emacspire-recovery--write (emacspire-recovery--file "running") "999999")
    (emacspire-recovery-begin)
    (should emacspire-recovery-previous-crashed)
    (should (= 1 (emacspire-recovery-crash-count)))))

(ert-deftest emacspire-recovery-ignores-a-marker_left_by_this_process ()
  (let* ((emacspire-recovery-directory (emacspire-test-temp-dir))
         (kill-emacs-hook kill-emacs-hook)
         (emacspire-recovery-previous-crashed nil))
    (emacspire-recovery--write (emacspire-recovery--file "running")
                               (number-to-string (emacs-pid)))
    (emacspire-recovery-begin)
    (should-not emacspire-recovery-previous-crashed)
    (should (= 0 (emacspire-recovery-crash-count)))))

(ert-deftest emacspire-recovery-healthy-start-resets-and-keeps-last-good ()
  (let* ((emacspire-recovery-directory (emacspire-test-temp-dir))
         (config (emacspire-test-write-file "general:\n  theme: ef-dark\n"))
         (emacspire-config-file config))
    (unwind-protect
        (progn
          (emacspire-recovery--set-crash-count 2)
          (emacspire-recovery-mark-healthy)
          (should (= 0 (emacspire-recovery-crash-count)))
          (should (file-exists-p (emacspire-recovery--file "last-good.yml"))))
      (delete-file config))))

(ert-deftest emacspire-recovery-advises-restore-only-at-the-limit ()
  (should (emacspire-recovery--restore-advised-p 3 3))
  (should (emacspire-recovery--restore-advised-p 5 3))
  (should-not (emacspire-recovery--restore-advised-p 2 3))
  (should-not (emacspire-recovery--restore-advised-p 5 0)))

;;;; Text

(ert-deftest emacspire-text-date-string-follows-the-prefix ()
  (let ((moment (encode-time (list 30 30 14 17 12 2026 nil nil nil))))
    (should (equal "2026-12-17" (emacspire-text-date-string 1 moment)))
    (should (equal "2026-12-17 14:30" (emacspire-text-date-string 4 moment)))
    (should (string-match-p "\\`\\[2026-12-17 [A-Za-z]+ 14:30\\]\\'"
                            (emacspire-text-date-string 16 moment)))))

(ert-deftest emacspire-text-smart-beginning-of-line-toggles ()
  (with-temp-buffer
    (insert "  foo")
    (emacspire-text-smart-beginning-of-line)
    (should (= 3 (point)))
    (emacspire-text-smart-beginning-of-line)
    (should (= 1 (point)))))

(ert-deftest emacspire-text-kill-line-backward-stops-at-indentation ()
  (with-temp-buffer
    (insert "    foo")
    (emacspire-text-kill-line-backward)
    (should (equal "    " (buffer-string)))))

(ert-deftest emacspire-text-duplicate-line-leaves-point-on-the-copy ()
  (with-temp-buffer
    (insert "abc")
    (goto-char 1)
    (emacspire-text-duplicate-line-or-region 1)
    (should (equal "abc\nabc" (buffer-string)))
    (should (= 2 (line-number-at-pos)))))

(ert-deftest emacspire-text-open-line-below-starts-a-new-line ()
  (with-temp-buffer
    (insert "foo")
    (goto-char 1)
    (emacspire-text-open-line-below)
    (should (equal "foo\n" (buffer-string)))
    (should (= 2 (line-number-at-pos)))))

;;;; Windows

(ert-deftest emacspire-windows-split-direction-follows-the-threshold ()
  (should (eq 'right (emacspire-windows-split-direction 200 160)))
  (should (eq 'right (emacspire-windows-split-direction 160 160)))
  (should (eq 'below (emacspire-windows-split-direction 120 160))))

;;;; Registers

(ert-deftest emacspire-registers-plan-names-by-first-letter-and-reports-clashes ()
  (let* ((result (emacspire-registers-plan
                  '(("config" . "/c") ("init" . "/i") ("inbox" . "/n") ("todo" . "/t"))))
         (plan (car result))
         (clashes (cdr result)))
    (should (equal '((?c . "/c") (?i . "/i") (?t . "/t")) plan))
    (should (equal '("inbox") clashes))))

(ert-deftest emacspire-registers-plan-skips-non-path-values ()
  (let ((result (emacspire-registers-plan '(("init" . t) ("todo" . "/t")))))
    (should (equal '((?t . "/t")) (car result)))))

(ert-deftest emacspire-config-children-lists-a-prefix ()
  (let ((file (emacspire-test-write-file "registers:\n  init: /tmp/a.el\n  todo: /tmp/t.org\n")))
    (unwind-protect
        (progn
          (emacspire-test-with-environment nil (emacspire-config-load file))
          (should (equal '("init" "todo")
                         (mapcar #'car (emacspire-config-children "registers")))))
      (delete-file file))))

;;;; Pairs

(ert-deftest emacspire-pairs-wraps-the-region-on-both-sides ()
  (let ((transient-mark-mode t))
    (with-temp-buffer
      (insert "abc")
      (set-mark 1)
      (goto-char 4)
      (activate-mark)
      (emacspire-pairs-insert-or-wrap "*")
      (should (equal "*abc*" (buffer-string))))))

(ert-deftest emacspire-pairs-inserts-without-a-region ()
  (with-temp-buffer
    (emacspire-pairs-insert-or-wrap "_")
    (should (equal "_" (buffer-string)))))

;;;; Search

(ert-deftest emacspire-search-rg-arguments-end-options-before-the-pattern ()
  (should (equal '("--line-number" "--no-heading" "--color=never" "--" "x-y")
                 (emacspire-search-rg-arguments "x-y"))))

(ert-deftest emacspire-search-todo-regexp-finds-markers-only-as-words ()
  (should (string-match-p emacspire-search-todo-regexp "TODO: refactor"))
  (should-not (string-match-p emacspire-search-todo-regexp "TODOS are not markers")))

;;;; Spelling

(ert-deftest emacspire-spelling-prefers-aspell-then-hunspell ()
  (cl-letf (((symbol-function 'executable-find)
             (lambda (name) (and (equal name "hunspell") "/usr/bin/hunspell"))))
    (should (equal "hunspell" (emacspire-spelling-program))))
  (cl-letf (((symbol-function 'executable-find) (lambda (_name) nil)))
    (should-not (emacspire-spelling-program))))

;;;; Language client

(ert-deftest emacspire-lsp-commands-follow-the-backend ()
  (let ((file (emacspire-test-write-file "lsp:\n  backend: lsp-mode\n")))
    (unwind-protect
        (progn
          (emacspire-test-with-environment nil (emacspire-config-load file))
          (should (eq 'lsp-rename (emacspire-lsp-command 'rename))))
      (delete-file file)))
  (emacspire-test-with-environment nil
    (emacspire-config-load (expand-file-name "config.yml" emacspire-test-root)))
  (should (eq 'eglot-rename (emacspire-lsp-command 'rename)))
  (should (eq 'eglot-code-actions (emacspire-lsp-command 'actions))))

;;;; Formatting

(ert-deftest emacspire-format-plan-maps-modes-to-the-configured-formatter ()
  (let ((plan (emacspire-format-plan
               '(("python" . "black") ("on-save" . t) ("show-errors" . errors)
                 ("rust" . "no-such-formatter")))))
    (should (member '(python-mode . "black") plan))
    (should (member '(python-ts-mode . "black") plan))
    (should-not (cl-find "no-such-formatter" plan :key #'cdr :test #'equal))
    (should-not (cl-find-if (lambda (pair) (memq (car pair) '(on-save show-errors))) plan))))

;;;; Completion

(ert-deftest emacspire-completion-styles-follow-fuzzy-matching ()
  (should (equal '(orderless basic) (emacspire-completion-styles t)))
  (should (equal '(basic partial-completion) (emacspire-completion-styles nil))))

;;;; Key registry agrees with the language client

(ert-deftest emacspire-keys-client-table-matches-the-lsp-module ()
  (dolist (backend '(eglot lsp-mode))
    (let ((file (emacspire-test-write-file (format "lsp:\n  backend: %s\n" backend))))
      (unwind-protect
          (progn
            (emacspire-test-with-environment nil (emacspire-config-load file))
            (dolist (action '(rename actions diagnostics))
              (should (eq (emacspire-lsp-command action) (emacspire-keys--lsp action)))))
        (delete-file file))))
  (emacspire-test-with-environment nil
    (emacspire-config-load (expand-file-name "config.yml" emacspire-test-root))))

;;;; Git

(ert-deftest emacspire-git-enabled-follows-the-config ()
  (let ((file (emacspire-test-write-file "git:\n  enable: false\n")))
    (unwind-protect
        (progn
          (emacspire-test-with-environment nil (emacspire-config-load file))
          (should-not (emacspire-git-enabled-p)))
      (delete-file file))))

;;;; Look

(ert-deftest emacspire-look-health-glyph-ranks-failures-above-warnings ()
  (should (equal "✓" (emacspire-look-health-glyph '(("a" ok "x")))))
  (should (equal "!" (emacspire-look-health-glyph '(("a" ok "x") ("b" warn "y")))))
  (should (equal "✗" (emacspire-look-health-glyph '(("a" warn "y") ("b" fail "z"))))))

;;;; Dashboard and workspaces

(ert-deftest emacspire-dashboard-footer-states-the-version-and-health ()
  (should (string-match-p "emacspire 4.0.0.*6 ok"
                          (emacspire-dashboard-footer-text "6 ok, 0 warning(s), 0 failing"))))

(ert-deftest emacspire-workspace-defaults-come-from-config ()
  (let ((file (emacspire-test-write-file "workspace:\n  defaults:\n    - main\n    - notes\n")))
    (unwind-protect
        (progn
          (emacspire-test-with-environment nil (emacspire-config-load file))
          (should (equal '("main" "notes") (emacspire-workspace-defaults))))
      (delete-file file))))

(provide 'emacspire-batch2-test)
;;; emacspire-batch2-test.el ends here
