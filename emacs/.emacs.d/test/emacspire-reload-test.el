;;; emacspire-reload-test.el --- Settings take effect on reload, or say when a restart is needed -*- lexical-binding: t; -*-

;;; Code:

(require 'emacspire-test-helper)
(require 'emacspire-config)
(require 'emacspire-terminal)
(require 'emacspire-completion)
(require 'emacspire-defaults)
(require 'emacspire-editing)
(require 'emacspire-completion)
(require 'emacspire-format)
(require 'emacspire-lsp)
(require 'emacspire-dashboard)
(require 'emacspire-look-packages)
(require 'emacspire-workspace)

(defmacro emacspire-reload-test--config (text &rest body)
  "Run BODY with TEXT as the active configuration."
  (declare (indent 1))
  `(let* ((file (emacspire-test-write-file ,text))
          (emacspire-config--current
           (unwind-protect (emacspire-config-build file)
             (delete-file file))))
     ,@body))

(ert-deftest emacspire-reload-restart-only-setting-is-reported-when-it-changes ()
  (let ((emacspire-config--restart-watch nil)
        (messages nil))
    (emacspire-reload-test--config "features:\n  dashboard: true\n"
      (emacspire-config-watch-for-restart "features.dashboard"))
    (emacspire-reload-test--config "features:\n  dashboard: false\n"
      (cl-letf (((symbol-function 'message)
                 (lambda (format &rest args)
                   (push (apply #'format format args) messages))))
        (emacspire-config--report-restart)))
    (should (cl-some (lambda (m) (string-match-p "features.dashboard changed; restart" m))
                     messages))))

(ert-deftest emacspire-reload-restart-only-setting-that-is-unchanged-says-nothing ()
  (let ((emacspire-config--restart-watch nil)
        (messages nil))
    (emacspire-reload-test--config "features:\n  dashboard: true\n"
      (emacspire-config-watch-for-restart "features.dashboard")
      (cl-letf (((symbol-function 'message)
                 (lambda (format &rest args)
                   (push (apply #'format format args) messages))))
        (emacspire-config--report-restart)))
    (should-not messages)))

(ert-deftest emacspire-reload-terminal-options-follow-config ()
  (emacspire-reload-test--config "terminal:\n  max-scrollback: 500\n"
    (emacspire-terminal--apply)
    (should (= 500 vterm-max-scrollback))))

(ert-deftest emacspire-reload-snippets-off-removes-the-hooks ()
  (let ((prog-mode-hook (list #'emacspire-snippets--enable))
        (text-mode-hook (list #'emacspire-snippets--enable)))
    (emacspire-reload-test--config "completion:\n  snippets: false\n"
      (emacspire-snippets--apply))
    (should-not (memq #'emacspire-snippets--enable prog-mode-hook))
    (should-not (memq #'emacspire-snippets--enable text-mode-hook))))

(ert-deftest emacspire-reload-snippets-on-adds-the-hooks ()
  (let ((prog-mode-hook nil)
        (text-mode-hook nil))
    (emacspire-reload-test--config "completion:\n  snippets: true\n"
      (emacspire-snippets--apply))
    (should (memq #'emacspire-snippets--enable prog-mode-hook))))

(ert-deftest emacspire-reload-smartparens-off-uses-electric-pairs-and-no-hook ()
  (let ((prog-mode-hook nil)
        (text-mode-hook nil))
    (emacspire-reload-test--config "editing:\n  smartparens: false\n"
      (emacspire-defaults--apply-pairing)
      (emacspire-editing--apply-pairing))
    (should electric-pair-mode)
    (should-not (memq #'smartparens-mode prog-mode-hook))))

(ert-deftest emacspire-reload-smartparens-on-without-the-package-adds-no-hook ()
  (let ((prog-mode-hook nil)
        (text-mode-hook nil))
    (cl-letf (((symbol-function 'locate-library) (lambda (&rest _args) nil)))
      (emacspire-reload-test--config "editing:\n  smartparens: true\n"
        (emacspire-editing--apply-pairing)))
    (should-not (memq #'smartparens-mode prog-mode-hook))))

(ert-deftest emacspire-reload-smartparens-on-with-the-package-adds-the-hook ()
  (let ((prog-mode-hook nil)
        (text-mode-hook nil))
    (cl-letf (((symbol-function 'locate-library) (lambda (&rest _args) "smartparens.el")))
      (emacspire-reload-test--config "editing:\n  smartparens: true\n"
        (emacspire-editing--apply-pairing)))
    (should (memq #'smartparens-mode prog-mode-hook))))

(ert-deftest emacspire-reload-completion-options-follow-config ()
  (emacspire-reload-test--config "completion:\n  popup-height: 20\n  fuzzy-matching: false\n"
    (emacspire-completion--apply)
    (should (= 20 vertico-count))
    (should (= 20 corfu-count))
    (should (equal '(basic partial-completion) completion-styles))))

(ert-deftest emacspire-reload-format-off-removes-the-save-hook ()
  (let ((prog-mode-hook (list #'apheleia-mode)))
    (emacspire-reload-test--config "formatting:\n  on-save: false\n"
      (emacspire-format--apply))
    (should-not (memq #'apheleia-mode prog-mode-hook))))

(ert-deftest emacspire-reload-format-on-adds-the-save-hook-when-installed ()
  (let ((prog-mode-hook nil))
    (cl-letf (((symbol-function 'locate-library) (lambda (&rest _args) "apheleia.el")))
      (emacspire-reload-test--config "formatting:\n  on-save: true\n"
        (emacspire-format--apply)))
    (should (memq #'apheleia-mode prog-mode-hook))))

(ert-deftest emacspire-reload-format-on-adds-no-hook-without-the-package ()
  (let ((prog-mode-hook nil))
    (cl-letf (((symbol-function 'locate-library) (lambda (&rest _args) nil)))
      (emacspire-reload-test--config "formatting:\n  on-save: true\n"
        (emacspire-format--apply)))
    (should-not (memq #'apheleia-mode prog-mode-hook))))

(ert-deftest emacspire-reload-lsp-options-follow-config ()
  (emacspire-reload-test--config "lsp:\n  idle-delay: 0.9\n"
    (emacspire-lsp--apply)
    (should (= 0.9 eglot-send-changes-idle-time))))

(ert-deftest emacspire-reload-dashboard-footer-follows-health ()
  (cl-letf (((symbol-function 'emacspire-health-summary) (lambda () "all checks pass")))
    (emacspire-dashboard--apply))
  (should (string-match-p "all checks pass" (car dashboard-footer-messages))))

(ert-deftest emacspire-reload-modeline-height-follows-config ()
  (emacspire-reload-test--config "features:\n  modeline-height: 40\n"
    (emacspire-look-packages--doom-apply)
    (should (= 40 doom-modeline-height))))

(ert-deftest emacspire-reload-workspace-state-file-follows-config ()
  (emacspire-reload-test--config "workspace:\n  state-file: /tmp/emacspire-state\n"
    (emacspire-workspace--apply)
    (should (equal "/tmp/emacspire-state" persp-state-default-file))))

(ert-deftest emacspire-reload-workspace-project-switch-follows-enable ()
  (unwind-protect
      (progn
        (emacspire-reload-test--config "workspace:\n  enable: true\n"
          (emacspire-workspace--apply))
        (should (advice-member-p #'emacspire-workspace--after-project-switch 'project-switch-project))
        (emacspire-reload-test--config "workspace:\n  enable: false\n"
          (emacspire-workspace--apply))
        (should-not (advice-member-p #'emacspire-workspace--after-project-switch 'project-switch-project)))
    (advice-remove 'project-switch-project #'emacspire-workspace--after-project-switch)))

(provide 'emacspire-reload-test)
;;; emacspire-reload-test.el ends here
