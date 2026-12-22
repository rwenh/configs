;;; emacspire-modules-test.el --- Tests for project, org, font, theme and keys -*- lexical-binding: t; -*-

;;; Code:

(require 'emacspire-test-helper)
(require 'emacspire-config)
(require 'emacspire-project)
(require 'emacspire-org)
(require 'emacspire-font)
(require 'emacspire-theme)
(require 'emacspire-keys)

;;;; Org — the regression behind the crash in the previous configuration

(defun emacspire-modules-test--org-config (general-dir work-dir)
  "Return config.yml text with a general Org root and a work environment."
  (format (concat "org:\n  directory: %s\nenvironments:\n  work:\n"
                  "    org-directory: %s\n    org-agenda-files:\n      - %s/work.org\n")
          general-dir work-dir work-dir))

(defun emacspire-modules-test--load (text env)
  "Load config TEXT as environment ENV, through a temporary file."
  (let ((file (emacspire-test-write-file text)))
    (unwind-protect
        (emacspire-test-with-environment env
          (emacspire-config-load file))
      (delete-file file))))

(ert-deftest emacspire-org-directory-is-a-string-in-the-work-environment ()
  (let* ((work (emacspire-test-temp-dir))
         (general (emacspire-test-temp-dir)))
    (emacspire-modules-test--load (emacspire-modules-test--org-config general work) "work")
    (let ((dir (emacspire-org-directory)))
      (should (stringp dir))
      (should (equal (file-name-as-directory work) (file-name-as-directory dir))))))

(ert-deftest emacspire-org-directory-falls-back-to-the-general-root ()
  (let* ((work (emacspire-test-temp-dir))
         (general (emacspire-test-temp-dir)))
    (emacspire-modules-test--load (emacspire-modules-test--org-config general work) "home")
    (should (equal (file-name-as-directory general)
                   (file-name-as-directory (emacspire-org-directory))))))

(ert-deftest emacspire-org-agenda-files-prefer-the-environment-list ()
  (let* ((work (emacspire-test-temp-dir))
         (general (emacspire-test-temp-dir)))
    (emacspire-modules-test--load (emacspire-modules-test--org-config general work) "work")
    (should (equal (list (expand-file-name "work.org" work))
                   (emacspire-org-agenda-files)))))

(ert-deftest emacspire-org-configure-creates-root-and-sets-variables ()
  (require 'org)
  (let* ((work (expand-file-name "fresh-org-root" (emacspire-test-temp-dir))))
    (emacspire-modules-test--load (emacspire-modules-test--org-config work work) "work")
    (should-not (file-directory-p work))
    (emacspire-org-configure)
    (should (file-directory-p work))
    (should (equal (file-name-as-directory work)
                   (file-name-as-directory org-directory)))
    (should (equal (expand-file-name "inbox.org" work) org-default-notes-file))))

(ert-deftest emacspire-org-capture-templates-are-complete-and-unique ()
  (let* ((templates (emacspire-org-capture-templates))
         (keys (mapcar #'car templates)))
    (should (= 4 (length templates)))
    (should (= (length keys) (length (delete-dups (copy-sequence keys)))))))

(ert-deftest emacspire-org-confirms-babel-for-files-outside-home ()
  (with-temp-buffer
    (should (emacspire-org-confirm-babel-p "python" "print(1)")))
  (with-temp-buffer
    (setq buffer-file-name (expand-file-name "notes.org" (expand-file-name "~/")))
    (should-not (emacspire-org-confirm-babel-p "python" "print(1)"))
    (setq buffer-file-name nil)))

;;;; Project root — one definition, used everywhere

(ert-deftest emacspire-project-root-finds-the-git-repository ()
  (skip-unless (executable-find "git"))
  (let* ((root (file-truename (emacspire-test-temp-dir)))
         (sub (expand-file-name "src/deep/" root)))
    (make-directory sub t)
    (let ((default-directory root))
      (call-process "git" nil nil nil "init" "--quiet"))
    (should (equal (file-name-as-directory root)
                   (file-name-as-directory (file-truename (emacspire-project-root sub)))))
    (should (equal (file-name-nondirectory (directory-file-name root))
                   (emacspire-project-name sub)))))

(ert-deftest emacspire-project-root-is-nil-outside-any-project ()
  (let ((lonely (file-truename (emacspire-test-temp-dir))))
    (should-not (emacspire-project-root lonely))))

;;;; Font

(ert-deftest emacspire-font-prefers-the-configured-family ()
  (should (equal "JetBrains Mono"
                 (emacspire-font-choose "JetBrains Mono"
                                        '("JetBrains Mono" "Iosevka")))))

(ert-deftest emacspire-font-falls-back-in-order-when-missing ()
  (should (equal "Iosevka"
                 (emacspire-font-choose "Nope" '("Iosevka" "Monospace")
                                        '("Cascadia Code" "Iosevka")))))

(ert-deftest emacspire-font-returns-nil-when-nothing-matches ()
  (should-not (emacspire-font-choose "Nope" '("Other") '("Missing"))))

;;;; Theme

(ert-deftest emacspire-theme-mode-follows-the-clock ()
  (should (eq 'dark (emacspire-theme-mode-for-hour 20 19 7)))
  (should (eq 'dark (emacspire-theme-mode-for-hour 3 19 7)))
  (should (eq 'light (emacspire-theme-mode-for-hour 8 19 7)))
  (should (eq 'light (emacspire-theme-mode-for-hour 18 19 7))))

(ert-deftest emacspire-theme-follows-the-environment-override ()
  (let ((text (concat "general:\n  theme: ef-dark\nenvironments:\n"
                      "  work:\n    theme: ef-light\n")))
    (emacspire-modules-test--load text "work")
    (should (eq 'ef-light (emacspire-theme-configured)))
    (emacspire-modules-test--load text "home")
    (should (eq 'ef-dark (emacspire-theme-configured)))))

;;;; Keys

(ert-deftest emacspire-keys-record-and-detect-conflicts ()
  (let ((emacspire-keys--bindings nil)
        (emacspire-keys--conflicts nil))
    (unwind-protect
        (progn
          (emacspire-keys-define "C-c Z z" #'ignore "first")
          (emacspire-keys-define "C-c Z z" #'identity "second")
          (should (= 1 (length emacspire-keys--conflicts)))
          (should (= 1 (length emacspire-keys--bindings))))
      (global-unset-key (kbd "C-c Z z")))))

(ert-deftest emacspire-keys-skip-missing-commands-instead-of-binding-them ()
  (let ((emacspire-keys--bindings nil)
        (emacspire-keys--skipped nil))
    (should-not (emacspire-keys-define "C-c Z y" 'emacspire-no-such-command-xyz "x"))
    (should (assoc "C-c Z y" emacspire-keys--skipped))
    (should-not (lookup-key global-map (kbd "C-c Z y")))))

(ert-deftest emacspire-keys-declared-defaults-are-bound ()
  (should (eq 'emacspire-config-reload (lookup-key global-map (kbd "C-c R")))))

(ert-deftest emacspire-keys-markdown-lists-every-binding ()
  (let ((markdown (emacspire-keys-markdown)))
    (should (string-match-p "`C-c R`" markdown))
    (should (string-match-p "| Key | Command" markdown))))

(provide 'emacspire-modules-test)
;;; emacspire-modules-test.el ends here
