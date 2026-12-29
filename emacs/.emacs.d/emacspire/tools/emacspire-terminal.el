;;; emacspire-terminal.el --- Terminals: vterm, installed on first use, and eshell -*- lexical-binding: t; -*-

;;; Commentary:

;; vterm is the fast terminal, but it compiles a native module, so it is
;; installed the first time it is opened, never at startup.  eshell is built
;; into Emacs and always available.  terminal.* settings configure both.

;;; Code:

(require 'emacspire-config)
(require 'emacspire-kernel)

(defvar emacspire-packages-ready)
(defvar vterm-max-scrollback)
(defvar vterm-kill-buffer-on-exit)
(declare-function straight-use-package "straight")
(declare-function vterm "vterm")

;; Set before vterm loads: its own definitions keep these values.
(defun emacspire-terminal--apply ()
  "Set the vterm options from config.yml.  Runs at load and on reload."
  (setq vterm-max-scrollback (emacspire-config-get "terminal.max-scrollback" 100000)
        vterm-kill-buffer-on-exit (emacspire-config-get "terminal.kill-buffer-on-exit" t)))

(emacspire-terminal--apply)
(add-hook 'emacspire-config-reload-hook #'emacspire-terminal--apply)

(defun emacspire-terminal--require-enabled ()
  "Stop with a clear message unless terminals are enabled."
  (unless (emacspire-config-get "terminal.enable" t)
    (user-error "Terminals are off (terminal.enable in config.yml)")))

;; vterm's native module is built from its source with CMake.  These are what the build
;; needs: a program or a header, with the install line for apt and for brew.
(defconst emacspire-terminal--vterm-requirements
  '((program "cmake"      "sudo apt install cmake"        "brew install cmake")
    (program "libtoolize" "sudo apt install libtool-bin"  "brew install libtool")
    (header  "vterm.h"    "sudo apt install libvterm-dev" "brew install libvterm"))
  "What building vterm needs: a program or a header, and its install line.")

(defun emacspire-terminal--header-present-p (name)
  "Non-nil when the header NAME is in one of the usual include folders."
  (cl-some (lambda (dir) (file-exists-p (expand-file-name name dir)))
           '("/usr/include" "/usr/local/include" "/opt/homebrew/include" "/opt/local/include")))

(defun emacspire-terminal--missing-vterm-requirements ()
  "Return (NAME . INSTALL-LINE) for each requirement of vterm that is missing."
  (let (missing)
    (dolist (requirement emacspire-terminal--vterm-requirements)
      (pcase-let ((`(,kind ,name ,apt ,brew) requirement))
        (unless (if (eq kind 'program)
                    (executable-find name)
                  (emacspire-terminal--header-present-p name))
          (push (cons name (if (eq system-type 'darwin) brew apt)) missing))))
    (nreverse missing)))

(defun emacspire-terminal--check-vterm-requirements ()
  "Stop with the missing requirements, and how to install each one, if any."
  (let ((missing (emacspire-terminal--missing-vterm-requirements)))
    (when missing
      (user-error "vterm cannot be built: missing %s.  Install: %s"
                  (mapconcat #'car missing ", ")
                  (mapconcat #'cdr missing "; ")))))

(defun emacspire-terminal--vterm-repo ()
  "Return the folder straight.el keeps the vterm source in."
  (if (fboundp 'straight--repos-dir)
      (straight--repos-dir "emacs-libvterm")
    (expand-file-name "straight/repos/emacs-libvterm" user-emacs-directory)))

(defun emacspire-terminal--build-vterm-module (repo)
  "Build vterm-module in REPO with CMake, when it is not built yet.
The build log is var/vterm-build.log.  A build that leaves no module stops with
the path of that log."
  (let ((module (expand-file-name "vterm-module.so" repo))
        (log (expand-file-name "vterm-build.log" emacspire-var-directory)))
    (unless (file-exists-p module)
      (make-directory emacspire-var-directory t)
      (message "Building the vterm module, once: this takes a minute or two...")
      (call-process "sh" nil nil nil "-c"
                    (format "cd %s && cmake -S . -B build -DCMAKE_BUILD_TYPE=Release >%s 2>&1 && cmake --build build --target all >>%s 2>&1"
                            (shell-quote-argument repo)
                            (shell-quote-argument log) (shell-quote-argument log)))
      (unless (file-exists-p module)
        (user-error "The vterm module did not build; see %s" log)))))

(defun emacspire-terminal--ensure-vterm ()
  "Make the vterm module loadable: build it once, then put its folder on the
load path.  The source folder is kept on the load path, not only the build
folder, because straight.el rebuilds the build folder and removes files copied
into it, so vterm still loads its module after a restart."
  (let ((repo (emacspire-terminal--vterm-repo)))
    (emacspire-terminal--build-vterm-module repo)
    (add-to-list 'load-path repo)))

(defun emacspire-terminal-vterm ()
  "Open a vterm terminal, installing and building vterm the first time.
The requirements are checked first, so a missing tool stops with its install
line before any download starts."
  (interactive)
  (emacspire-terminal--require-enabled)
  (unless (featurep 'vterm)
    (unless (and (boundp 'emacspire-packages-ready) emacspire-packages-ready)
      (user-error "Packages are not ready: see M-x emacspire-health-show"))
    (emacspire-terminal--check-vterm-requirements)
    (straight-use-package 'vterm)
    (emacspire-terminal--ensure-vterm)
    (require 'vterm))
  (call-interactively #'vterm))

(defun emacspire-terminal-eshell ()
  "Open an eshell shell."
  (interactive)
  (emacspire-terminal--require-enabled)
  (eshell))

(provide 'emacspire-terminal)
;;; emacspire-terminal.el ends here
