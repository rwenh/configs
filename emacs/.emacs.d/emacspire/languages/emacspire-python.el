;;; emacspire-python.el --- Python: run, REPL, tests and debugging -*- lexical-binding: t; -*-

;;; Commentary:

;; Python is built into Emacs: python-mode, and python-ts-mode when its grammar
;; is installed.  pyright or pylsp serves the code, IPython or python3 runs the
;; REPL, and pytest runs the tests.  Nothing here installs anything.

;;; Code:

(require 'emacspire-lang-registry)

(declare-function run-python "python")
(defvar python-indent-offset)
(defvar dap-python-debugger)

(defun emacspire-lang-python-setup ()
  "Python buffer settings: four-space indentation."
  (setq-local python-indent-offset 4))

(defun emacspire-lang-python-repl ()
  "Start the Python REPL, IPython when installed, and return its buffer."
  (let ((interpreter (or (executable-find "ipython")
                         (executable-find "python3")
                         "python")))
    (run-python interpreter nil nil)
    (get-buffer "*Python*")))

;; dap-mode defaults to ptvsd, which this configuration does not install.  Set
;; the debugger when dap-python loads, so a debug session uses debugpy.
(with-eval-after-load 'dap-python
  (setq dap-python-debugger 'debugpy))

(emacspire-lang-define "python"
  :files '("\\.pyw?\\'")
  :markers '("pyproject.toml" "setup.py" "requirements.txt")
  :modes '(python-mode python-ts-mode)
  :grammar 'python
  :servers '(("pyright-langserver" "--stdio") ("pylsp"))
  :run "python3 %f"
  :repl '("ipython" "python3")
  :repl-function 'emacspire-lang-python-repl
  :repl-buffer "*Python*"
  :test '(:file "pytest -v %f" :project "pytest -v" :point "pytest -v -k %s")
  :debug '(:provider dap-python)
  :setup 'emacspire-lang-python-setup)

(provide 'emacspire-python)
;;; emacspire-python.el ends here
