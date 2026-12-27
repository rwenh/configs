;;; emacspire-lsp-test.el --- Eglot starts only where a server can run -*- lexical-binding: t; -*-

;;; Code:

(require 'emacspire-test-helper)
(require 'emacspire-lsp)
(require 'eglot nil t)

(defmacro emacspire-lsp-test--in-elisp-buffer (&rest body)
  "Run BODY in a temporary Emacs Lisp buffer."
  (declare (indent 0))
  `(with-temp-buffer
     (emacs-lisp-mode)
     ,@body))

(ert-deftest emacspire-lsp-a-mode-without-a-server-starts-nothing ()
  (let ((eglot-server-programs nil) (started nil) (emacspire-runtime-errors nil))
    (emacspire-lsp-test--in-elisp-buffer
      (cl-letf (((symbol-function 'eglot-ensure) (lambda () (setq started t))))
        (emacspire-lsp--ensure-eglot)))
    (should-not started)
    (should-not emacspire-runtime-errors)))

(ert-deftest emacspire-lsp-a-listed-but-missing-server-starts-nothing ()
  (let ((eglot-server-programs '(((emacs-lisp-mode) . ("emacspire-no-such-server"))))
        (started nil))
    (emacspire-lsp-test--in-elisp-buffer
      (cl-letf (((symbol-function 'eglot-ensure) (lambda () (setq started t))))
        (emacspire-lsp--ensure-eglot)))
    (should-not started)))

(ert-deftest emacspire-lsp-a-listed-installed-server-starts-eglot ()
  (let ((eglot-server-programs '(((emacs-lisp-mode) . ("sh"))))
        (started nil))
    (emacspire-lsp-test--in-elisp-buffer
      (cl-letf (((symbol-function 'eglot-ensure) (lambda () (setq started t))))
        (emacspire-lsp--ensure-eglot)))
    (should started)))

(ert-deftest emacspire-lsp-an-eglot-error-propagates-instead-of-being-swallowed ()
  (let ((eglot-server-programs '(((emacs-lisp-mode) . ("sh")))))
    (emacspire-lsp-test--in-elisp-buffer
      (cl-letf (((symbol-function 'eglot-ensure) (lambda () (error "eglot broke"))))
        (should-error (emacspire-lsp--ensure-eglot) :type 'error)))))

(ert-deftest emacspire-lsp-start-records-an-eglot-failure-and-keeps-the-buffer ()
  (let ((eglot-server-programs '(((emacs-lisp-mode) . ("sh"))))
        (emacspire-runtime-errors nil))
    (emacspire-lsp-test--in-elisp-buffer
      (cl-letf (((symbol-function 'eglot-ensure) (lambda () (error "eglot broke")))
                ((symbol-function 'emacspire-lsp--worth-starting-p) (lambda () t)))
        (should-not (emacspire-lsp--start))))
    (should (member "language server start" (mapcar #'car emacspire-runtime-errors)))))

(ert-deftest emacspire-lsp-commands-are-eglot-commands ()
  (should (eq 'eglot-rename (emacspire-lsp-command 'rename)))
  (should (eq 'eglot-code-actions (emacspire-lsp-command 'actions))))

(ert-deftest emacspire-keys-lsp-commands-match-the-lsp-module ()
  (dolist (action '(rename actions diagnostics))
    (should (eq (emacspire-lsp-command action) (emacspire-keys--lsp action)))))

(provide 'emacspire-lsp-test)
;;; emacspire-lsp-test.el ends here
