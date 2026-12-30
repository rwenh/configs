;;; emacspire-safety.el --- Security policy and live audit -*- lexical-binding: t; -*-

;;; Commentary:

;; `emacspire-safety-apply' turns the security section of config.yml into live
;; variables.  `emacspire-safety-audit' does the opposite: it reads the live
;; variables and reports what is really in effect.  The audit never trusts the
;; config file, because a setting can be valid and still have no effect.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'emacspire-config)

(defvar gnutls-verify-error)
(defvar gnutls-min-prime-bits)
(defvar tls-checktrust)
(defvar network-security-level)
(defvar auth-sources)
(defvar custom-file)
(defvar user-init-file)

(defun emacspire-safety-apply ()
  "Apply the security section of config.yml.  Idempotent.  Return t."
  (let ((verify (emacspire-config-get "security.tls-verify" t))
        (prime-bits (emacspire-config-get "security.tls-min-prime-bits" 3072))
        (level (emacspire-config-get "security.network-security-level" 'high))
        (sources (emacspire-config-get "security.auth-sources" nil)))
    (when (require 'gnutls nil t)
      (setq gnutls-verify-error verify
            gnutls-min-prime-bits prime-bits))
    (setq tls-checktrust verify
          network-security-level level)
    (require 'auth-source)
    (setq auth-sources sources)
    t))

(defun emacspire-safety-audit ()
  "Check the live Emacs state against policy.
Return a list of (STATUS . TEXT), where STATUS is `ok', `warn' or `fail'."
  (let (items)
    (push (cond ((not (boundp 'gnutls-verify-error))
                 (cons 'warn "TLS: gnutls is not loaded, so certificate checks are unknown"))
                (gnutls-verify-error (cons 'ok "TLS: certificates are verified"))
                (t (cons 'fail "TLS: certificate verification is OFF")))
          items)
    (push (cond ((not (boundp 'gnutls-min-prime-bits))
                 (cons 'warn "TLS: minimum prime size is not set"))
                ((>= gnutls-min-prime-bits 3072)
                 (cons 'ok (format "TLS: minimum prime size is %d bits" gnutls-min-prime-bits)))
                ((>= gnutls-min-prime-bits 2048)
                 (cons 'warn (format "TLS: minimum prime size is %d bits; 3072 is recommended"
                                     gnutls-min-prime-bits)))
                (t (cons 'fail (format "TLS: minimum prime size is only %d bits"
                                       gnutls-min-prime-bits))))
          items)
    ;; straight.el installs packages from git and never reads
    ;; `package-check-signature', which belongs to package.el.  No setting can
    ;; make a signature check pass here, so this is information, not a warning:
    ;; it stays true on every machine, and a permanent warning teaches people to
    ;; ignore the health report.
    (push (cons 'info
                (if (file-exists-p (expand-file-name "emacspire.lock.el" user-emacs-directory))
                    "Signatures: not verified; straight.el installs from git. Integrity rests on the pinned bootstrap and the lock file emacspire.lock.el"
                  "Signatures: not verified; straight.el installs from git. Only the bootstrap is pinned: no lock file is present, so packages follow git HEAD"))
          items)
    (unless (eq (emacspire-config-get "security.package-signatures" 'require) 'require)
      (push (cons 'info "security.package-signatures is set, but straight.el never reads it, so it has no effect")
            items))
    (push (if (cl-some (lambda (source)
                         (and (stringp source) (string-match-p "\\.\\(gpg\\|age\\)\\'" source)))
                       (and (boundp 'auth-sources) auth-sources))
              (cons 'ok "Secrets: an encrypted credential file is configured")
            (cons 'warn "Secrets: no encrypted credential file (.gpg or .age) is configured"))
          items)
    ;; A plaintext source is read whenever it exists, so one listed next to an
    ;; encrypted file is still a warning.  Symbols name built-in sources and are
    ;; not files, so only strings are checked.
    (let ((plain (cl-remove-if-not
                  (lambda (source)
                    (and (stringp source)
                         (not (string-match-p "\\.\\(gpg\\|age\\)\\'" source))))
                  (and (boundp 'auth-sources) auth-sources))))
      (push (if plain
                (cons 'warn (format "Secrets: plaintext credential source listed: %s"
                                    (mapconcat #'identity plain ", ")))
              (cons 'ok "Secrets: no plaintext credential source is listed"))
            items))
    (push (if (executable-find "gpg")
              (cons 'ok "Secrets: gpg is available")
            (cons 'warn "Secrets: gpg was not found on PATH"))
          items)
    ;; The signature line above is information.  Whether packages are pinned is
    ;; a real gap until the lock is committed, so it is a warning.
    (push (if (file-exists-p (expand-file-name "emacspire.lock.el" user-emacs-directory))
              (cons 'ok "Packages: pinned by emacspire.lock.el")
            (cons 'warn "Packages: no emacspire.lock.el, so packages follow git HEAD; commit the lock"))
          items)
    (push (if (and (boundp 'custom-file) custom-file
                   (not (and (boundp 'user-init-file) user-init-file
                             (equal (file-truename custom-file)
                                    (file-truename user-init-file)))))
              (cons 'ok "Hygiene: custom settings are kept out of init.el")
            (cons 'warn "Hygiene: custom settings are written into init.el"))
          items)
    (push (if (executable-find "git")
              (cons 'ok "Bootstrap: git is available for pinned checkouts")
            (cons 'fail "Bootstrap: git is missing, so packages cannot be installed"))
          items)
    (nreverse items)))

(defun emacspire-safety-show ()
  "Show the security audit in a buffer."
  (interactive)
  (with-current-buffer (get-buffer-create "*emacspire safety*")
    (let ((inhibit-read-only t))
      (erase-buffer)
      (insert "emacspire security audit\n\n")
      (dolist (item (emacspire-safety-audit))
        (insert (format "  [%-4s] %s\n" (upcase (symbol-name (car item))) (cdr item))))
      (special-mode))
    (pop-to-buffer (current-buffer))))

(add-hook 'emacspire-config-reload-hook #'emacspire-safety-apply)

(provide 'emacspire-safety)
;;; emacspire-safety.el ends here
