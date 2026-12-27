;;; emacspire-rest.el --- HTTP requests from a buffer, with restclient -*- lexical-binding: t; -*-

;;; Commentary:

;; A scratch buffer in restclient-mode: write a request, send it with C-c C-c,
;; read the response beside it.  restclient is installed the first time the
;; scratch buffer opens, not at startup.

;;; Code:

(require 'emacspire-kernel)

(defvar emacspire-packages-ready)
(declare-function straight-use-package "straight")
(declare-function restclient-mode "restclient")

(defun emacspire-rest--ensure ()
  "Install and load restclient, the first time it is needed."
  (unless (featurep 'restclient)
    (unless (and (boundp 'emacspire-packages-ready) emacspire-packages-ready)
      (user-error "Packages are not ready: see M-x emacspire-health-show"))
    (straight-use-package 'restclient)
    (require 'restclient)))

(defun emacspire-rest-scratch ()
  "Open the HTTP scratch buffer.  Send the request at point with C-c C-c."
  (interactive)
  (emacspire-rest--ensure)
  (let ((buffer (get-buffer-create "*emacspire-http*")))
    (with-current-buffer buffer
      (unless (derived-mode-p 'restclient-mode)
        (restclient-mode))
      (when (zerop (buffer-size))
        (insert "# Requests are separated by blank lines.\n"
                "GET https://example.com\n")))
    (pop-to-buffer buffer)))

(provide 'emacspire-rest)
;;; emacspire-rest.el ends here
