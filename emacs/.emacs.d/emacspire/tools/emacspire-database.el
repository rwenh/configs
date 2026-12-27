;;; emacspire-database.el --- SQL connections from config.yml, passwords from auth-sources -*- lexical-binding: t; -*-

;;; Commentary:

;; Connections are described in config.yml under database.connections.  The
;; passwords are never written there: they come from auth-sources (for example
;; ~/.authinfo.gpg), when a connection is opened.  sql.el does the rest.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'emacspire-config)

(defvar sql-connection-alist)
(declare-function sql-connect "sql")
(declare-function auth-source-search "auth-source")

(defun emacspire-database--group (children)
  "Group CHILDREN into (NAME . SETTINGS) pairs.
A child is (\"NAME.SETTING\" . VALUE), as `emacspire-config-children' gives
them.  SETTINGS is an alist keyed by setting name, such as host or product."
  (let (groups)
    (dolist (child children)
      (let ((dot (string-search "." (car child))))
        (when dot
          (let* ((name (substring (car child) 0 dot))
                 (key (intern (substring (car child) (1+ dot))))
                 (group (assoc name groups)))
            (if group
                (setcdr group (cons (cons key (cdr child)) (cdr group)))
              (push (list name (cons key (cdr child))) groups))))))
    (mapcar (lambda (group) (cons (car group) (cdr group))) (nreverse groups))))

(defun emacspire-database-connections ()
  "Return the configured connections as (NAME . SETTINGS) pairs."
  (emacspire-database--group (emacspire-config-children "database.connections")))

(defun emacspire-database--password (host user)
  "Return the password for HOST and USER from auth-sources, or nil."
  (let* ((found (car (auth-source-search :host host :user user
                                         :require '(:secret) :max 1)))
         (secret (and found (plist-get found :secret))))
    (if (functionp secret) (funcall secret) secret)))

(defun emacspire-database--entry (name settings password)
  "Return the sql-connection-alist entry for NAME, from SETTINGS and PASSWORD."
  (let ((product (intern (or (cdr (assq 'product settings)) "postgres"))))
    (list name
          (list 'sql-product (list 'quote product))
          (list 'sql-server (cdr (assq 'host settings)))
          (list 'sql-port (cdr (assq 'port settings)))
          (list 'sql-database (cdr (assq 'database settings)))
          (list 'sql-user (cdr (assq 'user settings)))
          (list 'sql-password password))))

(defun emacspire-database-connect (name)
  "Open the configured connection NAME in sql.el."
  (interactive
   (let ((names (mapcar #'car (emacspire-database-connections))))
     (unless names
       (user-error "No connections are configured (database.connections)"))
     (list (completing-read "Connection: " names nil t nil nil
                            (emacspire-config-get "database.default-connection")))))
  (require 'sql)
  (let* ((settings (cdr (assoc name (emacspire-database-connections))))
         (password (emacspire-database--password
                    (cdr (assq 'host settings)) (cdr (assq 'user settings))))
         (sql-connection-alist
          (cons (emacspire-database--entry name settings password)
                sql-connection-alist)))
    (sql-connect name name)))

(defun emacspire-database-repl ()
  "Open the default connection as the SQL REPL, and return its buffer."
  (call-interactively #'emacspire-database-connect)
  (get-buffer "*SQL*"))

(provide 'emacspire-database)
;;; emacspire-database.el ends here
