;;; emacspire-sql.el --- SQL: sql-mode, sqls, and connections from config -*- lexical-binding: t; -*-

;;; Commentary:

;; SQL is built into Emacs (sql-mode).  sqls serves the code.  The REPL is a
;; connection from config.yml, opened by the database module, so credentials
;; stay in auth-sources and never in the configuration.

;;; Code:

(require 'emacspire-lang-registry)

(declare-function emacspire-database-repl "emacspire-database")

(emacspire-lang-define "sql"
  :modes '(sql-mode)
  :servers '(("sqls"))
  :repl-function 'emacspire-database-repl
  :repl-buffer "*SQL*")

(provide 'emacspire-sql)
;;; emacspire-sql.el ends here
