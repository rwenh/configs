;;; tempel.eld --- Snippets for emacspire.  Plain text; keep it in git.
;;
;; Each template is (NAME ELEMENT...).  `q' marks where point ends up, `p'
;; prompts, and a Lisp form is evaluated.  See the tempel documentation.

(todo "TODO: " q)
(fixme "FIXME: " q)
(hack "HACK: " q)
(date (format-time-string "%Y-%m-%d"))
(note "NOTE: " q)
