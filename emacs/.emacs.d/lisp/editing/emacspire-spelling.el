;;; emacspire-spelling.el --- Spell checking with Ispell and Flyspell -*- lexical-binding: t; -*-

;;; Commentary:

;; Flyspell and Ispell ship with Emacs, so this module needs no package.  The
;; checker is chosen from what is installed (aspell first, then hunspell), and
;; the dictionary comes from spelling.language.  Flyspell is turned on only when
;; both the checker and that dictionary are installed.  Otherwise nothing is
;; turned on, the reason is recorded, and the health report says what to install.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'emacspire-kernel)
(require 'emacspire-config)
(require 'emacspire-health)

;; Flyspell's commands are autoloaded here, so their keys can be bound without
;; loading Flyspell, which fails when its dictionary is missing.
(autoload 'flyspell-buffer "flyspell" "Spell-check the whole buffer." t)
(autoload 'flyspell-auto-correct-word "flyspell" "Correct the word before point." t)

(defvar ispell-program-name)
(defvar ispell-dictionary)

(defun emacspire-spelling-program ()
  "Return the spell checker to use, preferring aspell.
Return nil when neither aspell nor hunspell is installed."
  (cl-find-if #'executable-find '("aspell" "hunspell")))

(defun emacspire-spelling--parse-dictionaries (program output)
  "Return the dictionary names in OUTPUT, the listing that PROGRAM printed.
Hunspell lists each dictionary as a path, and aspell lists the bare names."
  (let ((aspell (string-suffix-p "aspell" program))
        names)
    (dolist (line (split-string output "\n" t))
      (let ((line (string-trim line)))
        (cond ((and (not aspell) (string-prefix-p "/" line))
               (push (file-name-nondirectory line) names))
              ((and aspell (string-match-p "\\`[A-Za-z_-]+\\'" line))
               (push line names)))))
    names))

(defun emacspire-spelling--installed-dictionaries (program)
  "Return the dictionary names that PROGRAM lists as installed."
  (with-temp-buffer
    (apply #'call-process program nil t nil
           (if (string-suffix-p "aspell" program) '("dicts") '("-D")))
    (emacspire-spelling--parse-dictionaries program (buffer-string))))

(defun emacspire-spelling--dictionary-installed-p (program language)
  "Non-nil when PROGRAM reports the dictionary LANGUAGE as installed."
  (and (member language (emacspire-spelling--installed-dictionaries program)) t))

(defun emacspire-spelling--with-locale (mode)
  "Call MODE, a Flyspell command, with a locale for the checker when LANG is unset.
Hunspell takes its default dictionary from LANG.  With LANG unset it names none,
and Emacs stops with a \"$LANG unset\" error.  The locale is given only while
Flyspell starts, so the rest of the session keeps its own environment."
  (let ((process-environment
         (if (or (getenv "LANG") (not (stringp ispell-dictionary)))
             process-environment
           (cons (format "LANG=%s.UTF-8" ispell-dictionary) process-environment))))
    (funcall mode)))

(defun emacspire-spelling--text-on ()
  "Turn Flyspell on in a text buffer."
  (emacspire-spelling--with-locale #'flyspell-mode))

(defun emacspire-spelling--prog-on ()
  "Turn Flyspell on in a programming buffer.
Only comments and strings are checked there."
  (emacspire-spelling--with-locale #'flyspell-prog-mode))

(defun emacspire-spelling--unhook ()
  "Stop turning Flyspell on in new buffers."
  (remove-hook 'text-mode-hook #'emacspire-spelling--text-on)
  (remove-hook 'prog-mode-hook #'emacspire-spelling--prog-on))

(defun emacspire-spelling-setup ()
  "Turn spell checking on or off to match the config.
Return non-nil when it is on.  It is on only when its checker and dictionary
are installed.  A configured dictionary that is missing is recorded as a
runtime error, so the health report and the timeline show it.  Runs at load
and on reload."
  (let ((program (emacspire-spelling-program))
        (language (emacspire-config-get "spelling.language" "en_US")))
    (cond
     ((not (emacspire-config-get "spelling.enable" t))
      (emacspire-spelling--unhook)
      nil)
     ((not program)                     ; the health report asks for a checker
      (emacspire-spelling--unhook)
      nil)
     ((not (emacspire-spelling--dictionary-installed-p program language))
      (emacspire-spelling--unhook)
      (emacspire--record-runtime-error
       "spelling"
       (format "dictionary %s is not installed for %s; spell checking stays off"
               language (file-name-nondirectory program)))
      nil)
     (t
      (setq ispell-program-name program
            ispell-dictionary language)
      (add-hook 'text-mode-hook #'emacspire-spelling--text-on)
      (add-hook 'prog-mode-hook #'emacspire-spelling--prog-on)
      t))))

(emacspire-spelling-setup)
(add-hook 'emacspire-config-reload-hook #'emacspire-spelling-setup)

(emacspire-health-register
 "spelling"
 (lambda ()
   (let ((program (emacspire-spelling-program))
         (language (emacspire-config-get "spelling.language" "en_US")))
     (cond
      ((not (emacspire-config-get "spelling.enable" t))
       (cons 'ok "spell checking is turned off"))
      ((not program)
       (cons 'warn "no spell checker found; install aspell or hunspell"))
      ((not (emacspire-spelling--dictionary-installed-p program language))
       (cons 'warn
             (format "dictionary %s is not installed for %s; install its dictionary package or set spelling.language"
                     language (file-name-nondirectory program))))
      (t (cons 'ok (format "checker: %s, dictionary: %s"
                           (file-name-nondirectory program) language)))))))
(provide 'emacspire-spelling)
;;; emacspire-spelling.el ends here
