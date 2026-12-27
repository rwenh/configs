;;; emacspire-spelling.el --- Spell checking with Ispell and Flyspell -*- lexical-binding: t; -*-

;;; Commentary:

;; Flyspell and Ispell ship with Emacs, so this module needs no package.  The
;; checker is chosen from what is installed (aspell first, then hunspell), and
;; the dictionary comes from spelling.language.  Flyspell is turned on only when
;; both the checker and that dictionary are installed.  Otherwise nothing is
;; turned on, the reason is recorded, and the health report says what to install.
;;
;; It loads at startup, unlike the language modules, because the hooks that turn
;; Flyspell on in new buffers must be in place before the first buffer opens.
;; Finding the checker and its dictionary costs a few milliseconds.  Flyspell
;; itself starts only when a buffer of the right kind opens.
;;
;; It does not pick a dictionary per buffer, check grammar, or install a checker
;; or a dictionary.  One language applies to every buffer, and the health report
;; names the package to install.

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

(defun emacspire-spelling--aspell-names (output)
  "Return the dictionary names in OUTPUT from `aspell dicts', one bare name a line."
  (let (names)
    (dolist (line (split-string output "\n" t))
      (let ((line (string-trim line)))
        (when (string-match-p "\\`[A-Za-z_-]+\\'" line)
          (push line names))))
    (nreverse names)))

(defun emacspire-spelling--hunspell-names (output)
  "Return the dictionary names in OUTPUT from `hunspell -D'.
Hunspell prints its search path first, then the dictionaries under the
AVAILABLE DICTIONARIES heading, one absolute path each.  Only lines in that
section are dictionaries, so a search-path line is never read as one."
  (let ((in-section nil)
        names)
    (dolist (line (split-string output "\n" t))
      (let ((line (string-trim line)))
        (cond ((string-prefix-p "AVAILABLE DICTIONARIES" line)
               (setq in-section t))
              ((and in-section (string-prefix-p "/" line))
               (push (file-name-nondirectory line) names)))))
    (nreverse names)))

(defun emacspire-spelling--parse-dictionaries (program output)
  "Return the dictionary names in OUTPUT, the listing that PROGRAM printed."
  (if (string-suffix-p "aspell" program)
      (emacspire-spelling--aspell-names output)
    (emacspire-spelling--hunspell-names output)))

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
runtime error, so the health report and the timeline show it.  Runs at load.
A reload goes through `emacspire-spelling-reload', which also updates the
buffers that are already open."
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

(defun emacspire-spelling--governed-p ()
  "Non-nil when the current buffer is one spell checking applies to.
These are the buffers the text and programming hooks reach."
  (derived-mode-p 'text-mode 'prog-mode))

(defun emacspire-spelling--sync-buffer (on)
  "Bring the current buffer in line with ON, the result of setup.
When ON, turn on the Flyspell mode the hooks would have chosen, unless it is
already on.  When not ON, turn off any Flyspell mode that is on."
  (cond
   (on
    (cond
     ((not (emacspire-spelling--governed-p)) nil)
     ((derived-mode-p 'text-mode)
      (unless (bound-and-true-p flyspell-mode)
        (emacspire-spelling--with-locale #'flyspell-mode)))
     ((not (bound-and-true-p flyspell-prog-mode))
      (emacspire-spelling--with-locale #'flyspell-prog-mode))))
   ((bound-and-true-p flyspell-mode) (flyspell-mode -1))
   ((bound-and-true-p flyspell-prog-mode) (flyspell-prog-mode -1))))

(defun emacspire-spelling--sync-buffers (on)
  "Apply ON to every open buffer.  A failure in one buffer is recorded and skipped."
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (emacspire-guard "spelling"
        (emacspire-spelling--sync-buffer on)))))

(defun emacspire-spelling-reload ()
  "Apply the spelling settings after a reload, to open buffers and to new ones.
Runs from `emacspire-config-reload-hook'.  Load time only sets the hooks, so a
checker is not started in buffers that already exist at startup."
  (emacspire-spelling--sync-buffers (emacspire-spelling-setup)))

(emacspire-spelling-setup)
(add-hook 'emacspire-config-reload-hook #'emacspire-spelling-reload)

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
