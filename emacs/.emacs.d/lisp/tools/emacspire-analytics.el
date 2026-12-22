;;; emacspire-analytics.el --- Lines of code and git activity, with argument lists only -*- lexical-binding: t; -*-

;;; Commentary:

;; Lines of code come from tokei or cloc when one is installed, and from a
;; built-in counter when neither is.  Each external tool is run with an argument
;; list, never a shell string, so a folder name cannot change the command.  The
;; folders to skip come from analytics.exclude-dirs.  Git activity counts the
;; commits of each author over the last thirty days.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'emacspire-config)
(require 'emacspire-project)

(defun emacspire-analytics-tool ()
  "Return the line counter to use: tokei, cloc or elisp.
analytics.loc-tool names one; auto takes the first one that is installed."
  (let ((chosen (emacspire-config-get "analytics.loc-tool" 'auto)))
    (if (eq chosen 'auto)
        (cond ((executable-find "tokei") 'tokei)
              ((executable-find "cloc") 'cloc)
              (t 'elisp))
      chosen)))

(defun emacspire-analytics--tool-arguments (tool root excludes)
  "Return (PROGRAM ARGUMENT...) to run TOOL on ROOT.
The folders in EXCLUDES are skipped.  Return nil for the built-in counter."
  (pcase tool
    ('tokei
     (append (list "tokei")
             (apply #'append (mapcar (lambda (dir) (list "--exclude" dir))
             excludes))
             (list root)))
    ('cloc
     (append (list "cloc" "--quiet")
             (and excludes (list (concat "--exclude-dir=" (string-join
             excludes ","))))
             (list root)))
    (_ nil)))

(defun emacspire-analytics--walk (dir excludes visit)
  "Call VISIT on every regular file under DIR, skipping EXCLUDES and hidden
  entries."
  (dolist (name (directory-files dir nil "\\`[^.]" t))
    (let ((path (expand-file-name name dir)))
      (cond ((member name excludes) nil)
            ((file-symlink-p path) nil)
            ((file-directory-p path)
             (emacspire-analytics--walk path excludes visit))
            ((file-regular-p path) (funcall visit path))))))

(defun emacspire-analytics--line-count (file)
  "Return the number of lines in FILE, or nil when it is too large or not text."
  (when (< (file-attribute-size (file-attributes file)) (* 2 1024 1024))
    (with-temp-buffer
      (insert-file-contents file)
      (unless (search-forward (string 0) nil t)
        (count-lines (point-min) (point-max))))))

(defun emacspire-analytics-count-lines (root excludes)
  "Count the lines of the text files under ROOT, skipping EXCLUDES.
Return rows of (EXTENSION FILES LINES), most lines first."
  (let ((table (make-hash-table :test 'equal)))
    (emacspire-analytics--walk
     root excludes
     (lambda (file)
       (let ((lines (emacspire-analytics--line-count file))
             (extension (or (file-name-extension file) "(none)")))
         (when lines
           (let ((entry (or (gethash extension table)
                            (puthash extension (cons 0 0) table))))
             (setcar entry (1+ (car entry)))
             (setcdr entry (+ (cdr entry) lines)))))))
    (let (rows)
      (maphash (lambda (extension entry)
                 (push (list extension (car entry) (cdr entry)) rows))
               table)
      (sort rows (lambda (a b) (> (nth 2 a) (nth 2 b)))))))

(defun emacspire-analytics--git-arguments (since)
  "Return the git arguments that list the author of each commit since SINCE."
  (list "log" (concat "--since=" since) "--format=%an"))

(defun emacspire-analytics-author-counts (output)
  "Count the author names in OUTPUT, one per line.  Most commits first."
  (let ((counts (make-hash-table :test 'equal)))
    (dolist (name (split-string output "\n" t))
      (puthash name (1+ (gethash name counts 0)) counts))
    (let (rows)
      (maphash (lambda (name count) (push (cons name count) rows)) counts)
      (sort rows (lambda (a b) (> (cdr a) (cdr b)))))))

(defun emacspire-analytics-loc ()
  "Show the lines of code of the project, by file type."
  (interactive)
  (let* ((root (or (emacspire-project-root) default-directory))
         (tool (emacspire-analytics-tool))
         (excludes (emacspire-config-get "analytics.exclude-dirs" nil))
         (buffer (get-buffer-create "*emacspire loc*")))
    (with-current-buffer buffer
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (format "Lines of code in %s, counted with %s\n\n" root tool))
        (if (eq tool 'elisp)
            (progn
              (insert (format "%-14s %8s %10s\n" "extension" "files" "lines"))
              (dolist (row (emacspire-analytics-count-lines root excludes))
                (insert (format "%-14s %8d %10d\n" (nth 0 row) (nth 1 row)
                (nth 2 row))))
              (insert "\nInstall tokei or cloc for a fuller count.\n"))
          (let ((command (emacspire-analytics--tool-arguments tool root
          excludes)))
            (unless (executable-find (car command))
              (user-error "%s is not installed" (car command)))
            (apply #'call-process (car command) nil t nil (cdr command))))
        (special-mode)))
    (pop-to-buffer buffer)))

(defun emacspire-analytics-git-activity ()
  "Show how many commits each author made in the last thirty days."
  (interactive)
  (unless (executable-find "git")
    (user-error "git is not installed"))
  (let* ((root (or (emacspire-project-root) default-directory))
         (output (with-temp-buffer
                   (let ((default-directory root))
                     (unless (zerop (apply #'call-process "git" nil t nil
                                           (emacspire-analytics--git-arguments "30.days.ago")))
                       (user-error "%s is not a git repository" root)))
                   (buffer-string)))
         (rows (emacspire-analytics-author-counts output)))
    (with-current-buffer (get-buffer-create "*emacspire commits*")
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (format "Commits in the last 30 days, in %s\n\n" root))
        (if rows
            (dolist (row rows)
              (insert (format "%6d  %s\n" (cdr row) (car row))))
          (insert "No commits in the last 30 days.\n"))
        (special-mode))
      (pop-to-buffer (current-buffer)))))

(provide 'emacspire-analytics)
;;; emacspire-analytics.el ends here
