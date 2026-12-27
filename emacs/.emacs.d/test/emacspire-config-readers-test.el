;;; emacspire-config-readers-test.el --- Claims that must stay true -*- lexical-binding: t; -*-

;;; Code:

(require 'emacspire-test-helper)
(require 'emacspire-config)
(require 'emacspire-keys)

(defun emacspire-calibration-test--sources ()
  "Return the text of every source file that may read a configuration key."
  (mapconcat
   (lambda (file)
     (with-temp-buffer
       (insert-file-contents file)
       (buffer-string)))
   (append (directory-files-recursively
            (expand-file-name "emacspire" emacspire-test-root) "\\.el\\'")
           (list (expand-file-name "init.el" emacspire-test-root)
                 (expand-file-name "early-init.el" emacspire-test-root)))
   "\n"))

(defun emacspire-calibration-test--count (text needle)
  "Return how many times NEEDLE occurs in TEXT."
  (let ((count 0) (start 0))
    (while (string-match (regexp-quote needle) text start)
      (setq count (1+ count)
            start (match-end 0)))
    count))

(ert-deftest emacspire-calibration-every-declared-key-has-a-reader ()
  "A declared setting that nothing reads is a lie in config.yml.
Each key must appear as a quoted string in code, besides its schema entry.
A dynamic prefix must be read too: its name, or a name followed by a dot,
appears in code besides its entry in the dynamic list."
  (let ((text (emacspire-calibration-test--sources))
        unread)
    (dolist (spec emacspire-config-schema)
      (unless (>= (emacspire-calibration-test--count
                   text (format "\"%s\"" (car spec)))
                  2)
        (push (car spec) unread)))
    (dolist (dynamic emacspire-config-dynamic)
      (let ((prefix (car dynamic)))
        (unless (>= (+ (emacspire-calibration-test--count text (format "\"%s\"" prefix))
                       (emacspire-calibration-test--count text (format "\"%s." prefix)))
                    2)
          (push (concat prefix ".*") unread))))
    (should-not unread)))

(require 'emacspire-project)

(defun emacspire-calibration-test--tree ()
  "Build a folder with repositories at known depths.  Return its path."
  (let ((root (file-name-as-directory (emacspire-test-temp-dir))))
    (dolist (repo '("a" "b/c" "node_modules/x" "d/e/f"))
      (make-directory (expand-file-name (concat repo "/.git") root) t))
    root))

(defun emacspire-calibration-test--config (text)
  "Load config TEXT as a temporary file, with no environment forced."
  (let ((file (emacspire-test-write-file text)))
    (unwind-protect
        (emacspire-test-with-environment nil
          (emacspire-config-load file))
      (delete-file file))))

(ert-deftest emacspire-calibration-project-candidates-follow-the-search-settings ()
  (let* ((root (emacspire-calibration-test--tree))
         (root-name (directory-file-name root)))
    (emacspire-calibration-test--config
     (format "project:\n  search-paths:\n    - %s\n  ignored-directories:\n    - node_modules\n"
             root-name))
    ;; a and b/c are found; node_modules is ignored; d/e/f is too deep to find.
    (should (equal (list (expand-file-name "a/" root)
                         (expand-file-name "b/c/" root))
                   (emacspire-project-candidates)))
    (emacspire-calibration-test--config "")))

(ert-deftest emacspire-calibration-project-open-stops-when-nothing-is-found ()
  (let ((empty (file-name-as-directory (emacspire-test-temp-dir))))
    (emacspire-calibration-test--config
     (format "project:\n  search-paths:\n    - %s\n" (directory-file-name empty)))
    (should-error (emacspire-project-open) :type 'user-error)
    (emacspire-calibration-test--config "")))

(ert-deftest emacspire-calibration-project-enable-off-hides-project-roots ()
  (let ((repo (file-name-as-directory (emacspire-test-temp-dir))))
    (make-directory (expand-file-name ".git" repo) t)
    (emacspire-calibration-test--config "project:\n  enable: false\n")
    (should-not (emacspire-project-root repo))
    (emacspire-calibration-test--config "")))

(ert-deftest emacspire-calibration-project-key-is-declared ()
  (should (cl-find "C-c p o" (emacspire-keys-table) :key #'car :test #'equal)))

(provide 'emacspire-config-readers-test)
;;; emacspire-config-readers-test.el ends here
