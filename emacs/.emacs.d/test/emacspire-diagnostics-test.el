;;; emacspire-diagnostics-test.el --- Tests for the diagnostics and metrics -*- lexical-binding: t; -*-

;;; Code:

(require 'emacspire-test-helper)
(require 'emacspire-config)
(require 'emacspire-telemetry-record)
(require 'emacspire-telemetry)
(require 'emacspire-spot-check)
(require 'emacspire-diagnose)
(require 'emacspire-keys)

(defun emacspire-diagnostics-test--config (text)
  "Load config TEXT as a temporary file, with no environment forced."
  (let ((file (emacspire-test-write-file text)))
    (unwind-protect
        (emacspire-test-with-environment nil
          (emacspire-config-load file))
      (delete-file file))))

;;;; Boot telemetry

(ert-deftest emacspire-telemetry-record-keeps-labels-and-never-messages ()
  (let ((record (emacspire-telemetry--record
                 0.5 "work" "normal" '("org") '("workspace-restore"))))
    (should (equal "work" (plist-get record :environment)))
    (should (equal '("org") (plist-get record :failed)))
    (should (equal '("workspace-restore") (plist-get record :runtime)))
    (should (= 0.5 (plist-get record :seconds)))))

(ert-deftest emacspire-telemetry-labels-are-unique ()
  (should (equal '("a" "b")
                 (emacspire-telemetry--labels '((a . "x") (b . "y") (a . "z"))))))

(ert-deftest emacspire-telemetry-writes-and-reads-back-a-start ()
  (let ((emacspire-telemetry-directory (emacspire-test-temp-dir)))
    (emacspire-diagnostics-test--config "telemetry:\n  enabled: true\n")
    (emacspire-telemetry-record-boot)
    (let ((records (emacspire-telemetry-read)))
      (should (= 1 (length records)))
      (should (equal "normal" (plist-get (car records) :mode))))
    (emacspire-diagnostics-test--config "")))

(ert-deftest emacspire-telemetry-writes-nothing-when-disabled ()
  (let ((emacspire-telemetry-directory (emacspire-test-temp-dir)))
    (emacspire-diagnostics-test--config "telemetry:\n  enabled: false\n")
    (emacspire-telemetry-record-boot)
    (should-not (file-exists-p (emacspire-telemetry-log-file)))
    (emacspire-diagnostics-test--config "")))

(ert-deftest emacspire-telemetry-rotates-a-log-that-is-too-large ()
  (let* ((dir (emacspire-test-temp-dir))
         (file (expand-file-name "boot.log" dir)))
    (with-temp-file file (insert (make-string 200 ?x)))
    (emacspire-telemetry--rotate file 100)
    (should-not (file-exists-p file))
    (should (file-exists-p (concat file ".1")))))

(ert-deftest emacspire-telemetry-summary-counts-starts-and-failures ()
  (let ((summary (emacspire-telemetry-summary
                  (list (list :seconds 0.4 :failed nil :runtime nil)
                        (list :seconds 0.9 :failed '("org") :runtime '("org"))
                        (list :seconds 0.6 :failed nil :runtime '("org"))))))
    (should (= 3 (plist-get summary :boots)))
    (should (= 0.6 (plist-get summary :median-seconds)))
    (should (= 2 (plist-get summary :failing-boots)))
    (should (equal '("org" . 3) (car (plist-get summary :top-labels))))))

;;;; Spot check, generated from the key registry

(ert-deftest emacspire-spot-check-binding-is-ok-when-emacs-agrees ()
  (unwind-protect
      (progn
        (global-set-key (kbd "C-c Z s") #'ignore)
        (should (eq 'ok (car (emacspire-spot-check--binding
                              (list "C-c Z s" #'ignore "label" nil))))))
    (global-unset-key (kbd "C-c Z s"))))

(ert-deftest emacspire-spot-check-binding-fails-when-something-else-holds-the-key ()
  (unwind-protect
      (progn
        (global-set-key (kbd "C-c Z t") #'identity)
        (should (eq 'fail (car (emacspire-spot-check--binding
                                (list "C-c Z t" #'ignore "label" nil))))))
    (global-unset-key (kbd "C-c Z t"))))

(ert-deftest emacspire-spot-check-binding-warns-when-the-command-is-not-loaded ()
  (should (eq 'warn (car (emacspire-spot-check--binding
                          (list "C-c Z u" 'emacspire-no-such-command-xyz "label" nil))))))

(ert-deftest emacspire-spot-check-run-covers-keys-modules-and-docs ()
  (let* ((results (emacspire-spot-check-run))
         (categories (mapcar (lambda (r) (nth 1 r)) results)))
    (should (member "key" categories))
    (should (member "load-path" categories))
    (should (member "docs" categories))))

(ert-deftest emacspire-spot-check-docs-match-the-registry ()
  ;; A real start has user-emacs-directory at the repository; a test run does not.
  (let ((user-emacs-directory emacspire-test-root))
    (should (eq 'ok (car (car (emacspire-spot-check--docs)))))))

;;;; Diagnostic report

(ert-deftest emacspire-diagnose-redacts-the-home-folder ()
  (let ((home (directory-file-name (expand-file-name "~"))))
    (should (equal "~/notes.org"
                   (emacspire-diagnose--redact (concat home "/notes.org"))))))

(ert-deftest emacspire-diagnose-report-has-every-section ()
  (let ((report (emacspire-diagnose-report)))
    (dolist (title '("Environment" "Start" "Health" "Security" "Keys"
                     "Languages and packages" "Memory"
                     "Configuration problems" "Runtime errors"))
      (should (string-match-p (regexp-quote title) report)))))

(ert-deftest emacspire-diagnose-save-writes-a-redacted-file ()
  (let ((emacspire-diagnose-directory (emacspire-test-temp-dir)))
    (let ((file (emacspire-diagnose-save)))
      (should (file-exists-p file))
      (with-temp-buffer
        (insert-file-contents file)
        (should (string-match-p "Environment" (buffer-string)))))))

;;;; Profiler

(ert-deftest emacspire-profiler-toggle-starts-and-stops ()
  (unwind-protect
      (progn
        (emacspire-profiler-toggle)
        (should (profiler-running-p))
        (emacspire-profiler-toggle)
        (should-not (profiler-running-p)))
    (when (profiler-running-p) (profiler-stop))))

;;;; Analytics: argument lists, never shell strings







(ert-deftest emacspire-keys-declares-the-diagnostic-keys ()
  (emacspire-keys-declare-defaults)
  (should (eq 'emacspire-diagnose (lookup-key global-map (kbd "C-c i d"))))
  (should (eq 'emacspire-profiler-toggle (lookup-key global-map (kbd "C-c i p")))))

(defun emacspire-audit-test--store (path)
  "Store PATH as the quick file init, and return the registers stored."
  (cl-letf (((symbol-function 'emacspire-config-children)
             (lambda (_prefix) (list (cons "init" path)))))
    (emacspire-registers-store-quick-files)))

(ert-deftest emacspire-audit-redact-removes-url-passwords-and-other-users ()
  (require 'emacspire-diagnose)
  (let ((text (emacspire-diagnose--redact
               "git clone https://user:ghp_SECRET@github.com/x/y failed in /home/otheruser/proj")))
    (should-not (string-match-p "ghp_SECRET" text))
    (should-not (string-match-p "otheruser" text))
    (should (string-match-p "https://REDACTED@github.com/x/y" text))))

(ert-deftest emacspire-spot-check-finds-every-layer-on-load-path ()
  "The folder check must look where the layers are: emacspire/<layer>/."
  (let ((user-emacs-directory (file-name-as-directory emacspire-test-root)))
    (dolist (result (emacspire-spot-check--load-path))
      (should (eq 'ok (car result))))))

(ert-deftest emacspire-setup-first-run-shows-the-doctor-once ()
  (let* ((emacspire-var-directory (make-temp-file "emacspire-var" t))
         (shown 0))
    (unwind-protect
        (cl-letf (((symbol-function 'emacspire-doctor) (lambda () (cl-incf shown))))
          (emacspire-setup-first-run)
          (emacspire-setup-first-run)
          (should (= 1 shown))
          (should (file-exists-p (emacspire-setup-marker))))
      (delete-directory emacspire-var-directory t))))

(provide 'emacspire-diagnostics-test)
;;; emacspire-diagnostics-test.el ends here
