;;; emacspire-rest-test.el --- The HTTP scratch buffer -*- lexical-binding: t; -*-

;;; Commentary:

;; restclient is not installed by the test run, so the tests stand it in: the mode
;; does nothing and the display is replaced.  What they check is the module's own
;; logic: the scratch buffer gets its example once, keeps what the user wrote,
;; and a missing package is reported as a user error.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'emacspire-test-helper)
(require 'emacspire-rest)

(defconst emacspire-rest-test--buffer "*emacspire-http*")

(defmacro emacspire-rest-test-with-stubs (&rest body)
  "Run BODY with restclient and the window display stubbed.
The scratch buffer is killed afterwards."
  (declare (indent 0))
  `(unwind-protect
       (cl-letf (((symbol-function 'emacspire-rest--ensure) #'ignore)
                 ((symbol-function 'restclient-mode) #'ignore)
                 ((symbol-function 'pop-to-buffer) #'set-buffer))
         ,@body)
     (when (get-buffer emacspire-rest-test--buffer)
       (kill-buffer emacspire-rest-test--buffer))))

(ert-deftest emacspire-rest-scratch-writes-the-example-once ()
  (emacspire-rest-test-with-stubs
    (emacspire-rest-scratch)
    (emacspire-rest-scratch)
    (with-current-buffer emacspire-rest-test--buffer
      (save-excursion
        (goto-char (point-min))
        (should (= 1 (how-many "^GET https://example.com$" (point-min) (point-max))))))))

(ert-deftest emacspire-rest-scratch-keeps-what-the-user-wrote ()
  (emacspire-rest-test-with-stubs
    (with-current-buffer (get-buffer-create emacspire-rest-test--buffer)
      (insert "GET https://mine.example\n"))
    (emacspire-rest-scratch)
    (with-current-buffer emacspire-rest-test--buffer
      (should (equal (buffer-string) "GET https://mine.example\n")))))

(ert-deftest emacspire-rest-without-packages-is-a-user-error ()
  (skip-unless (not (featurep 'restclient)))
  (let ((emacspire-packages-ready nil))
    (should-error (emacspire-rest--ensure) :type 'user-error)))
