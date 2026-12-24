;;; emacspire-keys-overrides-test.el --- Every stock command replaced is listed -*- lexical-binding: t; -*-

;;; Code:

(require 'emacspire-test-helper)
(require 'emacspire-keys)

(defun emacspire-keys-overrides-test--stock () nil)
(defun emacspire-keys-overrides-test--replacement () nil)

(defmacro emacspire-keys-overrides-test--isolated (&rest body)
  "Run BODY with an empty key registry, and unbind the scratch key afterwards."
  (declare (indent 0))
  `(let ((emacspire-keys--bindings nil)
         (emacspire-keys--conflicts nil)
         (emacspire-keys--skipped nil)
         (emacspire-keys--displaced nil)
         (emacspire-runtime-errors nil))
     (unwind-protect (progn ,@body)
       (global-unset-key (kbd "<f24>")))))

(ert-deftest emacspire-keys-overrides-every-entry-names-a-reason ()
  (dolist (override emacspire-keys-overrides)
    (should (= 4 (length override)))
    (should (stringp (nth 3 override)))
    (should (> (length (nth 3 override)) 10))))

(ert-deftest emacspire-keys-overrides-a-listed-replacement-is-not-unlisted ()
  (emacspire-keys-overrides-test--isolated
    (let ((emacspire-keys--displaced (list (list "C-/" 'undo 'undo-tree-undo))))
      (should-not (emacspire-keys-unlisted-displacements)))))

(ert-deftest emacspire-keys-overrides-an-unlisted-replacement-is-reported ()
  (emacspire-keys-overrides-test--isolated
    (let ((emacspire-keys--displaced
           (list (list "<f24>" 'undo 'emacspire-keys-overrides-test--replacement))))
      (should (= 1 (length (emacspire-keys-unlisted-displacements)))))))

(ert-deftest emacspire-keys-overrides-binding-a-stock-key-is-recorded ()
  (emacspire-keys-overrides-test--isolated
    (global-set-key (kbd "<f24>") 'emacspire-keys-overrides-test--stock)
    (should (emacspire-keys-define "<f24>" 'emacspire-keys-overrides-test--replacement "test"))
    (should (equal (list "<f24>" 'emacspire-keys-overrides-test--stock
                         'emacspire-keys-overrides-test--replacement)
                   (car emacspire-keys--displaced)))
    (should (member "keys" (mapcar #'car emacspire-runtime-errors)))))

(provide 'emacspire-keys-overrides-test)
;;; emacspire-keys-overrides-test.el ends here
