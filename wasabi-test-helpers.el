;;; wasabi-test-helpers.el --- Helpers shared by wasabi tests  -*- lexical-binding: t; -*-

;;; Commentary:

;; Temporary data directories for tests.  Batch test runs call
;; `kill-emacs', which removes any directories a test made directly and
;; did not wrap in `wasabi-test--with-temp-data-dir'.

;;; Code:

(defvar wasabi-test--temp-dirs nil
  "Temporary directories created for this test run.")

(defun wasabi-test--temp-dir ()
  "Create and register a temporary directory, returning its path."
  (let ((dir (make-temp-file "wasabi-test" t)))
    (push dir wasabi-test--temp-dirs)
    dir))

(defun wasabi-test--delete-temp-dir (dir)
  "Delete temporary directory DIR, if it still exists."
  (ignore-errors (delete-directory dir t))
  (setq wasabi-test--temp-dirs (delete dir wasabi-test--temp-dirs)))

(defun wasabi-test--cleanup-temp-dirs ()
  "Delete temporary directories created directly by tests."
  (dolist (dir wasabi-test--temp-dirs)
    (ignore-errors (delete-directory dir t)))
  (setq wasabi-test--temp-dirs nil))

(add-hook 'kill-emacs-hook #'wasabi-test--cleanup-temp-dirs)

(defmacro wasabi-test--with-temp-data-dir (&rest body)
  "Run BODY with a fresh, scratch `wasabi-data-dir', deleting it afterwards."
  (declare (indent 0))
  `(let ((wasabi-data-dir (wasabi-test--temp-dir)))
     (unwind-protect
         (progn ,@body)
       (wasabi-test--delete-temp-dir wasabi-data-dir))))

(provide 'wasabi-test-helpers)
;;; wasabi-test-helpers.el ends here
