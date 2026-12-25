;;; test-mailx-autoload.el --- Deferred mu4e entry points -*- lexical-binding: t; -*-
;;; Commentary:
;; Run in a fresh batch process without preloading mu4e.
;;; Code:
(require 'ert)
(require 'seq)
(require 'loaddefs-gen)
(defun test-mailx-autoload--check ()
  "Check generated autoloads in a fresh Emacs process."
  (let ((directory (make-temp-file "mailx-autoload-" t)))
    (unwind-protect
        (progn
          (copy-file (locate-library "mailx-server.el")
                     (expand-file-name "mailx-server.el" directory))
          (loaddefs-generate directory (expand-file-name "loaddefs.el" directory))
          (load (expand-file-name "loaddefs.el" directory) nil t)
          (should-not (featurep 'mu4e))
          (should-not (featurep 'mailx-server))
          (seq-do (lambda (entry)
                    (should (commandp (car entry)))
                    (should (autoloadp (symbol-function (car entry))))
                    (should (equal (nth 1 (symbol-function (car entry))) (cdr entry))))
                  '((mu4e . "mu4e")
                    (mu4e-update-index . "mu4e")
                    (mu4e-update-mail-and-index . "mu4e"))))
      (delete-directory directory t))))
(defconst test-mailx-autoload--file (or load-file-name buffer-file-name)
  "Path to this regression test file.")

(ert-deftest mailx-autoload/activation-defines-mu4e-entry-points ()
  (with-temp-buffer
    (let ((status (call-process
                   (expand-file-name invocation-name invocation-directory)
                   nil t nil "-Q" "--batch"
                   "-L" (file-name-directory (directory-file-name
                                              (file-name-directory test-mailx-autoload--file)))
                   "-l" test-mailx-autoload--file
                   "--eval" "(test-mailx-autoload--check)")))
      (unless (zerop status) (ert-fail (buffer-string))))))

(provide 'test-mailx-autoload)
;;; test-mailx-autoload.el ends here
