;;; mailx-journey-support.el --- Shared helpers for mail journey tests -*- lexical-binding: t; -*-

;;; Commentary:
;; Helpers shared by test-mailx-journeys.el and test-mailx-filter.el.  This
;; file deliberately does not match the test-*.el glob, so test runners that
;; `load-file' every test file do not define the journey tests twice.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'mailx-views)
(require 'hitl-plan)
(require 'hitl-plan-ui)
(require 'url-mailto)

(defconst test-mailx-journey--manual
  (expand-file-name "../docs/mailx.org"
                    (file-name-directory (or load-file-name buffer-file-name)))
  "Manual containing the executable staging query example.")

(defun test-mailx-journey--query ()
  "Evaluate the manual's named query example with a local option binding."
  (let (mailx-unclassified-query)
    (with-temp-buffer
      (insert-file-contents test-mailx-journey--manual)
      (goto-char (point-min))
      (re-search-forward "^#\\+name: sort-once-queue-query$")
      (re-search-forward "^#\\+begin_src emacs-lisp$")
      (forward-line 1)
      (eval (read (current-buffer)) t))
    mailx-unclassified-query))

(defun test-mailx-journey--mu (root &rest args)
  "Run mu ARGS against ROOT's temporary database and assert success."
  (with-temp-buffer
    (let ((status (apply #'process-file "mu" nil (list (current-buffer) t) nil
                         (car args) (concat "--muhome=" (expand-file-name ".mu" root))
                         (cdr args))))
      (ert-info ((buffer-string))
        (should (zerop status))))))

(defun test-mailx-journey--write (root folder name &optional labels list-id)
  "Write fixture NAME into ROOT's FOLDER with optional LABELS and LIST-ID."
  (let ((file (expand-file-name (concat folder "/new/" name) root)))
    (with-temp-file file
      (insert "From: News <news@journey.example>\nTo: me@journey.example\n"
              "Date: Sun, 15 Nov 2026 12:00:00 +0000\n"
              "Subject: " name "\nMessage-ID: <" name "@journey.example>\n")
      (when labels (insert "X-Label: " labels "\n"))
      (when list-id (insert "List-Id: Example <example.list.org>\n"))
      (insert "\nFixture body.\n"))
    file))

(defun test-mailx-journey--call-with-mail (function)
  "Call FUNCTION with a disposable mail root and saved plan directory."
  (unless (executable-find "mu")
    (ert-skip "mu is unavailable"))
  (let* ((top (make-temp-file "mailx-journey-" t))
         (root (expand-file-name "mail" top))
         (plans (expand-file-name "plans" top))
         (mailx-unclassified-query (test-mailx-journey--query))
         (mailx-sent-query nil)
         (mailx-review-limit 100)
         (mailx-statistical-classifier-function nil)
         (mailx-statistical-classifier-command nil))
    (unwind-protect
        (progn
          (seq-do (lambda (folder)
                    (seq-do (lambda (part)
                              (make-directory (expand-file-name (concat folder "/" part) root) t))
                            '("cur" "new" "tmp")))
                  '("inbox" "prof" "archive" "lists/example"))
          (test-mailx-journey--write root "inbox" "first" nil t)
          (test-mailx-journey--write root "prof" "second" nil t)
          (test-mailx-journey--write root "prof" "unknown")
          (test-mailx-journey--write root "inbox" "already" "tier:read retain")
          (test-mailx-journey--write root "archive" "outside")
          (test-mailx-journey--mu root "init" (concat "--maildir=" root)
                                 "--my-address=me@journey.example")
          (test-mailx-journey--mu root "index")
          (cl-letf (((symbol-function 'mailx-bulk-plan-directory) (lambda () plans)))
            (funcall function root plans)))
      (delete-directory top t))))

(defun test-mailx-journey--entry (name)
  "Find the review entry for fixture NAME and move point to its row."
  (let ((entry (seq-find (lambda (candidate)
                           (equal (map-elt (map-elt candidate :message) :subject) name))
                         mailx-review--entries)))
    (should entry)
    (goto-char (point-min))
    (while (and (not (eobp))
                (not (equal (tabulated-list-get-id) (mailx-review--entry-id entry))))
      (forward-line 1))
    (should-not (eobp))
    entry))

(provide 'mailx-journey-support)
;;; mailx-journey-support.el ends here
