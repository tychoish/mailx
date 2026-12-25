;;; test-mailx-rules-view.el --- Saved rules browser tests -*- lexical-binding: t; -*-
;;; Commentary:
;; Exercise display order, persistence and full rule details using temp files.
;;; Code:
(require 'ert)
(require 'cl-lib)
(require 'mailx-rules-view)

(ert-deftest mailx-rules-view/preserves-first-match-order-and-condition ()
  (let* ((rules (list (make-mailx-rule :id 'broad :match '(:from "@example.org")
                                      :tier 'bulk :folder "/bulk" :tags '("retain"))
                      (make-mailx-rule :id 'exact :match '(:from "person@example.org")
                                      :tier 'read :folder "/read")))
         (rows (mailx-rules-view--entries rules)))
    (should (equal (seq-map #'car rows) '(broad exact)))
    (should (equal (aref (cadar rows) 0) "1"))
    (should (equal (aref (cadar rows) 2) "(:from \"@example.org\")"))
    (should (equal (aref (cadar rows) 4) "/bulk"))))

(ert-deftest mailx-rules-view/loads-saved-rules-and-refreshes ()
  (let ((root (make-temp-file "mailx-rules-view-" t)))
    (unwind-protect
        (with-temp-buffer
          (mailx-rules-save root (list (make-mailx-rule :id 'one :match '(:from "a") :tier 'read)))
          (mailx-rules-view-mode)
          (setq mailx-rules-view--root root)
          (mailx-rules-view--refresh)
          (should (= (length tabulated-list-entries) 1))
          (should buffer-read-only)
          (should-not tabulated-list-sort-key)
          (mailx-rules-save root nil)
          (revert-buffer nil t)
          (should-not tabulated-list-entries))
      (delete-directory root t))))

(provide 'test-mailx-rules-view)
;;; test-mailx-rules-view.el ends here
