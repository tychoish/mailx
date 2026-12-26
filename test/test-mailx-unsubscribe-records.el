;;; test-mailx-unsubscribe-records.el --- Remembered sender journeys -*- lexical-binding: t; -*-
;;; Commentary:
;; Use disposable sender caches and intercepted mu queries, without live mail.
;;; Code:
(require 'ert)
(require 'cl-lib)
(require 'mailx-bulk)

(ert-deftest mailx-unsubscribe-records/batch-loads-records-and-keeps-rule-precedence ()
  (let* ((root (make-temp-file "mailx-records-" t))
         (hitl-plan-current-target (list :root root :message-id "a@b"))
         (message '(:from "News <NEWS@example.org>" :maildir "/inbox" :subject "Example")))
    (unwind-protect
        (cl-letf (((symbol-function 'mailx-bulk--require-resolved) (lambda (_) message))
                  ((symbol-function 'mailx--mu-find) (lambda (&rest _) (list message))))
          (mailx-bulk--unsubscribe-apply)
          (mailx-bulk--unsubscribe-apply)
          (should (equal (mailx-load-unsubscribed root) '("news@example.org")))
          (let ((proposal (car (map-elt (mailx-classify-batch root '(:dry-run t)) :results))))
            (should (eq (map-elt proposal :tier) 'junk))
            (should (equal (map-elt proposal :tags) '("unsubscribed"))))
          (mailx-rules-save root (list (make-mailx-rule :id 'wanted :match '(:subject "Example")
                                                      :tier 'read :folder "/archive")))
          (should (eq (map-elt (car (map-elt (mailx-classify-batch root '(:dry-run t)) :results)) :tier)
                      'read)))
      (delete-directory root t))))

(ert-deftest mailx-unsubscribe-records/rejects-corrupt-cache-without-overwriting ()
  (let* ((root (make-temp-file "mailx-records-" t))
         (file (expand-file-name mailx-unsubscribed-filename root))
         (hitl-plan-current-target (list :root root :message-id "a@b")))
    (unwind-protect
        (progn
          (make-directory (file-name-directory file) t)
          (seq-do
           (lambda (text)
             (with-temp-file file (insert text))
             (should-error (mailx-load-unsubscribed root) :type 'user-error)
             (cl-letf (((symbol-function 'mailx-bulk--require-resolved)
                        (lambda (_) '(:from "news@example.org"))))
               (should-error (mailx-bulk--unsubscribe-apply) :type 'user-error))
             (should (equal text (with-temp-buffer (insert-file-contents file) (buffer-string)))))
           '("(\"missing-at\")" "(42)" "(\"a@example.org\") trailing" "(" "(\"a@b\" . 2)")))
      (delete-directory root t))))

(ert-deftest mailx-unsubscribe-records/normalizes-deduplicates-and-isolates-roots ()
  (let* ((root (make-temp-file "mailx-records-" t))
         (other (make-temp-file "mailx-records-other-" t))
         (file (expand-file-name mailx-unsubscribed-filename root)))
    (unwind-protect
        (progn
          (make-directory (file-name-directory file) t)
          (with-temp-file file (insert "(\"A@Example.org\" \"a@example.org\")"))
          (should (equal (mailx-load-unsubscribed root) '("a@example.org")))
          (should-not (mailx-load-unsubscribed other)))
      (delete-directory root t)
      (delete-directory other t))))

(provide 'test-mailx-unsubscribe-records)
;;; test-mailx-unsubscribe-records.el ends here
