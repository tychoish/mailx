;;; test-mailx-unsubscribe-selected.el --- Batch request preparation -*- lexical-binding: t; -*-
;;; Commentary:
;; Intercept drafts and browsing.  No request is sent and no live mail is read.
;;; Code:
(require 'ert)
(require 'cl-lib)
(require 'mailx)
(require 'mailx-review)
(require 'url-mailto)

(ert-deftest mailx-unsubscribe-selected/mixed-methods-deduplicate-and-report-missing ()
  (let ((messages '((:message-id "a" :list "list-a" :list-unsubscribe "<mailto:leave@a.example>")
                    (:message-id "b" :list "list-a" :list-unsubscribe "<mailto:leave@a.example>")
                    (:message-id "c" :list "list-b" :list-unsubscribe "<https://b.example/leave>")
                    (:message-id "d")))
        opened)
    (cl-letf (((symbol-function 'url-mailto)
               (lambda (url) (push (url-recreate-url url) opened)))
              ((symbol-function 'browse-url) (lambda (url &rest _) (push url opened))))
      (let ((result (mailx-prepare-unsubscribes messages)))
        (should (= 2 (length (map-elt result :prepared))))
        (should (= 1 (map-elt result :duplicates)))
        (should (= 1 (length (map-elt result :errors))))
        (should (equal (reverse opened) '("mailto:leave@a.example" "https://b.example/leave")))))))

(ert-deftest mailx-unsubscribe-selected/distinct-lists-sharing-an-endpoint-remain-distinct ()
  (let ((messages '((:list "list-a" :from "same@example.org" :list-unsubscribe "<mailto:leave@example.org>")
                    (:list "list-b" :from "same@example.org" :list-unsubscribe "<mailto:leave@example.org>")))
        (opened 0))
    (cl-letf (((symbol-function 'url-mailto) (lambda (_) (setq opened (1+ opened)))))
      (should (= 2 (length (map-elt (mailx-prepare-unsubscribes messages) :prepared)))))
    (should (= opened 2))))

(ert-deftest mailx-unsubscribe-selected/cancel-during-selection-opens-nothing ()
  (let ((messages '((:list "a" :list-unsubscribe "<mailto:a@example.org>, <https://a.example/leave>")
                    (:list "b" :list-unsubscribe "<mailto:b@example.org>, <https://b.example/leave>")))
        (choices 0))
    (cl-letf (((symbol-function 'completing-read)
               (lambda (&rest _)
                 (setq choices (1+ choices))
                 (if (= choices 1)
                     "mailto:a@example.org"
                   (signal 'quit nil))))
              ((symbol-function 'url-mailto) (lambda (&rest _) (ert-fail "Opened before selection finished")))
              ((symbol-function 'browse-url) (lambda (&rest _) (ert-fail "Opened before selection finished"))))
      (should (map-elt (mailx-prepare-unsubscribes messages t) :cancelled)))))

(ert-deftest mailx-unsubscribe-selected/reads-folded-headers-from-files ()
  (let ((file (make-temp-file "mailx-unsubscribe-")) opened)
    (unwind-protect
        (progn
          (with-temp-file file
            (insert "List-Id: Example <example.list.org>\nList-Unsubscribe:\n <mailto:leave@example.org>\n\nBody\n"))
          (cl-letf (((symbol-function 'url-mailto)
                     (lambda (url) (setq opened (url-recreate-url url)))))
            (should (= 1 (length (map-elt (mailx-prepare-unsubscribes (list (list :path file))) :prepared)))))
          (should (equal opened "mailto:leave@example.org")))
      (delete-file file))))

(ert-deftest mailx-unsubscribe-selected/review-region-preserves-buffer-and-decisions ()
  (with-temp-buffer
    (mailx-review-mode)
    (setq mailx-review--entries
          (seq-map (lambda (name)
                     (mailx-review--entry
                      (list :path name :subject name :list name
                            :list-unsubscribe (format "<mailto:leave@%s.example>" name))
                      'bulk "/lists" nil "heuristic"))
                   '("a" "b" "c")))
    (mailx-review--render)
    (goto-char (point-min))
    (set-mark (point))
    (forward-line 2)
    (let ((transient-mark-mode t)
          (mark-active t)
          (before (buffer-string))
          (opened 0))
      (cl-letf (((symbol-function 'url-mailto) (lambda (_) (setq opened (1+ opened)))))
        (call-interactively (lookup-key mailx-review-mode-map (kbd "U"))))
      (should (= opened 2))
      (should (equal before (buffer-string)))
      (should buffer-read-only)
      (should (seq-every-p (lambda (entry) (eq (map-elt entry :status) 'pending))
                           mailx-review--entries)))))

(ert-deftest mailx-unsubscribe-selected/never-reads-unsubscribe-fields-from-body ()
  (let ((file (make-temp-file "mailx-unsubscribe-body-")) opened)
    (unwind-protect
        (cl-letf (((symbol-function 'browse-url) (lambda (url &rest _) (push url opened))))
          (with-temp-file file
            (insert "Subject: Example\n\nList-Unsubscribe: <https://body.example/leave>\n"))
          (let ((result (mailx-prepare-unsubscribes (list (list :path file)))))
            (should-not (map-elt result :prepared))
            (should (= 1 (length (map-elt result :errors)))))
          (should-not opened)
          (with-temp-file file
            (insert "List-Unsubscribe: <https://header.example/leave>\r\n\r\n"
                    "List-Unsubscribe: <https://body.example/leave>\r\n"))
          (mailx-prepare-unsubscribes (list (list :path file)))
          (should (equal opened '("https://header.example/leave"))))
      (delete-file file))))

(provide 'test-mailx-unsubscribe-selected)
;;; test-mailx-unsubscribe-selected.el ends here
