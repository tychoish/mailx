;;; test-mailx-discover.el --- Guided discovery regression tests -*- lexical-binding: t; -*-
;;; Commentary:
;; No mail is read or changed by these tests.
;;; Code:
(require 'ert)
(require 'cl-lib)
(require 'mailx-discover)

(ert-deftest mailx-discover/groups-list-and-exact-sender ()
  (let* ((messages '((:from (("A" . "a@company.org")) :subject "one")
                     (:from (("A" . "a@company.org")) :subject "two")
                     (:from (("B" . "b@company.org")) :subject "three")
                     (:from (("A" . "a@company.org")) :list "list.example")
                     (:from (("B" . "b@company.org")) :list "list.example")
                     (:subject "no sender")))
         (groups (mailx-discover-groups messages nil)))
    (should (= (length groups) 3))
    (should (equal (seq-map (lambda (group) (length (cdr group))) groups) '(2 2 1)))
    (should (seq-some (lambda (group) (equal (car group) '(:from "\\`a@company\\.org\\'"))) groups))))

(ert-deftest mailx-discover/excludes-covered-messages ()
  (let ((rule (make-mailx-rule :id 'existing :match '(:from "@company\\.org\\'") :tier 'read)))
    (should-not (mailx-discover-groups '((:from (("A" . "a@company.org")))) (list rule)))))

(ert-deftest mailx-discover/guide-skips-and-finishes-without-saving ()
  (let ((answers '("skip" "finish")) (taught 0))
    (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) (pop answers)))
              ((symbol-function 'mailx-rules-load) (lambda (_) nil))
              ((symbol-function 'mailx-discover--teach) (lambda (&rest _) (setq taught (1+ taught)))))
      (should (= (mailx-discover--guide "/mail" '(((:from "a") (:subject "a"))
                                                    ((:from "b") (:subject "b"))
                                                    ((:from "c") (:subject "c")))) 0))
      (should (= taught 0)))))

(ert-deftest mailx-discover/teach-uses-existing-preview-and-confirmation ()
  (let ((sample '(:from (("A" . "a@company.org")) :maildir "/inbox")) (captured nil))
    (cl-letf (((symbol-function 'mailx-views-read-tier) (lambda (&rest _) 'read))
              ((symbol-function 'mailx-read-folder) (lambda (&rest _) "/reading"))
              ((symbol-function 'mailx-review-promote-entry)
               (lambda (entry root scope) (setq captured (list entry root scope)) 'saved)))
      (should (eq (mailx-discover--teach "/mail" (list '(:from "a") sample)) 'saved))
      (should (equal (cdr captured) '("/mail" address)))
      (should (eq (map-elt (car captured) :tier) 'read))
      (should (equal (map-elt (car captured) :folder) "/reading")))))

(ert-deftest mailx-discover/rejects-invalid-limit-before-querying ()
  (should-error (mailx-discover-rules "/mail" "" 0) :type 'user-error))

(ert-deftest mailx-discover/saved-rules-remain-usable-and-preserve-existing ()
  (let* ((root (make-temp-file "mailx-discovery-test-" t))
         (existing (make-mailx-rule :id 'old :match '(:from "old@example.org") :tier 'read))
         (sample '(:from (("A" . "a@company.org")) :subject "Sample" :maildir "/inbox")))
    (unwind-protect
        (progn
          (mailx-rules-save root (list existing))
          (cl-letf (((symbol-function 'mailx-views-read-tier) (lambda (&rest _) 'bulk))
                    ((symbol-function 'mailx-read-folder) (lambda (&rest _) "/bulk"))
                    ((symbol-function 'mailx-test-rule) (lambda (&rest _) '(:count 2 :subjects ("Sample"))))
                    ((symbol-function 'yes-or-no-p) (lambda (&rest _) t)))
            (should (mailx-discover--teach root (list '(:from "a") sample))))
          (let ((rules (mailx-rules-load root t)))
            (should (= (length rules) 2))
            (should (eq (mailx-rule-id (car rules)) 'old))
            (should (eq (mailx-rule-tier (mailx-classify-by-rules sample rules)) 'bulk))))
      (delete-directory root t))))

(defun test-mailx-menus--keys (node)
  "Collect suffix keys recursively from transient layout NODE."
  (cond
   ((and (consp node) (eq (car node) 'transient-suffix))
    (let* ((rest (cdr node))
           (plist (if (and (consp rest) (listp (car rest)))
                      (car rest)
                    rest)))
      (when-let* ((key (plist-get plist :key)))
        (list key))))
   ((and (consp node)
         (integerp (car node))
         (consp (cdr node))
         (eq (cadr node) 'transient-suffix))
    (test-mailx-menus--keys (cdr node)))
   ((vectorp node) (seq-mapcat #'test-mailx-menus--keys (append node nil)))
   ((listp node) (seq-mapcat #'test-mailx-menus--keys node))))

(ert-deftest mailx-menus/lowercase-unique-without-prefix-conflicts ()
  (seq-do
   (lambda (prefix)
     (let ((keys (test-mailx-menus--keys (get prefix 'transient--layout))))
       (should keys)
       (should (= (length keys) (length (delete-dups (copy-sequence keys)))))
       (seq-do (lambda (key)
                 (should-not (let ((case-fold-search nil)) (string-match-p "[A-Z]" key)))
                 (seq-do (lambda (other)
                           (should-not (string-prefix-p (concat key " ") other))) keys)) keys)))
   '(mailx-headers-menu mailx-view-menu mailx-review-menu)))

(provide 'test-mailx-discover)
;;; test-mailx-discover.el ends here
