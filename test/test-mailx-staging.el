;;; test-mailx-staging.el --- Staging folder policy tests -*- lexical-binding: t; -*-
;;; Commentary:
;; Exercise staging queries, destination suggestions and explicit exceptions.
;;; Code:
(require 'ert)
(require 'cl-lib)
(require 'mailx-review)
(require 'mailx-views)

(ert-deftest mailx-staging/query-and-audit-include-tiered-messages ()
  (let ((mailx-staging-folders '("/inbox" "/prof")) query)
    (should (mailx-staging-folder-p "/inbox"))
    (should-not (mailx-staging-folder-p "/professional"))
    (cl-letf (((symbol-function 'mu4e-search) (lambda (value) (setq query value))))
      (mailx-jump-staging))
    (should (equal query "(maildir:\"/inbox\" OR maildir:\"/prof\")"))
    (should-not (string-match-p "tier:" query))
    (should (string-match-p "tier:" (mailx-staging-query t))))
  (let ((mailx-staging-folders nil))
    (should-error (mailx-staging-query) :type 'user-error)))

(ert-deftest mailx-staging/acceptance-confirms-all-staging-destinations-first ()
  (let* ((mailx-staging-folders '("/inbox" "/prof"))
         (mailx-review-confirm-staging t)
         (first (mailx-review--entry '(:path "a") 'read "/inbox" nil "heuristic"))
         (second (mailx-review--entry '(:path "b") 'read "/archive" nil "heuristic"))
         (entries (list first second))
         (prompts 0))
    (cl-letf (((symbol-function 'yes-or-no-p)
               (lambda (&rest _) (setq prompts (1+ prompts)) nil)))
      (should-error (mailx-review-mark entries 'accepted t) :type 'user-error))
    (should (= prompts 1))
    (should (seq-every-p (lambda (entry) (eq (map-elt entry :status) 'pending)) entries))
    (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t)))
      (mailx-review-mark entries 'accepted t))
    (should (seq-every-p (lambda (entry) (eq (map-elt entry :status) 'accepted)) entries))))

(ert-deftest mailx-staging/accepting-an-outside-destination-never-prompts ()
  (let ((entry (mailx-review--entry '(:path "a") 'read "/archive" nil "rule:r")))
    (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) (ert-fail "Unexpected prompt"))))
      (mailx-review-mark (list entry) 'accepted t))
    (should (eq (map-elt entry :status) 'accepted))))

(ert-deftest mailx-staging/tiers-can-suggest-configured-destinations ()
  (let ((root (make-temp-file "mailx-staging-" t))
        (mailx-tier-folders '((bulk . "/lists")))
        (mailx-sent-query nil))
    (unwind-protect
        (cl-letf (((symbol-function 'mailx--mu-find)
                   (lambda (&rest _) '((:subject "News" :list "list" :maildir "/inbox")))))
          (should (equal (map-elt (car (map-elt (mailx-classify-batch root '(:dry-run t)) :results)) :folder)
                         "/lists")))
      (delete-directory root t))))

(provide 'test-mailx-staging)
;;; test-mailx-staging.el ends here
