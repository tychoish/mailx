;;; test-mailx-journeys.el --- Executable mail sorting journeys -*- lexical-binding: t; -*-

;;; Commentary:
;; Exercise the documented query and rule/review/plan workflow against real
;; temporary Maildirs and mu indexes.  Unsubscribe requests are intercepted;
;; no live mail, provider, or delivery configuration is touched.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'mailx-review)
(add-to-list 'load-path (file-name-directory (or load-file-name buffer-file-name)))
(require 'mailx-journey-support)

(ert-deftest mailx-journey/teach-apply-part-and-reuse-from-both-staging-folders ()
  (test-mailx-journey--call-with-mail
   (lambda (root plans)
     (with-temp-buffer
       (mailx-review-mode)
       (setq mailx-review--root root)
       (mailx-review--load)
       (should (= 3 (length mailx-review--entries)))
       ;; Teaching and refreshing are real operations.  Only input is stubbed.
       (test-mailx-journey--entry "first")
       (cl-letf (((symbol-function 'mailx-views-read-tier) (lambda (&rest _) 'read))
                 ((symbol-function 'mailx-read-folder) (lambda (&rest _) "/lists/example"))
                 ((symbol-function 'yes-or-no-p) (lambda (&rest _) t)))
         (call-interactively (lookup-key mailx-review-mode-map (kbd "t")))
         (call-interactively (lookup-key mailx-review-mode-map (kbd "f")))
         (call-interactively (lookup-key mailx-review-mode-map (kbd "c")))
         (should (= 1 (length (mailx-rules-load root t))))
         (should-not (file-exists-p (expand-file-name "tools/fdm.conf" root)))
         (revert-buffer)
         (should (equal (map-elt (test-mailx-journey--entry "second") :folder)
                        "/lists/example"))
         ;; Stage only one accepted row.  A saved and reloaded plan still moves it.
         (test-mailx-journey--entry "first")
         (call-interactively (lookup-key mailx-review-mode-map (kbd "a")))
         (let (plan)
           (cl-letf (((symbol-function 'hitl-plan-review) (lambda (value &rest _) (setq plan value))))
             (call-interactively (lookup-key mailx-review-mode-map (kbd "x"))))
           (should (= 1 (length (hitl-plan-steps plan))))
           (should (file-exists-p (expand-file-name "inbox/new/first" root)))
           (hitl-plan-execute (hitl-plan-load (hitl-plan-id plan) plans)))
         (should-not (file-exists-p (expand-file-name "inbox/new/first" root)))
         (should (file-exists-p (expand-file-name "prof/new/second" root)))
         (test-mailx-journey--mu root "index")
         (revert-buffer)
         (should (= 2 (length mailx-review--entries)))
         (should (equal (map-elt (test-mailx-journey--entry "unknown") :source) "none"))
         (should (null (map-elt (test-mailx-journey--entry "unknown") :tier)))
         ;; The remaining proposal retains the rule and can be applied later.
         (test-mailx-journey--entry "second")
         (mailx-review-accept)
         (hitl-plan-execute (mailx-review-create-plan
                            (seq-filter (lambda (entry) (eq (map-elt entry :status) 'accepted))
                                        mailx-review--entries)
                            root))
         (test-mailx-journey--mu root "index")
         (revert-buffer)
         (should (= 1 (length mailx-review--entries)))
         (should (= 2 (length (mailx--mu-find root "maildir:/lists/example AND tag:\"tier:read\""))))
         ;; A later delivery reuses the persisted rule without teaching again.
         (test-mailx-journey--write root "prof" "future" nil t)
         (test-mailx-journey--mu root "index")
         (revert-buffer)
         (should (= 2 (length mailx-review--entries)))
         (should (string-prefix-p "rule:" (map-elt (test-mailx-journey--entry "future") :source)))
         (should (equal (map-elt (test-mailx-journey--entry "future") :folder) "/lists/example"))
         (should (eq (map-elt (test-mailx-journey--entry "future") :tier) 'read)))))))

(ert-deftest mailx-journey/audit-and-refile-tiered-staging-leftovers ()
  (test-mailx-journey--call-with-mail
   (lambda (root _plans)
     (should (= 3 (length (mailx--mu-find root mailx-unclassified-query))))
     (should (= 4 (length (mailx--mu-find root "(maildir:/inbox OR maildir:/prof)"))))
     (let* ((message (car (mailx--mu-find root "msgid:already@journey.example")))
            (target (list :root root :message-id (map-elt message :message-id)
                          :path (map-elt message :path)))
            (plan (mailx-bulk-stage-plan (list target) "Clear staging"))
            (buffer (hitl-plan-review plan nil)))
       (unwind-protect
           (with-current-buffer buffer
             ;; Exercise the actual plan UI without displaying a window.
             (cl-letf (((symbol-function 'hitl-plan-ui--complete)
                        (lambda (_prompt candidates &rest _)
                          (should (assoc "refile" candidates))
                          "refile"))
                       ((symbol-function 'mailx-current-maildir) (lambda () root))
                       ((symbol-function 'mailx-read-folder) (lambda (&rest _) "/archive")))
               (call-interactively (lookup-key hitl-plan-mode-map (kbd "a"))))
             (should (= 2 (length (hitl-plan-steps plan))))
             (call-interactively (lookup-key hitl-plan-mode-map (kbd "x")))
             (should (seq-every-p (lambda (step) (eq (hitl-plan-step-status step) 'done))
                                  (hitl-plan-steps plan))))
         (when (buffer-live-p buffer)
           (with-current-buffer buffer
             (let ((kill-buffer-query-functions nil))
               (kill-buffer buffer))))))
     (test-mailx-journey--mu root "index")
     (should (= 3 (length (mailx--mu-find root mailx-unclassified-query))))
     (should (= 3 (length (mailx--mu-find root "(maildir:/inbox OR maildir:/prof)"))))
     (should (= 1 (length (mailx--mu-find root "maildir:/archive AND tag:\"tier:read\" AND tag:retain")))))))

(ert-deftest mailx-journey/suggestions-can-leave-mail-in-staging ()
  (test-mailx-journey--call-with-mail
   (lambda (root _plans)
     (let ((result (mailx-classify-batch root '(:dry-run t))))
       (should (= 2 (length (map-elt result :results))))
       (seq-do (lambda (proposal)
                 (should (eq (map-elt proposal :tier) 'bulk))
                 (should (member (map-elt proposal :folder) '("/inbox" "/prof")))
                 (should (file-exists-p (map-elt proposal :path))))
               (map-elt result :results))
       (should (= 1 (length (map-elt result :unresolved))))
       ;; A dry run writes no tiers and removes nothing from the queue.
       (should (= 3 (length (mailx--mu-find root mailx-unclassified-query))))))))

(ert-deftest mailx-journey/remember-unsubscribed-senders-is-a-local-plan-operation ()
  (test-mailx-journey--call-with-mail
   (lambda (root plans)
     (let* ((messages (mailx--mu-find root "subject:first OR subject:second"))
            (targets (seq-map (lambda (message)
                                (list :root root :message-id (map-elt message :message-id)
                                      :path (map-elt message :path)))
                              messages))
            (plan (mailx-bulk-stage-plan targets "Remember senders" '((unsubscribe)))))
       (cl-letf (((symbol-function 'browse-url) (lambda (&rest _) (ert-fail "Unexpected network request")))
                 ((symbol-function 'url-mailto) (lambda (&rest _) (ert-fail "Unexpected draft"))))
         (hitl-plan-execute (hitl-plan-load (hitl-plan-id plan) plans)))
       (let ((senders (with-temp-buffer
                        (insert-file-contents (expand-file-name mailx-unsubscribed-filename root))
                        (read (current-buffer)))))
         (should (equal senders '("news@journey.example")))
         ;; The single-message API supports these records when explicitly supplied.
         (mailx-classify-message
          (car messages) nil
          (lambda (classification)
            (should (eq (map-elt classification :tier) 'junk))
            (should (equal (map-elt classification :tags) '("unsubscribed"))))
          (list :unsubscribed senders)))
       (seq-do (lambda (message) (should (file-exists-p (map-elt message :path)))) messages)
       (should (= 3 (length (mailx--mu-find root mailx-unclassified-query))))))))

(ert-deftest mailx-journey/unsubscribe-prepares-a-request-from-a-read-only-view ()
  (let (requested)
    (with-temp-buffer
      (setq buffer-read-only t)
      (cl-letf (((symbol-function 'mu4e-message-at-point) (lambda (&rest _) 'fixture))
                ((symbol-function 'mu4e-fetch-field)
                 (lambda (&rest _)
                   "<https://list.example/leave>, <mailto:leave@list.example?subject=unsubscribe>"))
                ((symbol-function 'url-mailto)
                 (lambda (url) (setq requested (url-recreate-url url))))
                ((symbol-function 'browse-url) (lambda (&rest _) (ert-fail "Expected mailto request"))))
        (call-interactively #'mailx-unsubscribe)
        (should buffer-read-only)
        (should (equal (buffer-string) ""))))
    (should (equal requested "mailto:leave@list.example?subject=unsubscribe"))))

;;; test-mailx-journeys.el ends here
