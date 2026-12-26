;;; test-mailx-review.el --- Tests for the mailx review buffer -*- lexical-binding: t; -*-

;;; Commentary:
;; Classification, plans and rule storage are stubbed; no mail is changed.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'mailx-review)
(require 'hitl-plan)

(defconst test-mailx-review--dir
  (let ((dir (make-temp-file "mailx-review-" t)))
    (write-region "" nil (expand-file-name "a" dir))
    (write-region "" nil (expand-file-name "b" dir))
    dir)
  "Directory holding the real files behind the canned messages.")

(defun test-mailx-review--path (name)
  "Return the path of canned message file NAME."
  (expand-file-name name test-mailx-review--dir))

(defconst test-mailx-review--hit
  `(:subject "hi" :path ,(test-mailx-review--path "a") :message-id "a@example.org"
    :from (("A" . "a@example.org")) :maildir "/inbox"))

(defconst test-mailx-review--miss
  `(:subject "other" :path ,(test-mailx-review--path "b") :message-id "b@example.org"
    :from (("B" . "b@example.org")) :maildir "/inbox"))

(defun test-mailx-review--batch (&rest _)
  "Return a canned `mailx-classify-batch' result."
  (let ((rule (make-mailx-rule :id 'r1 :match '(:subject "hi") :folder "/archive" :tier 'read)))
    (list :results (list (list :path (test-mailx-review--path "a") :folder "/archive" :tier 'read :tags '("x")
                               :classification (list :rule rule)
                               :message test-mailx-review--hit))
          :unresolved (list test-mailx-review--miss))))

(defmacro test-mailx-review--with-buffer (&rest body)
  "Run BODY in a review buffer loaded from the canned batch result."
  (declare (indent 0))
  `(with-temp-buffer
     (cl-letf (((symbol-function 'mailx-classify-batch) #'test-mailx-review--batch))
       (mailx-review-mode)
       (setq mailx-review--root "/tmp/mail/")
       (mailx-review--load)
       (goto-char (point-min))
       ,@body)))

(defun test-mailx-review--load-with (extra)
  "Load a review buffer whose batch result also has EXTRA keys.
Return (NOTICES MODE-LINE MESSAGES) for the loaded buffer."
  (let ((messages nil)
        (mailx-staging-folders nil))
    (with-temp-buffer
      (cl-letf (((symbol-function 'mailx-classify-batch)
                 (lambda (&rest args) (append (apply #'test-mailx-review--batch args) extra)))
                ((symbol-function 'logx--emit-event)
                 (lambda (_level _category text _source _data)
                   (push text messages))))
        (mailx-review-mode)
        (setq mailx-review--root "/tmp/mail/")
        (mailx-review--load))
      (list mailx-review--notices mode-line-process (nreverse messages)))))

(ert-deftest mailx-review-warns-when-sent-query-is-unset ()
  (let ((state (test-mailx-review--load-with '(:correspondents skipped-no-sent-query))))
    (should (car state))
    (should (stringp (cadr state)))
    (should (string-match-p "mailx-sent-query" (string-join (caddr state) "\n")))
    (should (string-match-p "mu query" (string-join (caddr state) "\n")))))

(ert-deftest mailx-review-reports-correspondent-refresh-errors ()
  (let ((state (test-mailx-review--load-with '(:correspondents (error . "mu exploded")))))
    (should (car state))
    (should (string-match-p "mu exploded" (string-join (caddr state) "\n")))))

(ert-deftest mailx-review-says-nothing-when-correspondents-are-current ()
  (seq-do (lambda (status)
            (let ((state (test-mailx-review--load-with (list :correspondents status))))
              (should-not (car state))
              (should-not (cadr state))
              (should-not (caddr state))))
          '(fresh refreshed)))

(ert-deftest mailx-review-notices-truncation-only-when-truncated ()
  (let* ((mailx-review-newest-first t)
         (state (test-mailx-review--load-with '(:truncated t))))
    (should (car state))
    (should (string-match-p "mailx-review-limit" (string-join (caddr state) "\n")))
    (should (string-match-p "newest 2" (string-join (caddr state) "\n"))))
  (let* ((mailx-review-newest-first nil)
         (state (test-mailx-review--load-with '(:truncated t))))
    (should (string-match-p "first 2" (string-join (caddr state) "\n"))))
  (should-not (car (test-mailx-review--load-with '(:truncated nil)))))

(defmacro test-mailx-review--with-fake-mu4e (&rest body)
  "Run BODY as if mu4e were loaded, with empty action lists and no view setup."
  (declare (indent 0))
  `(let ((mu4e-headers-actions (list '("other" . ignore)))
         (mu4e-view-actions (list '("another" . ignore)))
         (mailx-global--mu4e-active nil))
     (cl-letf (((symbol-function 'featurep) (lambda (feature &rest _) (eq feature 'mu4e)))
               ((symbol-function 'mailx-views-setup) #'ignore)
               ((symbol-function 'mailx-views-teardown) #'ignore))
       ,@body)))

(defvar mu4e-headers-actions)
(defvar mu4e-view-actions)

(ert-deftest mailx-review-mu4e-actions-are-added-and-removed-idempotently ()
  (test-mailx-review--with-fake-mu4e
    (seq-do (lambda (_)
              (mailx-global--enable-mu4e)
              (should (rassq 'mailx-review-from-mu4e mu4e-headers-actions))
              (should (rassq 'mailx-bulk-stage-from-mu4e mu4e-headers-actions))
              (should (rassq 'mailx-review-from-mu4e mu4e-view-actions))
              (mailx-global--disable-mu4e)
              (should-not (rassq 'mailx-review-from-mu4e mu4e-headers-actions))
              (should-not (rassq 'mailx-bulk-stage-from-mu4e mu4e-headers-actions))
              (should-not (rassq 'mailx-review-from-mu4e mu4e-view-actions))
              (should (equal mu4e-headers-actions '(("other" . ignore))))
              (should (equal mu4e-view-actions '(("another" . ignore)))))
            '(1 2))))

(ert-deftest mailx-review-mu4e-action-names-have-distinct-keys ()
  (let ((keys (seq-map (lambda (action) (aref (car action) 0))
                       (append mailx--mu4e-headers-actions))))
    (should (= (length keys) (length (delete-dups (copy-sequence keys))))))
  (let ((keys (seq-map (lambda (action) (aref (car action) 0)) mailx--mu4e-view-actions)))
    (should (= (length keys) (length (delete-dups (copy-sequence keys)))))))

(ert-deftest mailx-review-mu4e-wrappers-ignore-the-message-argument ()
  (let ((args 'unset)
        (title 'unset))
    (cl-letf (((symbol-function 'mailx-review) (lambda (&rest a) (setq args a)))
              ((symbol-function 'mailx-bulk-stage-current-view)
               (lambda (&rest a) (setq title a))))
      (mailx-review-from-mu4e '(:subject "msg"))
      (mailx-bulk-stage-from-mu4e '(:subject "msg")))
    (should-not args)
    (should-not title)))

(ert-deftest mailx-review-mode-documents-its-keys ()
  (should (string-match-p "mailx-review-accept"
                          (substitute-command-keys (documentation 'mailx-review-mode t))))
  (should (eq (lookup-key mailx-review-mode-map "?") 'mailx-review-menu))
  (should (eq (lookup-key mailx-review-mode-map "m") 'mailx-review-menu))
  (should (eq (lookup-key mailx-review-mode-map "u") 'mailx-review-unmark))
  (should (eq (lookup-key mailx-review-mode-map "d") 'mailx-review-set-outcome))
  (should (eq (lookup-key mailx-review-mode-map "h") 'describe-mode)))

(defmacro test-mailx-review--without-files (names &rest body)
  "Run BODY with the canned message files NAMES deleted, then restore them."
  (declare (indent 1))
  `(unwind-protect
       (progn
         (seq-do (lambda (name) (delete-file (test-mailx-review--path name))) ,names)
         ,@body)
     (seq-do (lambda (name) (write-region "" nil (test-mailx-review--path name))) ,names)))

(ert-deftest mailx-review-load-drops-stale-rows-with-an-index-hint ()
  (test-mailx-review--without-files '("b")
    (let ((state (test-mailx-review--load-with nil)))
      (should (string-match-p "mu4e-update-index" (string-join (caddr state) "\n")))
      (should (string-match-p "Dropped 1 " (string-join (caddr state) "\n")))))
  (test-mailx-review--without-files '("a" "b")
    (with-temp-buffer
      (cl-letf (((symbol-function 'mailx-classify-batch) #'test-mailx-review--batch)
                ((symbol-function 'logx--emit-event) #'ignore))
        (mailx-review-mode)
        (mailx-review--load)
        (should-not mailx-review--entries)))))

(ert-deftest mailx-review-view-of-a-missing-file-is-a-user-error ()
  (test-mailx-review--with-buffer
    (forward-line 1)
    (test-mailx-review--without-files '("b")
      (let ((err (should-error (mailx-review-view) :type 'user-error)))
        (should (string-match-p "mu4e-update-index" (error-message-string err)))))))

(ert-deftest mailx-review-apply-reminds-to-update-the-index-only-for-the-fallback ()
  (seq-do
   (lambda (active)
     (test-mailx-review--with-buffer
       (let ((messages nil))
         (mailx-review-mark (list (car mailx-review--entries)) 'accepted)
         (cl-letf (((symbol-function 'mailx-review-create-plan) (lambda (&rest _) (hitl-plan--make :id "plan-1")))
                      ((symbol-function 'mailx-bulk--mu4e-active-p) (lambda (_root) active))
                   ((symbol-function 'hitl-plan-review) #'ignore)
                   ((symbol-function 'logx--emit-event)
                    (lambda (_level _category text _source _data)
                      (push text messages))))
           (mailx-review-apply))
         (should (eq (and (seq-some (lambda (m) (string-match-p "mu4e-update-index" m)) messages)
                          t)
                     (not active))))))
   '(nil t)))

(ert-deftest mailx-review-apply-records-the-plan-id-on-planned-entries ()
  (test-mailx-review--with-buffer
    (let ((entry (car mailx-review--entries))
          (messages nil))
      (mailx-review-mark (list entry) 'accepted)
      (cl-letf (((symbol-function 'mailx-review-create-plan) (lambda (&rest _) (hitl-plan--make :id "plan-1")))
                ((symbol-function 'mailx-bulk--mu4e-active-p) (lambda (_root) t))
                ((symbol-function 'hitl-plan-review) #'ignore)
                ((symbol-function 'logx--emit-event)
                 (lambda (_level _category text _source _data)
                   (push text messages))))
        (mailx-review-apply))
      (should (eq (map-elt entry :status) 'planned))
      (should (equal (map-elt entry :plan) "plan-1"))
      (should (seq-some (lambda (m) (string-match-p "plan-1" m)) messages))
      (should-not (map-elt (cadr mailx-review--entries) :plan)))))

(ert-deftest mailx-review-reopen-plan-reviews-the-entry-plan ()
  (test-mailx-review--with-buffer
    (let ((entry (car mailx-review--entries))
          (reviewed nil))
      (map-put! entry :status 'planned)
      (map-put! entry :plan "plan-1")
      (cl-letf (((symbol-function 'hitl-plan-get) (lambda (id &rest _) (list 'plan id)))
                ((symbol-function 'hitl-plan-review) (lambda (plan) (setq reviewed plan))))
        (mailx-review-reopen-plan))
      (should (equal reviewed '(plan "plan-1"))))))

(ert-deftest mailx-review-reopen-plan-errors-without-a-plan ()
  (test-mailx-review--with-buffer
    (let ((entry (car mailx-review--entries)))
      (should-error (mailx-review-reopen-plan) :type 'user-error)
      (map-put! entry :status 'planned)
      (map-put! entry :plan "gone")
      (cl-letf (((symbol-function 'hitl-plan-get) (lambda (&rest _) nil))
                ((symbol-function 'hitl-plan-review)
                 (lambda (&rest _) (error "must not review"))))
        (let ((err (should-error (mailx-review-reopen-plan) :type 'user-error)))
          (should (string-match-p "gone" (error-message-string err))))))))

(ert-deftest mailx-review-reopen-plan-key-is-bound ()
  (should (eq (lookup-key mailx-review-mode-map "o") 'mailx-review-reopen-plan)))

(ert-deftest mailx-review-load-lists-proposals-and-unresolved ()
  (test-mailx-review--with-buffer
    (should (= (length mailx-review--entries) 2))
    (should (= (length tabulated-list-entries) 2))
    (let ((proposed (car mailx-review--entries))
          (unresolved (cadr mailx-review--entries)))
      (should (equal (map-elt proposed :source) "rule:r1"))
      (should (eq (map-elt proposed :tier) 'read))
      (should-not (map-elt unresolved :tier))
      (should (equal (map-elt unresolved :folder) "/inbox"))
      (should (equal (map-elt unresolved :source) "none")))))

(ert-deftest mailx-review-load-uses-dry-run ()
  (let ((options nil))
    (with-temp-buffer
      (cl-letf (((symbol-function 'mailx-classify-batch)
                 (lambda (_root opts) (setq options opts) nil)))
        (mailx-review-mode)
        (setq mailx-review--root "/tmp/mail/")
        (mailx-review--load)))
    (should (map-elt options :dry-run))))

(ert-deftest mailx-review-edit-changes-only-the-pending-proposal ()
  (test-mailx-review--with-buffer
    (let ((entry (cadr mailx-review--entries)))
      (mailx-review-edit (list entry) :tier 'junk)
      (mailx-review-edit (list entry) :tags '("spam"))
      (mailx-review-edit (list entry) :folder "/trash")
      (should (eq (map-elt entry :tier) 'junk))
      (should (equal (map-elt entry :tags) '("spam")))
      (should (equal (map-elt entry :folder) "/trash"))
      (should (equal (map-elt entry :message) test-mailx-review--miss)))))

(ert-deftest mailx-review-edit-rejects-invalid-values ()
  (test-mailx-review--with-buffer
    (let ((entry (car mailx-review--entries)))
      (should-error (mailx-review-edit (list entry) :tier 'bogus) :type 'user-error)
      (should-error (mailx-review-edit (list entry) :folder "/a/../b") :type 'user-error)
      (should-error (mailx-review-edit (list entry) :folder "") :type 'user-error)
      (should-error (mailx-review-edit (list entry) :tags '("has space")))
      (should-error (mailx-review-edit (list entry) :tags '("tier:read")))
      (should (eq (map-elt entry :tier) 'read))
      (should (equal (map-elt entry :tags) '("x"))))))

(ert-deftest mailx-review-editing-an-accepted-entry-reopens-it ()
  (test-mailx-review--with-buffer
    (let ((entry (car mailx-review--entries)))
      (mailx-review-mark (list entry) 'accepted)
      (mailx-review-edit (list entry) :tier 'bulk)
      (should (eq (map-elt entry :status) 'pending)))))

(ert-deftest mailx-review-accept-requires-a-tier ()
  (test-mailx-review--with-buffer
    (let ((unresolved (cadr mailx-review--entries)))
      (should-error (mailx-review-mark (list unresolved) 'accepted) :type 'user-error)
      (should (eq (map-elt unresolved :status) 'pending))
      (mailx-review-edit (list unresolved) :tier 'junk)
      (mailx-review-mark (list unresolved) 'accepted)
      (should (eq (map-elt unresolved :status) 'accepted)))))

(ert-deftest mailx-review-accept-all-skips-incomplete-entries ()
  (test-mailx-review--with-buffer
    (mailx-review-accept-all)
    (should (equal (seq-map (lambda (entry) (map-elt entry :status)) mailx-review--entries)
                   '(accepted pending)))))

(ert-deftest mailx-review-commands-act-on-the-region ()
  (test-mailx-review--with-buffer
    (set-mark (point-min))
    (goto-char (point-max))
    (activate-mark)
    (let ((transient-mark-mode t))
      (should (= (length (mailx-review--targets)) 2)))
    (deactivate-mark)
    (goto-char (point-min))
    (should (= (length (mailx-review--targets)) 1))))

(ert-deftest mailx-review-apply-groups-accepted-entries-into-one-plan ()
  (test-mailx-review--with-buffer
    (let ((entry (cadr mailx-review--entries))
          (ops nil)
          (reviewed nil))
      (mailx-review-edit (list entry) :tier 'read)
      (mailx-review-edit (list entry) :tags '("x"))
      (mailx-review-edit (list entry) :folder "/archive")
      (mailx-review-mark mailx-review--entries 'accepted)
      (cl-letf (((symbol-function 'mailx-bulk-ensure-domain) #'ignore)
                ((symbol-function 'hitl-plan-create) (lambda (&rest _) (hitl-plan--make :id "plan-1")))
                ((symbol-function 'hitl-plan-add-op)
                 (lambda (_plan op targets) (push (cons op targets) ops)))
                ((symbol-function 'hitl-plan-review) (lambda (plan) (setq reviewed plan))))
        (mailx-review-apply))
      ;; Both entries share a classification, so one operation covers both.
      (should (= (length ops) 1))
      (should (equal (caar ops) '(classify read ("x") "/archive")))
      (should (equal (seq-map (lambda (target) (map-elt target :message-id)) (cdar ops))
                     '("a@example.org" "b@example.org")))
      (should (equal (hitl-plan-id reviewed) "plan-1"))
      (should (equal (seq-map (lambda (e) (map-elt e :status)) mailx-review--entries)
                     '(planned planned))))))

(ert-deftest mailx-review-apply-without-accepted-entries-does-nothing ()
  (test-mailx-review--with-buffer
    (cl-letf (((symbol-function 'hitl-plan-create)
               (lambda (&rest _) (error "must not create a plan"))))
      (should-error (mailx-review-apply) :type 'user-error))))

(ert-deftest mailx-review-planned-entries-cannot-be-edited-or-replanned ()
  (test-mailx-review--with-buffer
    (let ((entry (car mailx-review--entries)))
      (mailx-review-mark (list entry) 'accepted)
      (map-put! entry :status 'planned)
      (should-error (mailx-review-edit (list entry) :tier 'junk) :type 'user-error)
      (should-error (mailx-review-mark (list entry) 'skipped) :type 'user-error))))

(ert-deftest mailx-review-promote-saves-confirmed-rule ()
  (test-mailx-review--with-buffer
    (let ((saved nil))
      (cl-letf (((symbol-function 'mailx-rules-load) (lambda (&rest _) nil))
                ((symbol-function 'mailx-test-rule)
                 (lambda (&rest _) '(:count 3 :subjects ("hi"))))
                ((symbol-function 'yes-or-no-p) (lambda (&rest _) t))
                ((symbol-function 'mailx-rules-save)
                 (lambda (_root rules) (setq saved rules))))
        (let ((rule (mailx-review-promote-entry (car mailx-review--entries) "/tmp/mail/")))
          (should (mailx-rule-p rule))
          (should (equal saved (list rule)))
          (should (eq (mailx-rule-tier rule) 'read))
          (should (equal (mailx-rule-folder rule) "/archive"))
          (should (mailx-eval-condition (mailx-rule-match rule) test-mailx-review--hit)))))))

(ert-deftest mailx-review-promote-declined-saves-nothing ()
  (test-mailx-review--with-buffer
    (cl-letf (((symbol-function 'mailx-rules-load) (lambda (&rest _) nil))
              ((symbol-function 'mailx-test-rule) (lambda (&rest _) '(:count 1 :subjects nil)))
              ((symbol-function 'yes-or-no-p) (lambda (&rest _) nil))
              ((symbol-function 'mailx-rules-save)
               (lambda (&rest _) (error "must not save"))))
      (should-not (mailx-review-promote-entry (car mailx-review--entries) "/tmp/mail/")))))

(ert-deftest mailx-review-promote-requires-a-tier-and-a-fresh-id ()
  (test-mailx-review--with-buffer
    (should-error (mailx-review-promote-entry (cadr mailx-review--entries) "/tmp/mail/")
                  :type 'user-error)
    (let ((existing nil))
      (cl-letf (((symbol-function 'mailx-rules-load) (lambda (&rest _) existing))
                ((symbol-function 'mailx-test-rule) (lambda (&rest _) '(:count 1 :subjects nil)))
                ((symbol-function 'yes-or-no-p) (lambda (&rest _) t))
                ((symbol-function 'mailx-rules-save) #'ignore))
        (setq existing (list (mailx-review-promote-entry (car mailx-review--entries) "/tmp/mail/")))
        (should-error (mailx-review-promote-entry (car mailx-review--entries) "/tmp/mail/")
                      :type 'user-error)))))

(ert-deftest mailx-review-folder-check-matches-rule-validation ()
  (test-mailx-review--with-buffer
    (let ((entry (car mailx-review--entries)))
      (should-error (mailx-review-edit (list entry) :folder "archive") :type 'user-error)
      (mailx-review-edit (list entry) :folder "/archive")
      (should (equal (map-elt entry :folder) "/archive")))))

(ert-deftest mailx-review-promote-invalid-folder-is-a-readable-error ()
  (test-mailx-review--with-buffer
    (let ((entry (car mailx-review--entries)))
      (map-put! entry :folder "archive")
      (cl-letf (((symbol-function 'mailx-rules-load) (lambda (&rest _) nil))
                ((symbol-function 'mailx-test-rule) (lambda (&rest _) '(:count 1 :subjects nil)))
                ((symbol-function 'yes-or-no-p) (lambda (&rest _) (error "must not prompt")))
                ((symbol-function 'mailx-rules-save)
                 (lambda (&rest _) (error "must not save"))))
        (let ((err (should-error (mailx-review-promote-entry entry "/tmp/mail/")
                                 :type 'user-error)))
          (should-not (string-match-p "#s(" (error-message-string err)))
          (should (string-match-p "prop-a" (error-message-string err))))))))

(defun test-mailx-review--promote-prompt (existing)
  "Promote the first canned entry with EXISTING rules and return the prompt."
  (let ((prompt nil))
    (test-mailx-review--with-buffer
      (cl-letf (((symbol-function 'mailx-rules-load) (lambda (&rest _) existing))
                ((symbol-function 'mailx-test-rule) (lambda (&rest _) '(:count 1 :subjects nil)))
                ((symbol-function 'yes-or-no-p) (lambda (p) (setq prompt p) nil)))
        (mailx-review-promote-entry (car mailx-review--entries) "/tmp/mail/")))
    prompt))

(ert-deftest mailx-review-promote-prompt-names-a-shadowing-rule ()
  (let ((shadow (make-mailx-rule :id 'broad :match '(:from "example") :tier 'junk)))
    (should (string-match-p "shadowed by rule broad"
                            (test-mailx-review--promote-prompt (list shadow))))
    (should-not (string-match-p
                 "shadowed"
                 (test-mailx-review--promote-prompt
                  (list (make-mailx-rule :id 'other :match '(:from "nomatch") :tier 'junk)))))
    (should-not (string-match-p "shadowed" (test-mailx-review--promote-prompt nil)))
    (should (string-match-p "match (:from" (test-mailx-review--promote-prompt nil)))
    (should (string-match-p "will not override" (test-mailx-review--promote-prompt (list shadow))))))

(ert-deftest mailx-review-promote-passes-scope-and-says-to-reclassify ()
  (test-mailx-review--with-buffer
    (let ((scope 'unset)
          (messages nil))
      (cl-letf (((symbol-function 'mailx-review-promote-entry)
                 (lambda (_entry _root &optional s)
                   (setq scope s)
                   (make-mailx-rule :id 'r1 :match '(:from "x"))))
                ((symbol-function 'logx--emit-event)
                 (lambda (_level _category text _source _data)
                   (push text messages))))
        (mailx-review-promote)
        (should-not scope)
        (mailx-review-promote 'address)
        (should (eq scope 'address)))
      (should (string-match-p "g to reclassify" (car messages))))))

(ert-deftest mailx-review-refresh-preserves-manual-edits ()
  (test-mailx-review--with-buffer
    (mailx-review-edit (list (car mailx-review--entries)) :tier 'junk)
    (mailx-review-edit (list (car mailx-review--entries)) :folder "/custom")
    (mailx-review-edit (list (car mailx-review--entries)) :tags '("manual"))
    (mailx-review--revert)
    (should (eq (map-elt (car mailx-review--entries) :tier) 'junk))
    (should (equal (map-elt (car mailx-review--entries) :folder) "/custom"))
    (should (equal (map-elt (car mailx-review--entries) :tags) '("manual")))))

(ert-deftest mailx-review-refresh-failure-preserves-decisions ()
  (test-mailx-review--with-buffer
    (mailx-review-mark (list (car mailx-review--entries)) 'accepted)
    (let ((entries mailx-review--entries)
          (text (buffer-string))
          (rows tabulated-list-entries))
      (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t))
                ((symbol-function 'mailx-review--render)
                 (lambda ()
                   (let ((inhibit-read-only t))
                     (erase-buffer)
                     (insert "partial refresh"))
                   (setq tabulated-list-entries nil)
                   (signal 'buffer-read-only (list (current-buffer))))))
        (should-error (mailx-review--revert) :type 'buffer-read-only))
      (should (equal text (buffer-string)))
      (should (eq rows tabulated-list-entries))
      (should (eq entries mailx-review--entries))
      (should (eq (map-elt (car mailx-review--entries) :status) 'accepted)))))

(ert-deftest mailx-review-revert-confirms-before-discarding-decisions ()
  (test-mailx-review--with-buffer
    (mailx-review-mark (list (car mailx-review--entries)) 'accepted)
    (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) nil)))
      (should-error (mailx-review--revert) :type 'user-error))
    (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t)))
      (mailx-review--revert)
      (should (eq (map-elt (car mailx-review--entries) :status) 'pending)))))

(ert-deftest mailx-review-interactive-edits-act-on-the-line-at-point ()
  (test-mailx-review--with-buffer
    (forward-line 1)
    (cl-letf (((symbol-function 'annotated-completing-read) (lambda (&rest _) "junk"))
              ((symbol-function 'completing-read)
               (lambda (prompt &rest _)
                 (should (string-prefix-p "Folder" prompt))
                 "/trash"))
              ((symbol-function 'completing-read-multiple)
               (lambda (&rest _) '("spam" "bulk"))))
      (mailx-review-set-tier)
      (mailx-review-set-folder)
      (mailx-review-set-tags))
    (let ((entry (cadr mailx-review--entries)))
      (should (eq (map-elt entry :tier) 'junk))
      (should (equal (map-elt entry :folder) "/trash"))
      (should (equal (map-elt entry :tags) '("spam" "bulk"))))
    ;; The entry above point is untouched.
    (should (eq (map-elt (car mailx-review--entries) :tier) 'read))))

(ert-deftest mailx-review-folder-and-outcome-completion ()
  (let* ((root (make-temp-file "mailx-review-folders-" t))
         seen-folders
         seen-outcomes)
    (unwind-protect
        (progn
          (make-directory (expand-file-name "inbox/cur" root) t)
          (make-directory (expand-file-name "receipts/cur" root) t)
          (test-mailx-review--with-buffer
            (setq mailx-review--root root)
            (cl-letf (((symbol-function 'completing-read)
                       (lambda (_prompt coll &rest _)
                         (setq seen-folders coll)
                         "/receipts"))
                      ((symbol-function 'annotated-completing-read)
                       (lambda (coll &rest _)
                         (setq seen-outcomes coll)
                         "skipped")))
              (mailx-review-set-folder)
              (should (member "/inbox" seen-folders))
              (should (member "/receipts" seen-folders))
              (should (member "/archive" seen-folders))
              (should (equal (map-elt (car mailx-review--entries) :folder) "/receipts"))
              (mailx-review-set-outcome)
              (should (equal (seq-map #'car seen-outcomes) '("accepted" "skipped" "pending")))
              (should (eq (map-elt (car mailx-review--entries) :status) 'skipped)))
            (goto-char (point-min))
            (mailx-review-unmark)
            (should (eq (map-elt (car mailx-review--entries) :status) 'pending))))
      (delete-directory root t))))

(ert-deftest mailx-review-load-passes-newest-first-option ()
  (let ((options nil))
    (with-temp-buffer
      (cl-letf (((symbol-function 'mailx-classify-batch)
                 (lambda (_root opts) (setq options opts) nil)))
        (mailx-review-mode)
        (setq mailx-review--root "/tmp/mail/")
        (let ((mailx-review-newest-first t))
          (mailx-review--load)
          (should (eq (plist-get options :newest-first) t)))
        (let ((mailx-review-newest-first nil))
          (mailx-review--load)
          (should-not (plist-get options :newest-first)))))))

(ert-deftest mailx-review-filter-and-tier-column-toggles ()
  (test-mailx-review--with-buffer
    (should (mailx-views-tier-display-visible-p))
    (should (= (length tabulated-list-format) 7))
    (mailx-views-toggle-tier-display)
    (should-not (mailx-views-tier-display-visible-p))
    (should (= (length tabulated-list-format) 6))
    (mailx-views-toggle-tier-display)
    (should (mailx-views-tier-display-visible-p))
    (should (= (length tabulated-list-format) 7))
    (mailx-review-filter-tier 'read)
    (should (= (length tabulated-list-entries) 1))
    (mailx-review-filter-tier 'untiered)
    (should (= (length tabulated-list-entries) 1))
    (mailx-review-filter-tier nil)
    (should (= (length tabulated-list-entries) 2))))

(ert-deftest mailx-review-tier-toggle-and-cycle-in-review-buffer ()
  (test-mailx-review--with-buffer
    (mailx-toggle-tier-read)
    (should-not (map-elt (car mailx-review--entries) :tier))
    (mailx-toggle-tier-read)
    (should (eq (map-elt (car mailx-review--entries) :tier) 'read))
    (mailx-cycle-tier)
    (should (eq (map-elt (car mailx-review--entries) :tier) 'cursory))))

(ert-deftest mailx-review-menu-is-a-valid-transient ()
  (should (get 'mailx-review-menu 'transient--prefix))
  (let ((keys (mapcar (lambda (suffix) (oref suffix key))
                     (transient-suffixes 'mailx-review-menu))))
    (should (> (length keys) 10))
    (should (= (length keys) (length (delete-dups (copy-sequence keys)))))))

(ert-deftest mailx-review-accept-and-skip-advance-point ()
  (test-mailx-review--with-buffer
    (mailx-review-accept)
    (should (eq (map-elt (car mailx-review--entries) :status) 'accepted))
    (should (equal (tabulated-list-get-id) (test-mailx-review--path "b")))
    (mailx-review-skip)
    (should (eq (map-elt (cadr mailx-review--entries) :status) 'skipped))))

(ert-deftest mailx-review-keymap-follows-keybinding-conventions ()
  (map-keymap-internal (lambda (event _binding)
                (when (characterp event)
                  ;; U intentionally prepares real unsubscribe requests.
                  (unless (= event ?U)
                    (should-not (<= ?A event ?Z)))
                  (should (zerop (logand event (lognot #x3fffff))))))
              mailx-review-mode-map))

(provide 'test-mailx-review)
;;; test-mailx-review.el ends here
