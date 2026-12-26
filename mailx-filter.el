;;; mailx-filter.el --- Apply saved routing rules to staging mail -*- lexical-binding: t; -*-

;; Package-Requires: ((emacs "29.1") (logx "0.2.0") (hitl "0.1.0"))

;;; Commentary:
;; Preview complete saved-rule matches, stage them as an ordered HITL plan,
;; or explicitly execute them.  The optional after-index mode requires the
;; original mu4e server throughout execution and never falls back to files.

;;; Code:

(require 'mailx-review)
(require 'hitl-plan-ui)
(require 'map)
(require 'seq)
(require 'subr-x)
(require 'logx)

(declare-function mu4e-root-maildir "mu4e-helpers" ())
(defvar mu4e-index-updated-hook)
(defvar mu4e--server-indexing)
(defvar message-directory)
(defvar mailx-auto-filter-mode nil)

(defgroup mailx-filter nil
  "Applying saved rules to unclassified staging mail."
  :group 'mailx)

(defcustom mailx-filter-limit 500
  "Maximum candidate messages considered per filtering batch."
  :type 'integer
  :group 'mailx-filter)

(defvar mailx-filter--busy-roots nil
  "Canonical mail roots currently executing a filtering plan.")
(defvar mailx-filter--timers nil
  "Alist of mail roots and pending after-index timers.")
(defvar-local mailx-filter--report nil
  "Saved-rule preview displayed in the current buffer.")

(defun mailx-filter--directory (root)
  "Resolve ROOT's plan directory without using another active account."
  (let ((message-directory root)) (mailx-bulk-plan-directory)))

(defun mailx-filter--unfinished-plan (root)
  "Find an unfinished saved filtering plan belonging to ROOT."
  (seq-find
   (lambda (plan)
     (and (equal (map-elt (hitl-plan-metadata plan) :mailx-filter-root) root)
          (not (eq (hitl-plan-status plan) 'discarded))
          (seq-some (lambda (step) (not (memq (hitl-plan-step-status step) '(done skipped))))
                    (hitl-plan-steps plan))))
   (hitl-plan-list nil (mailx-filter--directory root) 'mailx)))

(defun mailx-filter--complete-rule-p (rule)
  "Return non-nil if RULE has a tier and a destination outside staging."
  (and (memq (mailx-rule-tier rule) mailx-attention-tiers)
       (mailx-rule-folder rule)
       (not (mailx-staging-folder-p (mailx-rule-folder rule)))
       (condition-case nil
           (mailx-bulk-check-folder (mailx-rule-folder rule))
         (user-error nil))))

(defun mailx-filter--candidate-query (scope rules)
  "Narrow SCOPE to complete RULES when all conditions translate to mu.
Otherwise retain SCOPE and report truncation at the candidate limit."
  (condition-case nil
      (format "(%s) AND (%s)" scope
              (mapconcat (lambda (rule)
                           (format "(%s)" (mailx-condition-to-mu-query (mailx-rule-match rule))))
                         rules " OR "))
    (error scope)))

(defun mailx-filter--preview (root options)
  "Return complete rule proposals for ROOT, scoped and limited by OPTIONS."
  (let* ((limit (or (map-elt options :limit) mailx-filter-limit))
         (scope (mailx-staging-query t))
         (extra (map-elt options :query))
         (rules (mailx-rules-load root))
         (eligible (seq-filter #'mailx-filter--complete-rule-p rules)))
    (unless (and (integerp limit) (> limit 0))
      (user-error "Filtering limit must be a positive integer"))
    (when (plist-member options :query)
      (unless (and (stringp extra) (not (string-empty-p (string-trim extra))))
        (user-error "Filtering query must be nonempty"))
      (setq scope (format "(%s) AND (%s)" scope extra)))
    (let* ((query (mailx-filter--candidate-query scope eligible))
           (messages (when eligible (mailx--mu-find root query limit)))
           (proposals
            (seq-keep
             (lambda (message)
               (when-let* ((rule (mailx-classify-by-rules message rules))
                           ((mailx-filter--complete-rule-p rule))
                           ((mailx-bulk-message-id-valid-p (map-elt message :message-id)))
                           (path (map-elt message :path))
                           ((and (stringp path) (file-regular-p path))))
                 (list :message message :tier (mailx-rule-tier rule)
                       :folder (mailx-rule-folder rule) :tags (mailx-rule-tags rule))))
             messages)))
      (list :root root :query scope :proposals proposals
            :truncated (= (length messages) limit) :considered (length messages)))))

(defun mailx-filter--create-plan (report &optional require-server)
  "Save an ordered plan for REPORT, guarding REQUIRE-SERVER per target."
  (let ((root (map-elt report :root)))
    (mailx-bulk-ensure-domain)
    (hitl-plan-create
     :domain 'mailx :description "mailx-filter" :execution 'steps
     :directory (mailx-filter--directory root)
     :metadata (list :mailx-filter-root root :query (map-elt report :query)
                     :automatic require-server)
     :steps
     (seq-map (lambda (proposal)
                (let ((message (map-elt proposal :message)))
                  (list :target (list :root root :message-id (map-elt message :message-id)
                                      :subject (map-elt message :subject) :path (map-elt message :path)
                                      :require-server require-server)
                        :op (list 'classify (map-elt proposal :tier)
                                  (map-elt proposal :tags) (map-elt proposal :folder)))))
              (map-elt report :proposals)))))

(defun mailx-filter--finished (plan)
  "Release the filtering root after asynchronous PLAN execution."
  (setq mailx-filter--busy-roots
        (delete (map-elt (hitl-plan-metadata plan) :mailx-filter-root) mailx-filter--busy-roots)))

(defun mailx-filter--execute (root plan options)
  "Execute PLAN for ROOT using explicit coordination and OPTIONS."
  (unless (or (mailx-bulk--mu4e-active-p root)
              (eq (map-elt options :coordination) 'exclusive-access))
    (user-error "Filtering needs the active mu4e server or explicit exclusive-access coordination"))
  (when (seq-some (lambda (step) (memq (hitl-plan-step-status step) '(failed waiting)))
                  (hitl-plan-steps plan))
    (user-error "Plan %s needs review: retry its failed steps or discard it" (hitl-plan-id plan)))
  (when (and (map-elt options :require-server)
             (not (map-elt (hitl-plan-metadata plan) :automatic)))
    (user-error "Review the existing manual filter plan %s first" (hitl-plan-id plan)))
  (push root mailx-filter--busy-roots)
  (condition-case err
      (if (map-elt options :async)
          (hitl-plan-execute-async plan :pause-on-error t :on-finish #'mailx-filter--finished)
        (unwind-protect (hitl-plan-execute plan)
          (mailx-filter--finished plan)))
    ((error quit)
     (mailx-filter--finished plan)
     (signal (car err) (cdr err)))))

;;;###autoload
(defun mailx-filter-staging (root &optional options)
  "Preview or apply complete saved-rule matches in staging under ROOT.
OPTIONS accepts :query to narrow staging, :limit, and :dry-run (default t).
With :dry-run nil, save and execute a plan, or only save with :stage-only t.
Execution requires mu4e or :coordination `exclusive-access'.  :async uses
cooperative plan execution.  :require-server disallows file fallback.
Return :proposals, :truncated and :plan.  Resume unfinished filtering plans
without repeating completed steps.  Interactive calls preview by default."
  (interactive (list (mailx-current-maildir)))
  (unless (and (stringp root) (not (file-remote-p root)) (file-directory-p root))
    (user-error "Filtering requires a local mail root"))
  (setq root (file-name-as-directory (file-truename root)))
  (when (or (member root mailx-filter--busy-roots)
            (bound-and-true-p mu4e--server-indexing)
            (hitl-plan-list '(running) (mailx-filter--directory root) 'mailx))
    (user-error "Wait for indexing and other mail plans to finish"))
  (let* ((report (mailx-filter--preview root options))
         (existing (mailx-filter--unfinished-plan root))
         (dry-run (if (plist-member options :dry-run) (map-elt options :dry-run) t)))
    (when existing
      (unless (equal (map-elt (hitl-plan-metadata existing) :query) (map-elt report :query))
        (user-error "Finish or discard filter plan %s before changing its query" (hitl-plan-id existing)))
      (setq report (plist-put report :plan existing)))
    (when (and (not dry-run) (or existing (map-elt report :proposals)))
      (let ((plan (or existing (mailx-filter--create-plan report (map-elt options :require-server)))))
        (setq report (plist-put report :plan plan))
        (unless (map-elt options :stage-only) (mailx-filter--execute root plan options))))
    (when (called-interactively-p 'interactive) (mailx-filter--show report))
    report))

(defun mailx-filter--show (report)
  "Display REPORT without moving messages or saving a plan."
  (let ((buffer (get-buffer-create (format "*mailx-filter: %s*" (map-elt report :root)))))
    (with-current-buffer buffer
      (mailx-filter-mode)
      (setq mailx-filter--report report)
      (setq tabulated-list-entries
            (seq-map (lambda (proposal)
                       (let ((message (map-elt proposal :message)))
                         (list (map-elt message :path)
                               (vector (symbol-name (map-elt proposal :tier))
                                       (map-elt proposal :folder) (or (map-elt message :subject) "")))))
                     (map-elt report :proposals)))
      (setq mode-line-process (if (map-elt report :truncated) " [more candidates may remain]" ""))
      (tabulated-list-print))
    (pop-to-buffer buffer)))

(defun mailx-filter-stage-preview ()
  "Save the previewed matches as a plan, or reopen its unfinished plan."
  (interactive)
  (unless (or (map-elt mailx-filter--report :proposals) (map-elt mailx-filter--report :plan))
    (user-error "No complete saved-rule matches"))
  (let* ((root (map-elt mailx-filter--report :root))
         (existing (mailx-filter--unfinished-plan root))
         (plan (or existing (mailx-filter--create-plan mailx-filter--report))))
    (setq mailx-filter--report (plist-put mailx-filter--report :plan plan))
    (hitl-plan-review plan)))

(defun mailx-filter--refresh ()
  "Refresh the current saved-rule preview."
  (interactive)
  (mailx-filter--show (mailx-filter-staging (map-elt mailx-filter--report :root))))

(defvar-keymap mailx-filter-mode-map
  :parent tabulated-list-mode-map
  "x" #'mailx-filter-stage-preview
  "g" #'mailx-filter--refresh)

(define-derived-mode mailx-filter-mode tabulated-list-mode "Mailx-Filter"
  "Saved-rule preview.  Press x to stage a plan, then execute that plan."
  (setq tabulated-list-format [("Tier" 8 t) ("Folder" 24 t) ("Subject" 0 t)])
  (tabulated-list-init-header))

(defun mailx-filter--auto-run (root)
  "Apply rules after indexing only while ROOT's original server is active."
  (setq mailx-filter--timers (assoc-delete-all root mailx-filter--timers))
  (when (and mailx-auto-filter-mode (mailx-bulk--mu4e-active-p root)
             (not (member root mailx-filter--busy-roots)))
    (condition-case err
        (mailx-filter-staging root '(:dry-run nil :async t :require-server t))
      (error (logx-warn :cat 'mailx.filter :msg (error-message-string err) :root root)))))

(defun mailx-filter--after-index ()
  "Defer filtering for the indexed root until Emacs is idle."
  (when (and mailx-auto-filter-mode (fboundp 'mu4e-root-maildir))
    (let ((root (file-name-as-directory (file-truename (mu4e-root-maildir)))))
      (when (and (mailx-bulk--mu4e-active-p root)
                 (not (member root mailx-filter--busy-roots))
                 (not (assoc root mailx-filter--timers)))
        (push (cons root (run-with-idle-timer 0 nil #'mailx-filter--auto-run root))
              mailx-filter--timers)))))

;;;###autoload
(define-minor-mode mailx-auto-filter-mode
  "Apply complete saved rules after mu4e indexing, when explicitly enabled.
Use only for rules you have reviewed.  Disabling cancels queued batches;
already running plans keep their saved progress and execution controls."
  :global t :group 'mailx-filter
  (if mailx-auto-filter-mode
      (add-hook 'mu4e-index-updated-hook #'mailx-filter--after-index)
    (remove-hook 'mu4e-index-updated-hook #'mailx-filter--after-index)
    (seq-do (lambda (entry) (cancel-timer (cdr entry))) mailx-filter--timers)
    (setq mailx-filter--timers nil)))

(provide 'mailx-filter)
;;; mailx-filter.el ends here
