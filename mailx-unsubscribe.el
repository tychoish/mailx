;;; mailx-unsubscribe.el --- Prepare unsubscribe requests for selected mail -*- lexical-binding: t; -*-

;; Package-Requires: ((emacs "29.1"))

;;; Commentary:
;; Prepare reviewable drafts or open advertised websites.  Preparation never
;; sends email or records a successful unsubscribe.  All method choices are
;; collected before opening requests, so cancelling selection has no effects.

;;; Code:

(require 'map)
(require 'seq)
(require 'subr-x)
(require 'mail-utils)
(require 'url-parse)
(require 'url-mailto)

(declare-function mu4e-message-at-point "mu4e-message" (&optional no-error))
(declare-function mu4e-fetch-field "mu4e-message" (message field))
(declare-function mailx-review--targets "mailx-review" ())

(defun mailx--unsubscribe-select-uri (header &optional choose-method)
  "Select a supported URI from HEADER, asking when CHOOSE-METHOD is non-nil."
  (let (uris)
    (with-temp-buffer
      (insert header)
      (goto-char (point-min))
      (while (re-search-forward "<\\([^>]+\\)>" nil t)
        (push (string-trim (match-string 1)) uris)))
    (setq uris (delete-dups (nreverse uris)))
    (unless uris (user-error "No unsubscribe URIs in List-Unsubscribe header"))
    (unless choose-method
      (when-let* ((email (seq-filter (lambda (uri) (string-prefix-p "mailto:" uri)) uris)))
        (setq uris email)))
    (let ((uri (if (cdr uris)
                   (completing-read "Unsubscribe via: " uris nil t)
                 (car uris))))
      (unless (string-match-p "\\`\\(?:mailto:\\|https?://\\)" uri)
        (user-error "Unrecognized URI scheme in List-Unsubscribe: %s" uri))
      uri)))

(defun mailx--unsubscribe-open-uri (uri)
  "Prepare an email draft or open a website for the selected URI."
  (if (string-prefix-p "mailto:" uri)
      (url-mailto (url-generic-parse-url uri))
    (browse-url uri)))

(defun mailx--unsubscribe-field (message field property)
  "Read FIELD from MESSAGE's PROPERTY, file, or current mu4e message."
  (or (map-elt message property)
      (if-let* ((path (map-elt message :path)))
          (with-temp-buffer
            (insert-file-contents path)
            (goto-char (point-min))
            (unless (re-search-forward "^\r?$" nil t)
              (user-error "Message has no header/body separator"))
            (narrow-to-region (point-min) (match-beginning 0))
            (goto-char (point-min))
            (mail-fetch-field field nil t))
        (when (and (map-elt message :docid) (fboundp 'mu4e-fetch-field))
          (mu4e-fetch-field message field)))))

(defun mailx--unsubscribe-collect (messages choose-method)
  "Collect unique requests from MESSAGES, honoring CHOOSE-METHOD.
Report missing headers per message and finish all choices before opening."
  (let (requests seen errors (duplicates 0))
    (seq-do
     (lambda (message)
       (condition-case err
           (let* ((header (or (mailx--unsubscribe-field message "List-Unsubscribe" :list-unsubscribe)
                              (user-error "No List-Unsubscribe header found")))
                  (uri (mailx--unsubscribe-select-uri header choose-method))
                  (identity (mailx--unsubscribe-field message "List-Id" :list))
                  (list-id (if (and identity (string-match "<\\([^>]+\\)>" identity))
                               (match-string 1 identity)
                             identity))
                  (key (list (and list-id (downcase (string-trim list-id))) uri)))
             (if (member key seen)
                 (setq duplicates (1+ duplicates))
               (push key seen)
               (push uri requests)))
         (error (push (cons (map-elt message :message-id) (error-message-string err)) errors))))
     messages)
    (list :requests (nreverse requests) :duplicates duplicates :errors (nreverse errors))))

(defun mailx-prepare-unsubscribes (messages &optional choose-method)
  "Prepare one unsubscribe request per list and selected endpoint in MESSAGES.
CHOOSE-METHOD asks among all methods rather than preferring email.  Return
:prepared URIs, :duplicates count, :errors and :cancelled.  No mail is sent.
A quit during method selection opens nothing.  A quit while opening leaves
already prepared requests available for review and stops opening more."
  (unless (and (proper-list-p messages) messages)
    (user-error "Select at least one message"))
  (if-let* ((selection (condition-case nil
                          (mailx--unsubscribe-collect messages choose-method)
                        (quit nil))))
      (let ((errors (reverse (map-elt selection :errors))) prepared cancelled)
        (seq-do
         (lambda (uri)
           (unless cancelled
             (condition-case err
                 (progn (mailx--unsubscribe-open-uri uri) (push uri prepared))
               (quit (setq cancelled t))
               (error (push (cons uri (error-message-string err)) errors)))))
         (map-elt selection :requests))
        (list :prepared (nreverse prepared) :duplicates (map-elt selection :duplicates)
              :errors (nreverse errors) :cancelled cancelled))
    (list :prepared nil :duplicates 0 :errors nil :cancelled t)))

(defun mailx--unsubscribe-selected-messages ()
  "Return selected review or mu4e messages, or the current message."
  (cond
   ((derived-mode-p 'mailx-review-mode)
    (seq-map (lambda (entry) (map-elt entry :message)) (mailx-review--targets)))
   ((and (derived-mode-p 'mu4e-headers-mode) (use-region-p))
    (let ((end (region-end)) messages)
      (save-excursion
        (goto-char (region-beginning))
        (beginning-of-line)
        (while (< (point) end)
          (when-let* ((message (mu4e-message-at-point t))) (push message messages))
          (forward-line 1)))
      (nreverse messages)))
   ((derived-mode-p 'mu4e-headers-mode 'mu4e-view-mode)
    (list (mu4e-message-at-point)))
   (t (user-error "Use this command in mailx review or a mu4e mail buffer"))))

;;;###autoload
(defun mailx-unsubscribe-selected (&optional choose-method)
  "Prepare unsubscribe requests for the region, or the message at point.
A prefix argument CHOOSE-METHOD offers all advertised methods.
Show a summary including per-message errors, without changing mail."
  (interactive "P")
  (let ((result (mailx-prepare-unsubscribes (mailx--unsubscribe-selected-messages) choose-method)))
    (message "%s: %d requests prepared, %d duplicates, %d errors%s"
             (if (map-elt result :cancelled) "Cancelled" "Unsubscribe")
             (length (map-elt result :prepared)) (map-elt result :duplicates)
             (length (map-elt result :errors))
             (if (map-elt result :errors)
                 (format "; %s" (mapconcat #'cdr (map-elt result :errors) "; "))
               ""))
    result))

(provide 'mailx-unsubscribe)
;;; mailx-unsubscribe.el ends here
