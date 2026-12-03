;;; test-mailx-edge.el --- Mail edge-case tests -*- lexical-binding: t; -*-

;;; Commentary:
;; Edge cases for refile rules, unsubscribe parsing, display values and the
;; lazily installed cmdr keybindings.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'map)
(require 'mailx)

(dolist (dir (append '("/usr/share/emacs/site-lisp/mu4e")
                     (file-expand-wildcards "/usr/share/emacs/site-lisp/elpa-src/mu4e*")
                     (file-expand-wildcards "/usr/share/emacs/site-lisp/elpa/mu4e*")))
  (when (and (file-directory-p dir) (not (member dir load-path)))
    (add-to-list 'load-path dir)))

(require 'mu4e)
(require 'mu4e-compose)
(require 'mu4e-headers)

(defvar org-capture-templates nil)

(ert-deftest mailx-edge/refile-folder-defaults-to-archive ()
  (should (equal "/archive" (mailx-refile-folder '(:subject "x")))))

(ert-deftest mailx-edge/field-display-value-variants ()
  (cl-letf (((symbol-function 'mu4e-message-field)
             (lambda (_msg field)
               (pcase field
                 (:none nil)
                 (:str "hello")
                 (:num 42)
                 (:people '((:name "Ann" :email "ann@x.org") (:email "bob@x.org")))))))
    (should (equal "(none)" (mailx--field-display-value nil :none)))
    (should (equal "hello" (mailx--field-display-value nil :str)))
    (should (equal "42" (mailx--field-display-value nil :num)))
    (should (equal "Ann, bob@x.org" (mailx--field-display-value nil :people)))))

(defun mailx-edge--unsubscribe (header)
  "Run `mailx-unsubscribe' against HEADER."
  (cl-letf (((symbol-function 'mu4e-fetch-field) (lambda (&rest _) header)))
    (mailx-unsubscribe 'msg)))

(ert-deftest mailx-edge/unsubscribe-missing-header ()
  (should-error (mailx-edge--unsubscribe nil) :type 'user-error))

(ert-deftest mailx-edge/unsubscribe-header-without-uris ()
  (should-error (mailx-edge--unsubscribe "no brackets here") :type 'user-error))

(ert-deftest mailx-edge/unsubscribe-unknown-scheme ()
  (should-error (mailx-edge--unsubscribe "<ftp://example.org/x>") :type 'user-error))

(ert-deftest mailx-edge/unsubscribe-https-browses ()
  (let (visited)
    (cl-letf (((symbol-function 'browse-url) (lambda (u &rest _) (setq visited u))))
      (mailx-edge--unsubscribe "<https://example.org/u>"))
    (should (equal "https://example.org/u" visited))))

(ert-deftest mailx-edge/unsubscribe-multiple-prompts ()
  (let (visited)
    (cl-letf (((symbol-function 'browse-url) (lambda (u &rest _) (setq visited u)))
              ((symbol-function 'completing-read) (lambda (_p uris &rest _) (cadr uris))))
      (mailx-edge--unsubscribe "<mailto:a@x.org>, <https://example.org/two>"))
    (should (equal "https://example.org/two" visited))))

(defvar mu4e-main-mode-hook)
(defvar mu4e-headers-mode-hook)
(defvar mu4e-view-mode-hook)
(defvar mu4e-compose-mode-hook)

(ert-deftest mailx-edge/home-frame-hooks-are-owned-by-global-mode ()
  "Enable home-frame hooks once and remove them on disable."
  (let ((mu4e-main-mode-hook nil)
        (mu4e-headers-mode-hook nil)
        (mu4e-view-mode-hook nil)
        (mu4e-compose-mode-hook nil))
    (cl-letf (((symbol-function 'cmdr-frame-record-home-frame) #'ignore))
      (mailx-global--enable-hooks)
      (mailx-global--enable-hooks)
      (seq-do (lambda (hook)
                (should (= 1 (length (seq-filter
                                      (lambda (fn) (eq fn 'cmdr-frame-record-home-frame))
                                      (symbol-value hook))))))
              mailx-frame-home-hooks)
      (mailx-global--disable-hooks)
      (seq-do (lambda (hook)
                (should-not (memq #'cmdr-frame-record-home-frame (symbol-value hook))))
              mailx-frame-home-hooks))))

(ert-deftest mailx-edge/home-frame-hooks-activate-after-cmdr-loads ()
  "Install home-frame hooks if cmdr becomes available after mailx."
  (let ((mu4e-main-mode-hook nil)
        (mu4e-headers-mode-hook nil)
        (mu4e-view-mode-hook nil)
        (mu4e-compose-mode-hook nil)
        (after-load-functions nil)
        (mailx-global-mode t))
    (cl-letf (((symbol-function 'cmdr-frame-record-home-frame) nil))
      (mailx-global--enable-hooks)
      (should-not (memq #'cmdr-frame-record-home-frame mu4e-main-mode-hook))
      (fset 'cmdr-frame-record-home-frame #'ignore)
      (run-hook-with-args 'after-load-functions "cmdr-frame")
      (should-not (memq #'mailx-global--maybe-enable-home-frames after-load-functions))
      (seq-do (lambda (hook)
                (should (memq #'cmdr-frame-record-home-frame (symbol-value hook))))
              mailx-frame-home-hooks)
      (fmakunbound 'cmdr-frame-record-home-frame)
      (mailx-global--disable-hooks)
      (seq-do (lambda (hook)
                (should-not (memq #'cmdr-frame-record-home-frame (symbol-value hook))))
              mailx-frame-home-hooks))))

(ert-deftest mailx-edge/home-frame-observer-removed-on-disable ()
  "Stop waiting for cmdr when mailx is disabled first."
  (let ((after-load-functions nil))
    (cl-letf (((symbol-function 'cmdr-frame-record-home-frame) nil))
      (mailx-global--enable-hooks)
      (should (memq #'mailx-global--maybe-enable-home-frames after-load-functions))
      (mailx-global--disable-hooks)
      (should-not (memq #'mailx-global--maybe-enable-home-frames after-load-functions)))))

(defvar cmdr-spec-mail-activate-hook)
(defvar message-mode-hook)

(ert-deftest mailx-edge/mail-integration-hooks-are-reversible ()
  "Set up Mu4e once even when multiple lifecycle hooks run."
  (let ((cmdr-spec-mail-activate-hook nil)
        (mu4e-main-mode-hook nil)
        (mu4e-headers-mode-hook nil)
        (mu4e-view-mode-hook nil)
        (mu4e-compose-mode-hook nil)
        (message-mode-hook nil)
        (mailx-global--mu4e-active nil)
        (setups 0)
        (teardowns 0))
    (cl-letf (((symbol-function 'mailx-views-setup)
               (lambda () (setq setups (1+ setups))))
              ((symbol-function 'mailx-views-teardown)
               (lambda () (setq teardowns (1+ teardowns)))))
      (unwind-protect
          (progn
            (mailx-global--enable-hooks)
            (run-hooks 'cmdr-spec-mail-activate-hook)
            (run-hooks 'mu4e-main-mode-hook)
            (should (= setups 1))
            (should (memq #'mailx-global--enable-message message-mode-hook))
            (mailx-global--disable-mu4e)
            (should (= teardowns 1)))
        (mailx-global--disable-hooks))
      (should-not (memq #'mailx-global--enable-mu4e cmdr-spec-mail-activate-hook))
      (should-not (memq #'mailx-global--enable-message message-mode-hook)))))

(ert-deftest mailx-edge/message-and-draft-restore-nil-values ()
  "Repeated lifecycle calls preserve initially nil global values."
  (let ((message-cite-style nil)
        (message-cite-style-gmail '((message-cite-reply-position . above)))
        (mailx-global--saved-message-cite-style nil)
        (mailx-global--message-cite-style-saved-p nil)
        (mu4e--header-separator nil)
        (mailx-global--saved-header-separator nil)
        (mailx-global--header-separator-saved-p nil)
        (mm-discouraged-alternatives '("text/html"))
        (mailx-global--added-discouraged-alternatives nil))
    (mailx-global--enable-message)
    (mailx-global--enable-message)
    (should message-cite-style)
    (mailx-global--disable-message)
    (should-not message-cite-style)
    (should (equal mm-discouraged-alternatives '("text/html")))
    (mailx-global--enable-mu4e-draft)
    (mailx-global--enable-mu4e-draft)
    (should mu4e--header-separator)
    (mailx-global--disable-mu4e-draft)
    (should-not mu4e--header-separator)))

(ert-deftest mailx-edge/delimit-headers-configures-lazy-draft ()
  "Configure the delimiter when mu4e-draft loads after Mailx."
  (let ((mu4e--header-separator "mu4e default")
        (mail-header-separator "mailx separator")
        (advice-already-installed
         (advice-member-p #'mailx-global--enable-mu4e-draft
                          'mu4e--delimit-headers))
        (mailx-global--saved-header-separator nil)
        (mailx-global--header-separator-saved-p nil))
    (unwind-protect
        (progn
          (mailx-global--enable-advice)
          (load (locate-library "mu4e-draft") nil t)
          (setq mu4e--header-separator "mu4e default")
          (with-temp-buffer
            (insert "Subject: Example\n\nBody\n")
            (mu4e--delimit-headers)
            (should (equal (substring-no-properties mu4e--header-separator)
                           mail-header-separator))
            (should (string-match-p "^mailx separator$" (buffer-string)))
            (mu4e--delimit-headers t)
            (should (equal (buffer-string) "Subject: Example\n\nBody\n"))))
      (unless advice-already-installed
        (mailx-global--disable-advice))
      (mailx-global--disable-mu4e-draft))
    (should (equal mu4e--header-separator "mu4e default"))))

(defvar features)
(defvar org-mode-hook)

(ert-deftest mailx-edge/org-integration-waits-for-org-load ()
  "Do not initialize Org integration until Org has loaded."
  (let ((was-enabled mailx-global-mode))
    (unwind-protect
        (progn
          (when was-enabled (mailx-global-mode -1))
          (let ((features (delq 'org (copy-sequence features)))
                (org-mode-hook nil)
                (setups 0))
            (cl-letf (((symbol-function 'mailx-global--enable-org)
                       (lambda () (setq setups (1+ setups)))))
              (unwind-protect
                  (progn
                    (mailx-global-mode 1)
                    (should (= setups 0))
                    (should (memq #'mailx-global--enable-org org-mode-hook))
                    (provide 'org)
                    (run-hooks 'org-mode-hook)
                    (should (= setups 1))
                    (mailx-global-mode -1)
                    (should-not (memq #'mailx-global--enable-org org-mode-hook)))
                (when mailx-global-mode (mailx-global-mode -1))))))
      (when was-enabled (mailx-global-mode 1)))))

(ert-deftest mailx-edge/capture-first-registers-mail-template ()
  "The first capture sees Mailx templates without a prior Org buffer."
  (let ((was-enabled mailx-global-mode))
    (unwind-protect
        (progn
          (when was-enabled (mailx-global-mode -1))
          (let ((features (delq 'org (copy-sequence features)))
                (org-capture-templates nil)
                (org-mode-hook nil)
                (saw-template nil))
            (cl-letf (((symbol-function 'org-capture)
                       (lambda (&rest _)
                         (setq saw-template (assoc "m" org-capture-templates)))))
              (unwind-protect
                  (progn
                    (mailx-global-mode 1)
                    (provide 'org)
                    (org-capture)
                    (should saw-template)
                    (should-not (advice-member-p #'mailx-global--enable-org
                                                 'org-capture)))
                (mailx-global-mode -1)))))
      (when was-enabled (mailx-global-mode 1)))))

(ert-deftest mailx-edge/capture-org-setup-retries-and-cleans-up ()
  "An error retains first-capture advice, and disabling removes it."
  (let ((was-enabled mailx-global-mode))
    (unwind-protect
        (progn
          (when was-enabled (mailx-global-mode -1))
          (let ((features (delq 'org (copy-sequence features)))
                (org-mode-hook nil)
                (calls 0))
            (cl-letf (((symbol-function 'org-capture) #'ignore)
                      ((symbol-function 'mailx-org-setup)
                       (lambda ()
                         (setq calls (1+ calls))
                         (when (= calls 1) (error "setup failed")))))
              (unwind-protect
                  (progn
                    (mailx-global-mode 1)
                    (provide 'org)
                    (should-error (org-capture))
                    (should (advice-member-p #'mailx-global--enable-org 'org-capture))
                    (org-capture)
                    (should (= calls 2))
                    (should-not (advice-member-p #'mailx-global--enable-org 'org-capture))
                    (mailx-global-mode -1)
                    (should-not (advice-member-p #'mailx-global--enable-org 'orgx-capture)))
                (mailx-global-mode -1)))))
      (when was-enabled (mailx-global-mode 1)))))

(ert-deftest mailx-edge/capture-setup-cancelled-before-first-use ()
  "Disabling Mailx removes pending capture setup without loading Org."
  (let ((was-enabled mailx-global-mode))
    (unwind-protect
        (progn
          (when was-enabled (mailx-global-mode -1))
          (let ((features (delq 'org (copy-sequence features)))
                (org-mode-hook nil))
            (unwind-protect
                (progn
                  (mailx-global-mode 1)
                  (should (advice-member-p #'mailx-global--enable-org 'org-capture))
                  (should (advice-member-p #'mailx-global--enable-org 'orgx-capture))
                  (mailx-global-mode -1)
                  (should-not (advice-member-p #'mailx-global--enable-org 'org-capture))
                  (should-not (advice-member-p #'mailx-global--enable-org 'orgx-capture))
                  (should-not (memq #'mailx-global--enable-org org-mode-hook)))
              (when mailx-global-mode (mailx-global-mode -1)))))
      (when was-enabled (mailx-global-mode 1)))))

(ert-deftest mailx-edge/global-mode-lifecycle-and-managed-settings ()
  (unwind-protect
      (progn
        (mailx-global-mode -1)
        (let ((mail-specify-envelope-from nil)
              (mu4e-refile-folder nil)
              (message-send-mail-function nil)
              (mml-secure-openpgp-sign-with-sender nil)
              (compose-mail-user-agent-warnings t)
              (mu4e-search-include-related t)
              (mu4e-search-results-limit 500)
              (message-fill-column 70)
              (mu4e-compose-complete-only-after nil)
              (org-capture-templates '(("t" "tasks"))))
          (should-not mailx-global-mode)
          (should-not (advice-function-member-p #'mailx--ad-guard-save (advice--symbol-function 'basic-save-buffer)))
          (should-not (member mailx--display-buffer-entry display-buffer-alist))
          (should-not (assoc "m" org-capture-templates))
          (should-not (memq #'whitespace-cleanup mu4e-compose-mode-hook))
          (mailx-global-mode 1)
          (should mailx-global-mode)
          (should (eq mail-specify-envelope-from t))
          (should (eq mu4e-refile-folder 'mailx-refile-folder))
          (should (eq message-send-mail-function 'message-send-mail-with-sendmail))
          (should (eq mml-secure-openpgp-sign-with-sender t))
          (should (null compose-mail-user-agent-warnings))
          (should (null mu4e-search-include-related))
          (should (eq mu4e-search-results-limit 1000))
          (should (eq message-fill-column 80))
          (should (stringp mu4e-compose-complete-only-after))
          (should (advice-function-member-p #'mailx--ad-guard-save (advice--symbol-function 'basic-save-buffer)))
          (should (member mailx--display-buffer-entry display-buffer-alist))
          (should (assoc "m" org-capture-templates))
          (should (memq #'whitespace-cleanup mu4e-compose-mode-hook))
          (mailx-global-mode -1)
          (should-not mailx-global-mode)
          (should (null mail-specify-envelope-from))
          (should (null mu4e-refile-folder))
          (should (null message-send-mail-function))
          (should (null mml-secure-openpgp-sign-with-sender))
          (should (eq compose-mail-user-agent-warnings t))
          (should (eq mu4e-search-include-related t))
          (should (eq mu4e-search-results-limit 500))
          (should (eq message-fill-column 70))
          (should (null mu4e-compose-complete-only-after))
          (should-not (advice-function-member-p #'mailx--ad-guard-save (advice--symbol-function 'basic-save-buffer)))
          (should-not (member mailx--display-buffer-entry display-buffer-alist))
          (should-not (assoc "m" org-capture-templates))
          (should-not (memq #'whitespace-cleanup mu4e-compose-mode-hook))))
    (mailx-global-mode 1)))

(ert-deftest mailx-edge/global-mode-enables-mu4e-when-loaded-later ()
  "Enabling `mailx-global-mode' before mu4e activates views once mu4e loads."
  (let ((was-enabled mailx-global-mode))
    (unwind-protect
        (progn
          (when was-enabled (mailx-global-mode -1))
          (let ((features (seq-difference (copy-sequence features) '(mu4e mu4e-draft message)))
                (after-load-functions (copy-sequence after-load-functions))
                (mailx-global--mu4e-active nil)
                (enabled 0))
            (cl-letf (((symbol-function 'mailx-global--enable-mu4e)
                       (lambda ()
                         (when (featurep 'mu4e)
                           (setq enabled (1+ enabled)
                                 mailx-global--mu4e-active t))))
                      ((symbol-function 'mailx-global--enable-mu4e-draft) #'ignore)
                      ((symbol-function 'mailx-global--enable-message) #'ignore))
              (unwind-protect
                  (progn
                    (mailx-global-mode 1)
                    (should (= enabled 0))
                    (should (memq #'mailx-global--on-after-load after-load-functions))
                    (provide 'mu4e)
                    (run-hook-with-args 'after-load-functions "mu4e.el")
                    (should (= enabled 1))
                    (provide 'mu4e-draft)
                    (provide 'message)
                    (run-hook-with-args 'after-load-functions "message.el")
                    (should-not (memq #'mailx-global--on-after-load after-load-functions)))
                (when mailx-global-mode (mailx-global-mode -1))))))
      (when was-enabled (mailx-global-mode 1)))))

(provide 'test-mailx-edge)
;;; test-mailx-edge.el ends here
