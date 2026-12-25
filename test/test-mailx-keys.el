;;; test-mailx-keys.el --- Tests for mailx keymaps and minor modes -*- lexical-binding: t; -*-

;;; Commentary:
;; mailx owns its bindings.  These tests pin `mailx-command-map' and the
;; compose/headers minor-mode keymaps that cmdr and mu4e hook into.

;;; Code:
(require 'ert)
(require 'cl-lib)
(require 'mailx-keys)

(ert-deftest mailx-keys/command-map-holds-mailx-and-mu4e-commands ()
  (should (eq (keymap-lookup mailx-command-map "x") #'mailx-execute-extended-command))
  (should (eq (keymap-lookup mailx-command-map "a") #'mailx-select-account))
  (should (eq (keymap-lookup mailx-command-map "v") #'mailx-jump-to-tier))
  (should (eq (keymap-lookup mailx-command-map "s") #'mailx-bulk-stage-current-view))
  (should (eq (keymap-lookup mailx-command-map "r") #'mailx-generate-refile-rule))
  (should (eq (keymap-lookup mailx-command-map "u") #'mailx-sync-and-classify-async))
  (should (eq (keymap-lookup mailx-command-map "m") #'mu4e))
  (should (eq (keymap-lookup mailx-command-map "d") #'mu4e-search-maildir))
  (should (eq (keymap-lookup mailx-command-map "b") #'mu4e-search-bookmark))
  (should (eq (keymap-lookup mailx-command-map "c") #'mu4e-compose-new)))

(ert-deftest mailx-keys/compose-mode-map-bindings ()
  (should (eq (keymap-lookup mailx-compose-mode-map "M-q") #'ignore))
  (should-not (keymap-lookup mailx-compose-mode-map "R"))
  (with-temp-buffer
    (message-mode)
    (mailx-compose-mode 1)
    (should (eq (key-binding "R") #'self-insert-command)))
  (should (eq (keymap-lookup mailx-compose-mode-map "<remap> <mu4e-context-switch>")
              #'mu4e-compose-context-switch)))

(ert-deftest mailx-keys/headers-mode-map-bindings ()
  (should (eq (keymap-lookup mailx-headers-mode-map "C-r") #'mailx-compose-reply))
  (should (eq (keymap-lookup mailx-headers-mode-map "C-c b") #'mailx-bulk-stage-current-view))
  (should (eq (keymap-lookup mailx-headers-mode-map "c") #'mailx-capture-task))
  (should (eq (keymap-lookup mailx-headers-mode-map "o") #'mu4e-headers-mark-for-unread))
  (should (eq (keymap-lookup mailx-headers-mode-map "u") #'mu4e-headers-mark-for-unread))
  (should (eq (keymap-lookup mailx-headers-mode-map ";") #'mu4e-mark-resolve-deferred-marks)))

(ert-deftest mailx-keys/modes-toggle-their-keymaps ()
  (should (assq 'mailx-compose-mode minor-mode-map-alist))
  (should (assq 'mailx-headers-mode minor-mode-map-alist))
  (with-temp-buffer
    (mailx-compose-mode 1)
    (should mailx-compose-mode)
    (mailx-compose-mode -1)
    (should-not mailx-compose-mode))
  (with-temp-buffer
    (mailx-headers-mode 1)
    (should mailx-headers-mode)
    (mailx-headers-mode -1)
    (should-not mailx-headers-mode)))

(ert-deftest mailx-keys/enable-and-disable-manage-hooks ()
  (unwind-protect
      (let (mu4e-headers-mode-hook mu4e-compose-mode-hook message-mode-hook)
        (mailx-keys--enable)
        (should (memq #'mailx-headers-mode mu4e-headers-mode-hook))
        (should (memq #'mailx-compose-mode mu4e-compose-mode-hook))
        (should (memq #'mailx-compose-mode message-mode-hook))
        (mailx-keys--disable)
        (should-not (memq #'mailx-headers-mode mu4e-headers-mode-hook))
        (should-not (memq #'mailx-compose-mode mu4e-compose-mode-hook))
        (should-not (memq #'mailx-compose-mode message-mode-hook)))))

(ert-deftest mailx-keys/extended-command-filters-both-mail-prefixes ()
  (should (mailx--mail-command-p 'mu4e-search nil))
  (should (mailx--mail-command-p 'mailx-discover-rules nil))
  (should-not (mailx--mail-command-p 'mu4extra-command nil))
  (should-not (mailx--mail-command-p 'mailxyz-command nil))
  (should-not (mailx--mail-command-p 'find-file nil)))

(ert-deftest mailx-keys/extended-command-preserves-prefix-and-reader ()
  (let ((read-extended-command-predicate nil)
        received-prefix received-predicate)
    (cl-letf (((symbol-function 'execute-extended-command)
               (lambda (prefix &rest _)
                 (setq received-prefix prefix)
                 (setq received-predicate read-extended-command-predicate))))
      (mailx-execute-extended-command '(4)))
    (should (equal received-prefix '(4)))
    (should (eq received-predicate #'mailx--mail-command-p))
    (should-not read-extended-command-predicate)))

(provide 'test-mailx-keys)
;;; test-mailx-keys.el ends here
