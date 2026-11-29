;;; test-mailx-manual.el --- Tests for the mailx Info manual -*- lexical-binding: t; -*-

;;; Commentary:
;; The manual is written in Org and exported to Info, so check that it
;; exports to Texinfo, that makeinfo accepts the result, and that the nodes
;; the transient menus point at exist.

;;; Code:

(require 'ert)
(require 'ox-texinfo)
(require 'mailx)
(require 'mailx-review)

(defconst test-mailx-manual--file
  (expand-file-name "../docs/mailx.org"
                    (file-name-directory (or load-file-name buffer-file-name)))
  "The Org source of the mailx manual.")

(load (expand-file-name "build.el" (file-name-directory test-mailx-manual--file))
      nil t)

(ert-deftest mailx-manual-guides-match-the-source ()
  (let ((directory (make-temp-file "mailx-guides-" t))
        (source-directory (file-name-directory test-mailx-manual--file)))
    (unwind-protect
        (progn
          (copy-file test-mailx-manual--file
                     (expand-file-name "mailx.org" directory))
          (let ((mailx-docs-directory directory))
            (mailx-docs-build-guides))
          (seq-do
           (lambda (guide)
             (should
              (equal
               (with-temp-buffer
                 (insert-file-contents (expand-file-name (cdr guide) directory))
                 (buffer-string))
               (with-temp-buffer
                 (insert-file-contents
                  (expand-file-name (cdr guide) source-directory))
                 (buffer-string)))))
           mailx-docs-guides))
      (delete-directory directory t))))

(defun test-mailx-manual--texinfo ()
  "Return the Texinfo export of the manual as a string."
  (with-temp-buffer
    (insert-file-contents test-mailx-manual--file)
    (setq default-directory (file-name-directory test-mailx-manual--file))
    (org-mode)
    (org-export-as 'texinfo)))

(defun test-mailx-manual--info-nodes (prefix)
  "Return the node names that transient PREFIX points at in the manual."
  (let ((manual (get prefix 'transient--prefix)))
    (when (and manual (slot-boundp manual 'info-manual))
      (when (string-match "\\`(mailx)\\(.+\\)\\'" (oref manual info-manual))
        (list (match-string 1 (oref manual info-manual)))))))

(ert-deftest mailx-manual-exports-to-texinfo-with-an-info-entry ()
  (let ((texi (test-mailx-manual--texinfo)))
    (should (string-match-p "@setfilename mailx\\.info" texi))
    (should (string-match-p "@dircategory Emacs" texi))
    (should (string-match-p "^@direntry" texi))
    (should (string-match-p "^@node Attention Tiers$" texi))))

(ert-deftest mailx-manual-defines-the-tiers ()
  (let ((texi (test-mailx-manual--texinfo)))
    (seq-do (lambda (tier)
              (should (string-match-p (regexp-quote (symbol-name tier)) texi)))
            mailx-attention-tiers)))

(ert-deftest mailx-manual-has-the-nodes-the-menus-point-at ()
  (let ((texi (test-mailx-manual--texinfo)))
    (seq-do (lambda (prefix)
              (let ((nodes (test-mailx-manual--info-nodes prefix)))
                (should nodes)
                (seq-do (lambda (node)
                          (should (string-match-p
                                   (format "^@node %s$" (regexp-quote node)) texi)))
                        nodes)))
            '(mailx-review-menu mailx-headers-menu mailx-view-menu))))

(ert-deftest mailx-manual-builds-with-makeinfo ()
  (skip-unless (executable-find "makeinfo"))
  (let* ((dir (make-temp-file "mailx-manual-" t))
         (mailx-docs-directory (expand-file-name "docs/" dir))
         (info (expand-file-name "dist/mailx.info" dir)))
    (unwind-protect
        (progn
          (make-directory mailx-docs-directory t)
          (copy-file test-mailx-manual--file
                     (expand-file-name "mailx.org" mailx-docs-directory))
          (should (equal (mailx-docs-build-info) info))
          (should (file-exists-p info)))
      (delete-directory dir t))))

(provide 'test-mailx-manual)
;;; test-mailx-manual.el ends here
