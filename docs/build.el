;;; build.el --- Generate mailx documentation -*- lexical-binding: t; -*-

;;; Commentary:
;; Export the manual's chapters as standalone GitHub guides.

;;; Code:

(require 'ox-org)
(require 'ox-texinfo)
(require 'seq)

(defconst mailx-docs-directory
  (file-name-directory (or load-file-name buffer-file-name))
  "Directory containing the manual and its generated guides.")

(defconst mailx-docs-guides
  '(("Concepts" . "concepts.org")
    ("Classification" . "classification.org")
    ("Review Buffer" . "review.org")
    ("Attention Views and Tiers" . "attention.org")
    ("Bulk Triage" . "bulk.org")
    ("Setup" . "setup.org"))
  "Manual chapters and their generated guide filenames.")

(defun mailx-docs--guide-link (link backend _info)
  "Point internal LINK references at the manual when exporting to BACKEND."
  (when (eq backend 'org)
    (org-element-map link 'link
      (lambda (element)
        (when (equal (org-element-property :type element) "custom-id")
          (org-element-put-property element :raw-link
                                    (concat "file:mailx.org::#"
                                            (org-element-property :path element)))
          (org-element-put-property element :search-option
                                    (concat "#" (org-element-property :path element)))
          (org-element-put-property element :path "mailx.org")
          (org-element-put-property element :type "file")))))
  link)

(defun mailx-docs-build-guides ()
  "Regenerate standalone Org guides from the manual's chapters."
  (let ((org-export-time-stamp-file nil)
        (org-export-use-babel nil)
        (org-export-filter-parse-tree-functions '(mailx-docs--guide-link)))
    (with-temp-buffer
      (insert-file-contents (expand-file-name "mailx.org" mailx-docs-directory))
      (setq default-directory mailx-docs-directory)
      (org-mode)
      (seq-do
       (lambda (guide)
         (goto-char (or (org-find-exact-headline-in-buffer (car guide))
                        (error "Missing manual chapter: %s" (car guide))))
         (let ((text (org-export-as 'org t nil nil
                                    '(:with-toc nil :with-author nil :with-date nil))))
           (with-temp-file (expand-file-name (cdr guide) mailx-docs-directory)
             (insert "#+COMMENT: Generated from mailx.org by mailx-docs-build-guides.\n")
             (insert text)
             (insert "\nRead the [[file:mailx.org][complete manual]] or browse the "
                     "[[file:README.org][documentation index]].\n"))))
       mailx-docs-guides))))

(defun mailx-docs-build-info ()
  "Export the manual to Texinfo and compile it to Info under dist/."
  (let ((org-export-use-babel nil)
        (default-directory (expand-file-name "../dist/" mailx-docs-directory)))
    (make-directory default-directory t)
    (with-temp-buffer
      (insert-file-contents (expand-file-name "mailx.org" mailx-docs-directory))
      (org-mode)
      (org-texinfo-compile
       (org-export-to-file 'texinfo (expand-file-name "mailx.texi"))))))

(provide 'mailx-docs-build)
;;; build.el ends here
