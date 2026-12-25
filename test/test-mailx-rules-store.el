;;; test-mailx-rules-store.el --- Tests for rule store errors, export and regex checks -*- lexical-binding: t; -*-

;;; Commentary:
;; Load-error reporting, export robustness and regex heuristics.  Every test
;; uses a make-temp-file root, never a real mail tree.

;;; Code:
(require 'ert)
(require 'cl-lib)
(require 'mailx)
(require 'mailx-rules)

(defun mailx-test--with-rules-text (text fn)
  "Write TEXT as the rules file of a temp root and call FN with the root."
  (let ((root (make-temp-file "mailx-test" t)))
    (unwind-protect
        (progn
          (make-directory (expand-file-name "tools" root) t)
          (with-temp-file (mailx-rules-file root) (insert text))
          (funcall fn root))
      (delete-directory root t))))

(defun mailx-test--load-error-message (text)
  "Return the error message from loading rules TEXT, or nil."
  (mailx-test--with-rules-text
   text
   (lambda (root)
     (condition-case err
         (progn (mailx-rules-load root t) nil)
       (error (error-message-string err))))))

(ert-deftest mailx-rules-load-error-bad-regex ()
  (let ((msg (mailx-test--load-error-message
              "((:id bad-one :match (:subject \"[\") :folder \"/a\"))")))
    (should msg)
    (should (string-match-p "mailx-rules\\.eld" msg))
    (should (string-match-p "bad-one" msg))
    (should (string-match-p "index 0" msg))))

(ert-deftest mailx-rules-load-error-unknown-key ()
  (let ((msg (mailx-test--load-error-message
              "((:id ok :match (:subject \"x\") :folder \"/a\")
                (:id k2 :match (:subject \"y\") :priority 3))")))
    (should msg)
    (should (string-match-p "mailx-rules\\.eld" msg))
    (should (string-match-p "k2" msg))
    (should (string-match-p "index 1" msg))))

(ert-deftest mailx-rules-load-error-syntax ()
  (let ((msg (mailx-test--load-error-message "((:id a :match (:subject \"x\")")))
    (should msg)
    (should (string-match-p "mailx-rules\\.eld" msg))))

(ert-deftest mailx-rules-load-error-folder-no-slash ()
  (let ((msg (mailx-test--load-error-message
              "((:id nf :match (:subject \"x\") :folder \"archive\"))")))
    (should msg)
    (should (string-match-p "mailx-rules\\.eld" msg))
    (should (string-match-p "nf" msg))
    (should-not (string-match-p "#s(mailx-rule" msg))))

(ert-deftest mailx-rules-load-error-duplicate-ids ()
  (let ((msg (mailx-test--load-error-message
              "((:id dup :match (:subject \"x\") :folder \"/a\")
                (:id other :match (:subject \"z\") :folder \"/a\")
                (:id dup :match (:subject \"y\") :folder \"/b\"))")))
    (should msg)
    (should (string-match-p "mailx-rules\\.eld" msg))
    (should (string-match-p "dup" msg))
    (should (string-match-p "0" msg))
    (should (string-match-p "2" msg))))

(ert-deftest mailx-rules-load-error-trailing-data ()
  (let ((msg (mailx-test--load-error-message
              "((:id a :match (:subject \"x\") :folder \"/a\")) garbage")))
    (should msg)
    (should (string-match-p "mailx-rules\\.eld" msg))))

(ert-deftest mailx-rules-load-valid-with-trailing-whitespace-and-cache ()
  (let ((rule (make-mailx-rule :id 'sample :match '(:subject "Hello") :folder "/archive")))
    (mailx-test--with-rules-text
     "((:id sample :match (:subject \"Hello\") :folder \"/archive\" :source manual))\n\n  "
     (lambda (root)
       (should (equal (list rule) (mailx-rules-load root t)))
       (should (equal (list rule) (mailx-rules-load root)))))))

(defun mailx-test--file-string (file)
  "Return contents of FILE."
  (with-temp-buffer (insert-file-contents file) (buffer-string)))

(ert-deftest mailx-rules-export-all-skips-inexpressible-rules ()
  (let ((root (make-temp-file "mailx-test" t)))
    (unwind-protect
        (progn
          (mailx-rules-save
           root (list (make-mailx-rule :id 'plain :match '(:from "a@example") :folder "/x")
                      (make-mailx-rule :id 'either :match '(:or (:from "b@example")
                                                                (:from "c@example"))
                                       :folder "/y")))
          (let ((res (mailx-rules-export-all root)))
            (should (equal 2 (plist-get res :count)))
            (should (assq 'either (plist-get res :skipped)))
            (should-not (assq 'plain (plist-get res :skipped)))
            (should (string-match-p "a@example" (mailx-test--file-string (plist-get res :procmail))))
            (should (string-match-p "a@example" (mailx-test--file-string (plist-get res :fdm))))))
      (delete-directory root t))))

(ert-deftest mailx-rules-export-all-failed-conversion-leaves-file-untouched ()
  (let ((root (make-temp-file "mailx-test" t)))
    (unwind-protect
        (progn
          (mailx-rules-save
           root (list (make-mailx-rule :id 'plain :match '(:from "a@example") :folder "/x")))
          (let ((fdm (expand-file-name "tools/fdm.conf" root)))
            (with-temp-file fdm (insert "OLD"))
            (cl-letf (((symbol-function 'mailx--rule-to-fdm)
                       (lambda (&rest _) (error "boom"))))
              (let ((res (mailx-rules-export-all root)))
                (should (assq 'plain (plist-get res :skipped)))))
            (should (equal "OLD" (mailx-test--file-string fdm)))
            (should-not (directory-files (expand-file-name "tools" root) nil "\\.[0-9a-zA-Z]\\{6\\}\\'" ))))
      (delete-directory root t))))

(ert-deftest mailx-rules-export-all-no-rules-writes-nothing ()
  (let ((root (make-temp-file "mailx-test" t)))
    (unwind-protect
        (let ((res (mailx-rules-export-all root)))
          (should (equal 0 (plist-get res :count)))
          (should-not (file-exists-p (plist-get res :fdm))))
      (delete-directory root t))))

(ert-deftest mailx-rules-regexp-heuristic-flags-nested-quantifiers ()
  (seq-do (lambda (pat) (should (mailx-regexp-risky-p pat)))
          '("\\(a*\\)*b" "\\(a+\\)+" "\\(x\\(y*\\)\\)*" "\\(foo.*\\)+")))

(ert-deftest mailx-rules-regexp-heuristic-accepts-ordinary-patterns ()
  (seq-do (lambda (pat) (should-not (mailx-regexp-risky-p pat)))
          '("@example\\.com\\'" "^\\(receipt\\|invoice\\)" "foo.*bar"
            "\\(a\\|b\\)+" "[*+]+" "\\(a\\*\\)*" "\\(?:ab\\)+" "\\(foo.*bar\\)?")))

(ert-deftest mailx-rules-new-rule-check-rejects-risky-regexp ()
  (should-error (mailx-check-rule-regexps '(:and (:from "x") (:subject "\\(a*\\)*b")))
                :type 'user-error)
  (should-not (mailx-check-rule-regexps '(:or (:from "foo.*bar") (:tag "\\(a*\\)*")))))

(ert-deftest mailx-rules-load-only-warns-about-risky-regexp ()
  (let (warned)
    (cl-letf (((symbol-function 'logx--emit-event)
               (lambda (_level _category text _source _data) (push text warned))))
      (mailx-test--with-rules-text
       "((:id risky :match (:subject \"\\\\(a*\\\\)*b\") :folder \"/a\"))"
       (lambda (root)
         (should (= 1 (length (mailx-rules-load root t))))
         (should (string-match-p "risky" (car warned))))))))

(ert-deftest mailx-rules-find-file-opens-path-without-creating ()
  (let ((root (make-temp-file "mailx-test" t))
        opened)
    (unwind-protect
        (cl-letf (((symbol-function 'find-file)
                   (lambda (file &rest _) (setq opened file))))
          (mailx-rules-find-file root)
          (should (equal (mailx-rules-file root) opened))
          (should-not (file-exists-p (mailx-rules-file root)))
          (should-not (file-exists-p (expand-file-name "tools" root))))
      (delete-directory root t))))

(ert-deftest mailx-rules-explain-lists-winner-and-shadowed-rules ()
  (let ((root (make-temp-file "mailx-test" t)))
    (unwind-protect
        (progn
          (mailx-rules-save
           root (list (make-mailx-rule :id 'broad :match '(:from "example") :tier 'junk
                                       :folder "/trash")
                      (make-mailx-rule :id 'unrelated :match '(:subject "zzz") :tier 'read)
                      (make-mailx-rule :id 'boss :match '(:from "boss@example") :tier 'reply)))
          (let ((text (mailx-explain-rules-text root '(:from "boss@example.com" :subject "hi"))))
            (should (string-match-p "broad" text))
            (should (< (string-match "broad" text) (string-match "boss" text)))
            (should (string-match-p "Shadowed" text))
            (should-not (string-match-p "unrelated" text)))
          (should (string-match-p "No rule matches"
                                  (mailx-explain-rules-text root '(:from "nobody@elsewhere")))))
      (delete-directory root t))))

(ert-deftest mailx-rules-add-validates-and-preserves-persisted-rule-on-export-error ()
  (let ((root (make-temp-file "mailx-add-" t))
        (rule (make-mailx-rule :id 'new :match '(:from "a@example") :folder "/a")))
    (unwind-protect
        (progn
          (cl-letf (((symbol-function 'mailx-rules-export-all)
                     (lambda (actual-root)
                       (should (equal actual-root root))
                       (should (equal '(new) (seq-map #'mailx-rule-id (mailx-rules-load root t))))
                       (error "export unavailable"))))
            (should (equal (mailx-rules-add root rule t)
                           '(:id new :total-rules 1 :export-error "export unavailable"))))
          (should-error (mailx-rules-add root rule t))
          (should-error (mailx-rules-add root (make-mailx-rule :id 'bad :match '(:from "\\(a+\\)+$"))))
          (should (equal '(new) (seq-map #'mailx-rule-id (mailx-rules-load root t)))))
      (delete-directory root t))))

(ert-deftest mailx-rules-add-reports-skipped-exports ()
  (let ((root (make-temp-file "mailx-add-" t)))
    (unwind-protect
        (let ((result (mailx-rules-add
                       root (make-mailx-rule :id 'either :folder "/a"
                                            :match '(:or (:from "a") (:from "b"))) t)))
          (should (plist-get result :skipped))
          (should (= 1 (plist-get result :total-rules))))
      (delete-directory root t))))



(ert-deftest mailx-rules-export-all-is-an-interactive-command ()
  (let ((root (make-temp-file "mailx-export-command-" t)) result)
    (unwind-protect
        (cl-letf (((symbol-function 'mailx-current-maildir) (lambda () root)))
          (setq result (call-interactively #'mailx-rules-export-all))
          (should (equal (plist-get result :fdm) (expand-file-name "tools/fdm.conf" root)))
          (should (= (plist-get result :count) 0)))
      (delete-directory root t))))

(provide 'test-mailx-rules-store)
;;; test-mailx-rules-store.el ends here
