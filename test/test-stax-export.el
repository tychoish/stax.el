;;; test-stax-export.el --- Org export and capture tests for stax -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(add-to-list 'load-path (file-name-directory (or load-file-name buffer-file-name)))
(require 'test-helper)

(ert-deftest stax-export/hierarchy-escaping-and-redaction ()
  "Verify nested stacks, escaping, empty stacks, and mixed target redaction."
  (stax-test-with-env
    (let* ((file (expand-file-name "code[1].el" stax-test-dir))
           (_ (with-temp-file file (insert "line 1\nline 2\n")))
           (fbuf (find-file-noselect file))
           (child (stax-create-child-stack stax-test-tree "root" "Child Stack"))
           (empty-child (stax-create-child-stack stax-test-tree "root" "Empty Stack"))
           (ephem-buf (stax-test-make-buffer "*shell-secret*" ""))
           (e-file (with-current-buffer fbuf
                     (goto-line 2)
                     (stax-add-entry stax-test-tree "root" "code[1].el"
                                     :annotation "* not a heading\nsecond line"
                                     :target (stax-capture-target fbuf))))
           (e-ephem (stax-add-entry stax-test-tree (stax-stack-id child)
                                    "*shell-secret*"
                                    :target (list :buffer-name "*shell-secret*"
                                                  :directory "/tmp/secret-run/"
                                                  :ephemeral t)))
           (e-missing (stax-add-entry stax-test-tree (stax-stack-id child)
                                      "gone.org"
                                      :status 'unavailable)))
      (setf (stax-entry-status-context e-missing) "Missing file: /tmp/gone.org")
      (push fbuf stax-test-buffers)
      (push ephem-buf stax-test-buffers)
      (ignore e-file e-ephem empty-child)
      (let ((text (stax-format-org-tree stax-test-tree "root" 1)))
        ;; Hierarchy & empty stack preserved.
        (should (string-match-p "^\\* Root" text))
        (should (string-match-p "^\\*\\* Child Stack" text))
        (should (string-match-p "^\\*\\* Empty Stack\n:PROPERTIES:\n.*\n:END:\n- (empty stack)" text))
        ;; Escaped brackets & leading stars in annotations.
        (should (string-match-p "code{1}.el" text))
        (should (string-match-p ",\\* not a heading" text))
        ;; Ephemeral session-local path redacted by default; unavailable marked.
        (should (string-match-p "\\[session-local\\]" text))
        (should-not (string-match-p "/tmp/secret-run/" text))
        (should (string-match-p "\\[unavailable:" text))
        ;; Source tree remains intact (no entries or children detached).
        (should (stax-get-stack stax-test-tree (stax-stack-id child)))
        (should (stax-get-entry stax-test-tree (stax-entry-id e-file)))))))

(ert-deftest stax-export/capture-finalize-and-cancel ()
  "Verify real `org-capture' draft finalization and cancellation."
  (stax-test-with-env
    (let ((capture-file (expand-file-name "captured.org" stax-test-dir)))
      (with-temp-file capture-file
        (insert "#+title: Captured\n\n"))
      (stax-add-entry stax-test-tree "root" "notes.org"
                      :annotation "100% ready")
      ;; Cancel leaves capture target untouched.
      (save-window-excursion
        (stax-export-capture stax-test-tree "root"
                             :target (list 'file capture-file))
        (org-capture-kill))
      (should-not (string-match-p "notes.org"
                                  (with-temp-buffer
                                    (insert-file-contents capture-file)
                                    (buffer-string))))
      ;; Finalize writes the Org subtree into capture target.
      (save-window-excursion
        (stax-export-capture stax-test-tree "root"
                             :target (list 'file capture-file))
        (org-capture-finalize))
      (let ((written (with-temp-buffer
                       (insert-file-contents capture-file)
                       (buffer-string))))
        (should (string-match-p "\\* Root" written))
        (should (string-match-p "100% ready" written))))))

(ert-deftest stax-export/include-sensitive-and-bookmark-entries ()
  "Verify `:include-sensitive' and bookmark-only target formatting."
  (stax-test-with-env
    (let* ((child (stax-create-child-stack stax-test-tree "root" "Mix"))
           (e-ephem (stax-add-entry stax-test-tree (stax-stack-id child) "*proc*"
                                    :target (list :buffer-name "*proc*"
                                                  :directory "/tmp/work/"
                                                  :ephemeral t)))
           (e-bm (stax-add-entry stax-test-tree (stax-stack-id child) "bm-item"
                                 :target (list :buffer-name "bm-item"
                                               :bookmark '("my-bm" (handler . ignore))))))
      (ignore e-ephem e-bm)
      (let ((redacted (stax-format-org-tree stax-test-tree "root" 1 nil))
            (unredacted (stax-format-org-tree stax-test-tree "root" 1 t)))
        (should-not (string-match-p "/tmp/work/" redacted))
        (should (string-match-p "/tmp/work/" unredacted))
        (should (string-match-p "\\[bookmark: my-bm\\]" redacted))))))

(ert-deftest stax-export/org-id-heading-and-mailx-links ()
  "Verify `id:', `file:...::*Heading', and `mailx:' link generation."
  (stax-test-with-env
    (stax-add-entry stax-test-tree "root" "spec"
                    :target (list :org-id "abc-123"
                                  :file "/home/user/spec.org"))
    (stax-add-entry stax-test-tree "root" "notes"
                    :target (list :file "/home/user/notes.org"
                                  :org-heading "Design"
                                  :line 42))
    (stax-add-entry stax-test-tree "root" "thread"
                    :target (list :mailx-context "work"
                                  :mailx-msgid "m1@example"))
    (let ((text (stax-format-org-tree stax-test-tree "root" 1)))
      (should (string-match-p "\\[\\[id:abc-123\\]\\[spec\\]\\]" text))
      (should (string-match-p "notes.org::\\*Design" text))
      (should (string-match-p "\\[\\[mailx:work:msgid:m1%40example\\]\\[thread\\]\\]"
                              text)))))

(provide 'test-stax-export)
;;; test-stax-export.el ends here
