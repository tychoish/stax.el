;;; test-stax-store.el --- Persistence and place restoration tests -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(add-to-list 'load-path (file-name-directory (or load-file-name buffer-file-name)))
(require 'test-helper)

(ert-deftest stax-store/roundtrip-and-point-restore ()
  "Test atomic save, reload, lazy file reopen, and point restoration."
  (stax-test-with-env
    (let* ((file (expand-file-name "target.txt" stax-test-dir)))
      (with-temp-file file
        (insert "line one\nline two\nline three\n"))
      (let* ((buf (find-file-noselect file))
             (entry (with-current-buffer buf
                      (goto-char 14)
                      (stax-add-entry stax-test-tree "root" "target.txt"
                                      :annotation "check line two"
                                      :target (stax-capture-target buf)))))
        (push buf stax-test-buffers)
        (stax-save-tree stax-test-tree stax-state-file)
        (kill-buffer buf)
        (let* ((reloaded (stax-load-tree stax-state-file))
               (restored-buf (save-window-excursion
                               (stax-restore-entry reloaded (stax-entry-id entry)))))
          (should (buffer-live-p restored-buf))
          (push restored-buf stax-test-buffers)
          (with-current-buffer restored-buf
            (should (= (point) 14)))
          (should (equal (stax-entry-annotation
                          (stax-get-entry reloaded (stax-entry-id entry)))
                         "check line two")))))))

(ert-deftest stax-store/missing-file-and-ephemeral-preserve-entry ()
  "Deleted files and killed process buffers stay visible as unavailable."
  (stax-test-with-env
    (let ((missing-file (expand-file-name "gone.txt" stax-test-dir)))
      (with-temp-file missing-file
        (insert "temporary\n"))
      (let* ((fbuf (find-file-noselect missing-file))
             (fentry (with-current-buffer fbuf
                       (stax-add-entry stax-test-tree "root" "gone.txt"
                                       :annotation "important note"
                                       :target (stax-capture-target fbuf))))
             (ebuf (stax-test-make-buffer "*compilation-test*" "log"))
             (eentry (with-current-buffer ebuf
                       (stax-add-entry stax-test-tree "root" "*compilation-test*"
                                       :annotation "review failure"
                                       :target (stax-capture-target ebuf)))))
        (kill-buffer fbuf)
        (delete-file missing-file)
        (kill-buffer ebuf)
        (should-not (stax-restore-entry stax-test-tree (stax-entry-id fentry)))
        (should-not (stax-restore-entry stax-test-tree (stax-entry-id eentry)))
        (should (eq (stax-entry-status fentry) 'unavailable))
        (should (eq (stax-entry-status eentry) 'unavailable))
        (should (string-match-p "Missing file" (stax-entry-status-context fentry)))
        (should (equal (stax-entry-annotation fentry) "important note"))
        ;; Recreating the file allows recovery on retry.
        (with-temp-file missing-file
          (insert "recreated\n"))
        (let ((recovered (save-window-excursion
                           (stax-restore-entry stax-test-tree (stax-entry-id fentry)))))
          (should (buffer-live-p recovered))
          (push recovered stax-test-buffers)
          (should (eq (stax-entry-status fentry) 'active)))))))

(ert-deftest stax-store/renamed-buffer-and-location-update ()
  "Verify renamed file buffers resolve and leaving updates point."
  (stax-test-with-env
    (let ((file (expand-file-name "rename.txt" stax-test-dir)))
      (with-temp-file file
        (insert "abcdef\nghijkl\n"))
      (let* ((buf (find-file-noselect file))
             (entry (with-current-buffer buf
                      (goto-char 2)
                      (stax-add-entry stax-test-tree "root" "rename.txt"
                                      :target (stax-capture-target buf)))))
        (push buf stax-test-buffers)
        (with-current-buffer buf
          (rename-buffer "renamed-unique-buf" t)
          (goto-char 10)
          (stax-update-target-from-buffer entry buf))
        (should (equal (plist-get (stax-entry-target entry) :buffer-name)
                       "renamed-unique-buf"))
        (should (= (plist-get (stax-entry-target entry) :point) 10))
        ;; Even if buffer-name in target were stale, file path resolves it.
        (setf (stax-entry-target entry)
              (plist-put (stax-entry-target entry) :buffer-name "old-stale-name"))
        (let ((res (stax-resolve-target (stax-entry-target entry))))
          (should (plist-get res :ok))
          (should (eq (plist-get res :buffer) buf)))))))

(ert-deftest stax-store/rejects-unsupported-versions-and-malformed-data ()
  "Verify bad store versions and corrupt data fail without overwriting."
  (stax-test-with-env
    (stax-add-entry stax-test-tree "root" "keep-me")
    (stax-save-tree stax-test-tree stax-state-file)
    (let ((future-file (expand-file-name "future.eld" stax-test-dir))
          (bad-file (expand-file-name "bad.eld" stax-test-dir)))
      (with-temp-file future-file
        (prin1 '(:stax-store-version 99 :model-version 1 :tree (:root-id "root"))
               (current-buffer)))
      (should-error (stax-load-tree future-file))
      (should (file-exists-p future-file))
      (with-temp-file bad-file
        (insert "not valid (sexp"))
      (should-error (stax-load-tree bad-file))
      ;; Non-data payload cannot be serialized.
      (stax-add-entry stax-test-tree "root" "bad-target"
                      :target (list :buffer (current-buffer)))
      (should-error (stax-serialize-tree stax-test-tree))
      ;; Original file remains readable.
      (should (stax-load-tree stax-state-file)))))

(ert-deftest stax-store/write-failure-retains-dirty-and-good-file ()
  "Verify write errors retain dirty state and leave existing file intact."
  (stax-test-with-env
    (stax-add-entry stax-test-tree "root" "good")
    (stax-save-tree stax-test-tree stax-state-file)
    (let ((good-bytes (with-temp-buffer
                        (insert-file-contents stax-state-file)
                        (buffer-string)))
          ;; Point state file inside an existing regular file so mkdir/write fails.
          (bad-target (expand-file-name "blocked/state.eld" stax-state-file)))
      (stax-add-entry stax-test-tree "root" "unsaved")
      (setq stax--dirty t)
      (should-not (stax-flush-save bad-target))
      (should stax--dirty)
      (should stax--last-write-error)
      (should (equal (with-temp-buffer
                       (insert-file-contents stax-state-file)
                       (buffer-string))
                     good-bytes)))))

(ert-deftest stax-store/default-path-uses-sprite-when-available ()
  "Verify `stax-default-state-file' prefers `sprite-state-path' when defined."
  (let ((stax-state-file nil))
    (cl-letf (((symbol-function 'sprite-state-path)
               (lambda (sub) (expand-file-name sub "/tmp/sprite-host/"))))
      (should (equal (stax-default-state-file)
                     "/tmp/sprite-host/stax/state.eld")))))

(ert-deftest stax-store/dired-bookmark-restore ()
  "Verify dired buffers restore lazily via sanitized bookmark records."
  (stax-test-with-env
    (let* ((sub (expand-file-name "sub" stax-test-dir))
           (_ (make-directory sub t))
           (dbuf (dired-noselect sub))
           (entry (with-current-buffer dbuf
                    (stax-add-entry stax-test-tree "root" "sub/"
                                    :target (stax-capture-target dbuf)))))
      (should (plist-get (stax-entry-target entry) :bookmark))
      (stax-save-tree stax-test-tree stax-state-file)
      (kill-buffer dbuf)
      (let* ((reloaded (stax-load-tree stax-state-file))
             (restored (save-window-excursion
                         (stax-restore-entry reloaded (stax-entry-id entry)))))
        (should (buffer-live-p restored))
        (push restored stax-test-buffers)
        (with-current-buffer restored
          (should (derived-mode-p 'dired-mode)))))))

(ert-deftest stax-store/org-id-mailx-rebind-and-idle-timer ()
  "Verify org-id, mailx target capture/restore, rebind, and idle save."
  (stax-test-with-env
    (let* ((org-file (expand-file-name "org-id.org" stax-test-dir)))
      (with-temp-file org-file
        (insert "* Topic\n:PROPERTIES:\n:ID: test-org-id-1\n:END:\nBody\n"))
      (let* ((obuf (find-file-noselect org-file))
             (oentry (with-current-buffer obuf
                       (org-mode)
                       (goto-char (point-min))
                       (search-forward "Topic")
                       (cl-letf (((symbol-function 'org-id-get)
                                  (lambda (&rest _args) "test-org-id-1")))
                         (stax-add-entry stax-test-tree "root" "org-id.org"
                                         :target (stax-capture-target obuf)
                                         :actions '((review)))))))
        (push obuf stax-test-buffers)
        (should (equal (plist-get (stax-entry-target oentry) :org-id)
                       "test-org-id-1"))
        ;; Actions survive round-trip persistence.
        (stax-save-tree stax-test-tree stax-state-file)
        (let ((reloaded (stax-load-tree stax-state-file)))
          (should (equal (stax-entry-actions
                          (stax-get-entry reloaded (stax-entry-id oentry)))
                         '((review)))))
        ;; Org-id restore works via org-id-find marker.
        (kill-buffer obuf)
        (let* ((reopened (find-file-noselect org-file))
               (marker (with-current-buffer reopened
                         (goto-char 10)
                         (point-marker))))
          (push reopened stax-test-buffers)
          (cl-letf (((symbol-function 'org-id-find)
                     (lambda (_id &optional _markerp) marker)))
            (let ((res (stax-resolve-target
                        (list :org-id "test-org-id-1" :buffer-name "gone"))))
              (should (plist-get res :ok))
              (should (= (plist-get res :point) 10))))))
      ;; Mailx capture & restore with mocked mu4e/mailx functions.
      (let ((mbuf (stax-test-make-buffer "*mu4e-view*" "Message"))
            (ensured nil)
            (viewed nil))
        (push mbuf stax-test-buffers)
        (cl-letf (((symbol-function 'derived-mode-p)
                   (lambda (&rest modes) (memq 'mu4e-view-mode modes)))
                  ((symbol-function 'mu4e-message-at-point)
                   (lambda (&rest _args) '(:message-id "msg-1@example" :subject "Hello")))
                  ((symbol-function 'mu4e-context-current)
                   (lambda () 'work-ctx))
                  ((symbol-function 'mu4e-context-name)
                   (lambda (_c) "work"))
                  ((symbol-function 'mailx-ensure-context)
                   (lambda (ctx) (setq ensured ctx)))
                  ((symbol-function 'mu4e-view-message-with-message-id)
                   (lambda (id) (setq viewed id) (set-buffer mbuf))))
          (let ((target (with-current-buffer mbuf (stax-capture-target mbuf))))
            (should (equal (plist-get target :mailx-context) "work"))
            (should (equal (plist-get target :mailx-msgid) "msg-1@example"))
            (should-not (plist-get target :ephemeral))
            (let ((res (stax-resolve-target
                        (list :mailx-context "work"
                              :mailx-msgid "msg-1@example"
                              :buffer-name "dead-mail"))))
              (should (plist-get res :ok))
              (should (equal ensured "work"))
              (should (equal viewed "msg-1@example"))))))
      ;; Rebind entry updates target and clears unavailable status.
      (let* ((live (stax-test-make-buffer "rebound.txt" "new"))
             (e-dead (stax-add-entry stax-test-tree "root" "dead"
                                     :status 'unavailable)))
        (push live stax-test-buffers)
        (stax-rebind-entry stax-test-tree (stax-entry-id e-dead) live)
        (should (eq (stax-entry-status e-dead) 'active))
        (should (equal (stax-entry-label e-dead) "rebound.txt")))
      ;; Idle save scheduling + flush with stax-auto-persist t.
      (let ((stax-auto-persist t))
        (stax-request-save)
        (should stax--save-timer)
        (should (stax-flush-save stax-state-file))
        (should-not stax--dirty)))))

(provide 'test-stax-store)
;;; test-stax-store.el ends here
