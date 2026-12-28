;;; test-stax.el --- Integration and load-purity tests for stax -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(add-to-list 'load-path (file-name-directory (or load-file-name buffer-file-name)))
(require 'test-helper)

(ert-deftest stax/load-time-purity ()
  "Verify requiring `stax' leaves global hooks and timers untouched."
  (should-not stax-mode)
  (should-not stax--reminders-active)
  (should-not stax--adapters-active)
  (should-not stax--reminder-timer)
  (should-not (memq #'stax--on-window-selection-change
                    window-selection-change-functions))
  (should-not (memq #'stax--on-compilation-finish
                    compilation-finish-functions)))

(ert-deftest stax/end-to-end-workflow ()
  "Exercise add, annotate, navigate, attention, completion, restart, export."
  (stax-test-with-env
    (let* ((file (expand-file-name "notes.org" stax-test-dir))
           (_ (with-temp-file file (insert "* Heading\nBody line\n")))
           (buf (find-file-noselect file))
           (capture-file (expand-file-name "inbox.org" stax-test-dir)))
      (push buf stax-test-buffers)
      (with-temp-file capture-file
        (insert ""))
      (stax-mode 1)
      (let* ((child (stax-create-stack "Feature"))
             (entry (with-current-buffer buf
                      (goto-char 12)
                      (stax-add-current "finish section" (stax-stack-id child)))))
        (stax-configure-entry-reminder
         stax-test-tree (stax-entry-id entry) :completed 60)
        ;; Record completion event, advance clock, trigger reminder.
        (stax-record-completion
         stax-test-tree (stax-entry-id entry) 'compilation "build-1" 'finished
         1700000100.0 "finished")
        (setq stax-test-now 1700000200.0)
        (should (= 1 (length (stax-evaluate-reminders stax-test-tree))))
        ;; Persist and simulate restart into a fresh tree.
        (stax-save-tree stax-test-tree stax-state-file)
        (kill-buffer buf)
        (stax-mode -1)
        (let* ((reloaded (stax-load-tree stax-state-file))
               (visited (save-window-excursion
                          (stax-restore-entry reloaded (stax-entry-id entry)))))
          (push visited stax-test-buffers)
          (should (buffer-live-p visited))
          (with-current-buffer visited
            (should (= (point) 12)))
          (save-window-excursion
            (stax-export-capture reloaded "root"
                                 :target (list 'file capture-file))
            (org-capture-finalize))
          (should (string-match-p "finish section"
                                  (with-temp-buffer
                                    (insert-file-contents capture-file)
                                    (buffer-string)))))))))

(ert-deftest stax/public-command-entrypoints ()
  "Verify interactive entrypoints `stax-pick', `stax-annotate', `stax-remove', `stax-export'."
  (stax-test-with-env
    (let* ((buf (stax-test-make-buffer "entry.el" "content"))
           (capture-file (expand-file-name "cap.org" stax-test-dir)))
      (push buf stax-test-buffers)
      (with-temp-file capture-file (insert ""))
      (with-current-buffer buf
        (stax-add-current "initial"))
      (let ((child (stax-create-stack "Sub")))
        (cl-letf (((symbol-function 'completing-read)
                   (lambda (&rest _args) "Root")))
          (stax-select-stack)
          (should (equal stax-current-stack-id "root")))
        (ignore child))
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (&rest _args) "entry.el"))
                ((symbol-function 'read-string)
                 (lambda (&rest _args) "edited note")))
        (save-window-excursion
          (stax-pick)
          (stax-annotate))
        (let ((entries (stax-stack-entries stax-test-tree "root")))
          (should (= 1 (length entries)))
          (should (equal (stax-entry-annotation (car entries)) "edited note")))
        (let ((stax-export-target-spec (list 'file capture-file)))
          (save-window-excursion
            (stax-export)
            (org-capture-finalize)))
        (should (string-match-p "edited note"
                                (with-temp-buffer
                                  (insert-file-contents capture-file)
                                  (buffer-string))))
        (save-window-excursion
          (let ((stax-dashboard-use-side-window nil))
            (stax-dashboard)))
        (stax-remove)
        (should (null (stax-stack-entries stax-test-tree "root")))))))

(ert-deftest stax/interactive-commands-and-keymap ()
  "Verify interactive `call-interactively' paths and `stax-command-map'."
  (stax-test-with-env
    (let ((buf (stax-test-make-buffer "cmd.el" "hello")))
      (push buf stax-test-buffers)
      (cl-letf (((symbol-function 'read-string)
                 (lambda (&rest _args) "Child"))
                ((symbol-function 'completing-read)
                 (lambda (&rest _args) "cmd.el"))
                ((symbol-function 'read-number)
                 (lambda (&rest _args) 5)))
        (with-current-buffer buf
          (call-interactively #'stax-add-current))
        (call-interactively #'stax-create-stack)
        (should-not (equal stax-current-stack-id "root"))
        (stax-set-current-stack "root" stax-test-tree)
        (save-window-excursion
          (call-interactively #'stax-pick-anywhere)
          (stax-snooze nil 5)
          (stax-configure-reminder))
        (let ((entry (car (stax-stack-entries stax-test-tree "root"))))
          (should (plist-get (stax-entry-reminder entry) :snoozed-until)))
        (should (eq (keymap-lookup stax-command-map "a") #'stax-add-current))
        (should (eq (keymap-lookup stax-command-map "?") #'stax-dispatch))
        (should (eq (symbol-function 'stax-export) #'stax-export-capture))))))

(ert-deftest stax/toggle-dashboard-next-prev-complete-and-drop ()
  "Verify `stax-toggle-dashboard', `stax-next', `stax-prev', complete, and drop."
  (stax-test-with-env
    (let ((b1 (stax-test-make-buffer "one.el" "1"))
          (b2 (stax-test-make-buffer "two.el" "2"))
          (b3 (stax-test-make-buffer "three.el" "3"))
          (stax-current-entry-id nil))
      (push b1 stax-test-buffers)
      (push b2 stax-test-buffers)
      (push b3 stax-test-buffers)
      (with-current-buffer b1 (stax-add-current "first"))
      (with-current-buffer b2 (stax-add-current "second"))
      (with-current-buffer b3 (stax-add-current "third"))
      (save-window-excursion
        (delete-other-windows)
        (switch-to-buffer b1)
        ;; Toggle dashboard on then off.
        (should (window-live-p (stax-toggle-dashboard)))
        (should (get-buffer-window stax-dashboard-buffer-name t))
        (should-not (stax-toggle-dashboard))
        (should-not (get-buffer-window stax-dashboard-buffer-name t))
        ;; Next and prev skip current entry and wrap around.
        (let ((entries (stax-stack-entries stax-test-tree "root")))
          (setq stax-current-entry-id (stax-entry-id (car entries)))
          (should (eq (stax-next) b2))
          (should (equal stax-current-entry-id (stax-entry-id (nth 1 entries))))
          (should (eq (stax-next) b3))
          (should (eq (stax-next) b1))
          (should (eq (stax-prev) b3))
          ;; Complete current marks it done and clears pointer.
          (let ((completed (stax-complete-current)))
            (should (eq (stax-entry-status completed) 'done))
            (should-not stax-current-entry-id))
          (should (= 2 (length (stax-stack-entries stax-test-tree "root"))))
          ;; Drop current removes it from the stack.
          (setq stax-current-entry-id (stax-entry-id (nth 0 entries)))
          (should (equal (stax-drop-current) (stax-entry-id (nth 0 entries))))
          (should-not stax-current-entry-id)
          (should (= 1 (length (stax-stack-entries stax-test-tree "root")))))))))

(provide 'test-stax)
;;; test-stax.el ends here
