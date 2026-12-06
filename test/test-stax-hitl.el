;;; test-stax-hitl.el --- HITL domain and plan export tests -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(add-to-list 'load-path (file-name-directory (or load-file-name buffer-file-name)))
(require 'test-helper)
(require 'stax-hitl)

(ert-deftest stax-hitl/export-and-execute-per-entry-actions ()
  "Verify attaching actions, exporting HITL plan, and executing steps."
  (stax-test-with-env
    (let* ((hitl-plan-directory (expand-file-name "plans/" stax-test-dir))
           (buf (stax-test-make-buffer "todo.el" "code"))
           (e1 (stax-add-entry stax-test-tree "root" "todo.el"
                               :target (stax-capture-target buf)))
           (e2 (stax-add-entry stax-test-tree "root" "keep-only"
                               :target (list :buffer-name "keep-only" :ephemeral t))))
      (push buf stax-test-buffers)
      (stax-add-entry-action stax-test-tree (stax-entry-id e1) 'annotate "reviewed")
      (stax-add-entry-action stax-test-tree (stax-entry-id e2) 'mark-done)
      (let ((plan (stax-export-hitl-plan stax-test-tree "root"
                                         :directory hitl-plan-directory)))
        (should (hitl-plan-p plan))
        (should (eq (hitl-plan-domain plan) 'stax))
        ;; 2 targets x 2 distinct ops = 4 steps; non-matching ops skipped.
        (should (= 4 (length (hitl-plan-steps plan))))
        (should (= 2 (seq-count (lambda (s) (eq (hitl-plan-step-status s) 'pending))
                                (hitl-plan-steps plan))))
        (should (= 2 (seq-count (lambda (s) (eq (hitl-plan-step-status s) 'skipped))
                                (hitl-plan-steps plan))))
        (hitl-plan-execute plan)
        (should (eq (hitl-plan-status plan) 'complete))
        (should (equal (stax-entry-annotation e1) "reviewed"))
        (should (eq (stax-entry-status e2) 'done))))))

(ert-deftest stax-hitl/include-children-and-missing-entry ()
  "Verify descendant collection and missing-entry handling in HITL plans."
  (stax-test-with-env
    (let* ((hitl-plan-directory (expand-file-name "plans/" stax-test-dir))
           (child (stax-create-child-stack stax-test-tree "root" "Sub"))
           (e1 (stax-add-entry stax-test-tree (stax-stack-id child) "sub-item")))
      (should-error (stax-export-hitl-plan stax-test-tree "root"
                                           :directory hitl-plan-directory)
                    :type 'user-error)
      (let ((plan (stax-export-hitl-plan stax-test-tree "root"
                                         :include-children t
                                         :ops '((set-status "finished"))
                                         :execution 'steps
                                         :directory hitl-plan-directory)))
        (should (= 1 (length (hitl-plan-steps plan))))
        ;; Remove entry before executing: step marks missing instead of crashing.
        (stax-remove-entry stax-test-tree (stax-entry-id e1))
        (hitl-plan-execute plan)
        (should (eq (hitl-plan-step-status (car (hitl-plan-steps plan)))
                    'missing))))))

(ert-deftest stax-hitl/format-visit-compile-and-remove-op ()
  "Verify HITL formatting, visiting, compile op, and remove-entry op."
  (stax-test-with-env
    (let* ((hitl-plan-directory (expand-file-name "plans/" stax-test-dir))
           (buf (stax-test-make-buffer "run.el" "x"))
           (e1 (stax-add-entry stax-test-tree "root" "run.el"
                               :target (list :buffer-name "run.el"
                                             :directory stax-test-dir)))
           (compiled-cmd nil))
      (push buf stax-test-buffers)
      (should (equal (stax-hitl--format-target '(:stack-title "Root" :label "run.el"))
                     '("Root" . "run.el")))
      (save-window-excursion
        (should (eq (stax-hitl--visit-target
                     (list :entry-id (stax-entry-id e1)))
                    buf)))
      (cl-letf (((symbol-function 'compile)
                 (lambda (cmd) (setq compiled-cmd cmd))))
        (let ((plan (stax-export-hitl-plan
                     stax-test-tree "root"
                     :ops '((compile "echo ok") (remove-entry))
                     :directory hitl-plan-directory)))
          (hitl-plan-execute plan)
          (should (equal compiled-cmd "echo ok"))
          (should-not (stax-get-entry stax-test-tree (stax-entry-id e1))))))))

(provide 'test-stax-hitl)
;;; test-stax-hitl.el ends here
