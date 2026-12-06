;;; test-stax-adapters.el --- Completion adapter tests for stax -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(add-to-list 'load-path (file-name-directory (or load-file-name buffer-file-name)))
(require 'test-helper)

(ert-deftest stax-adapters/deduplication-reruns-and-removed-entries ()
  "Verify completion generation deduplication, reruns, and removal safety."
  (stax-test-with-env
    (let* ((events nil)
           (stax-completion-hook
            (list (lambda (entry source run-id status)
                    (push (list (stax-entry-id entry) source run-id status)
                          events))))
           (e1 (stax-add-entry stax-test-tree "root" "build")))
      (should (stax-record-completion
               stax-test-tree (stax-entry-id e1) 'compilation "run-1" 'finished
               1700000100.0 "finished"))
      ;; Duplicate report for same run-id and status is ignored.
      (should-not (stax-record-completion
                   stax-test-tree (stax-entry-id e1) 'compilation "run-1" 'finished
                   1700000105.0 "finished"))
      (should (= 1 (length events)))
      ;; New run generation updates state and records failure.
      (should (stax-record-completion
               stax-test-tree (stax-entry-id e1) 'compilation "run-2" 'failed
               1700000200.0 "exit 2"))
      (should (eq (stax-entry-status e1) 'failed))
      (should (= 2 (length events)))
      ;; Resetting run clears completion state back to active.
      (stax-reset-entry-run stax-test-tree (stax-entry-id e1))
      (should (eq (stax-entry-status e1) 'active))
      (should-not (stax-entry-completion-run-id e1))
      ;; Removed entry ignores completion cleanly.
      (stax-remove-entry stax-test-tree (stax-entry-id e1))
      (should-not (stax-record-completion
                   stax-test-tree (stax-entry-id e1) 'compilation "run-3" 'finished)))))

(ert-deftest stax-adapters/compilation-and-asq-hooks ()
  "Verify compilation, ASQ, agent-turn, and custom provider lifecycle."
  (stax-test-with-env
    (let* ((comp-buf (stax-test-make-buffer "*compilation*" ""))
           (asq-buf (stax-test-make-buffer "*agent-shell-test*" ""))
           (e-comp (stax-add-entry stax-test-tree "root" "*compilation*"
                                   :target (list :buffer-name (buffer-name comp-buf))))
           (e-asq (stax-add-entry stax-test-tree "root" "*agent-shell-test*"
                                  :target (list :buffer-name (buffer-name asq-buf))))
           (provider-log nil))
      (push comp-buf stax-test-buffers)
      (push asq-buf stax-test-buffers)
      (stax-register-completion-provider
       'custom-ci
       (lambda () (push 'setup provider-log))
       (lambda () (push 'teardown provider-log)))
      (stax-enable-adapters)
      (should (equal provider-log '(setup)))
      (with-current-buffer comp-buf
        (stax--on-compilation-start nil))
      (stax--on-compilation-finish comp-buf "exited abnormally with code 1\n")
      (should (eq (stax-entry-status e-comp) 'failed))
      (stax--on-asq-item-done (buffer-name asq-buf) '(:id "item-42" :outcome success))
      (should (eq (stax-entry-status e-asq) 'finished))
      (should (equal (stax-entry-completion-run-id e-asq) "asq:item-42"))
      ;; Agent turn subscription and clean unsubscribe on buffer kill.
      (let ((unsubscribed nil))
        (cl-letf (((symbol-function 'agent-shell-subscribe-to)
                   (lambda (&rest args)
                     (list :event (plist-get args :event))))
                  ((symbol-function 'agent-shell-unsubscribe)
                   (lambda (&rest args)
                     (push (plist-get args :subscription) unsubscribed))))
          (should (stax-attach-agent-turn-buffer asq-buf))
          (stax--on-agent-turn-complete asq-buf nil)
          (should (equal (stax-entry-completion-source e-asq) 'agent-shell-turn))
          (stax-detach-agent-turn-buffer asq-buf)
          (should (= 2 (length unsubscribed)))))
      (stax-disable-adapters)
      (should (equal provider-log '(teardown setup)))
      (stax-unregister-completion-provider 'custom-ci))))

(ert-deftest stax-adapters/enqueue-asq-dispatch-workflow-and-auto-turn ()
  "Verify ASQ enqueue, workflow dispatch, and auto-attach for agent-shell."
  (stax-test-with-env
    (let* ((buf (stax-test-make-buffer "*agent-shell*" ""))
           (e1 (stax-add-entry stax-test-tree "root" "*agent-shell*"
                               :annotation "fix failing CI"
                               :target (list :buffer-name (buffer-name buf)
                                             :directory stax-test-dir)))
           (enqueued nil)
           (dispatched nil)
           (subscribed nil))
      (push buf stax-test-buffers)
      (cl-letf (((symbol-function 'agent-shell-queue-enqueue)
                 (lambda (prompt &optional target-buf &rest _)
                   (setq enqueued (list prompt target-buf))))
                ((symbol-function 'agent-shell-workflow-dispatch)
                 (lambda (id &rest keys)
                   (setq dispatched (list id keys)))))
        (stax-enqueue-asq stax-test-tree (stax-entry-id e1))
        (should (eq (cadr enqueued) buf))
        (should (string-match-p "fix failing CI" (car enqueued)))
        (stax-dispatch-workflow stax-test-tree (stax-entry-id e1) 'fix-ci)
        (should (eq (car dispatched) 'fix-ci))
        (should (equal (plist-get (cadr dispatched) :context-dir) stax-test-dir)))
      ;; Enable adapters with stax-enable-agent-turn-adapter t.
      (let ((stax-enable-agent-turn-adapter t))
        (with-current-buffer buf
          (cl-letf (((symbol-function 'derived-mode-p)
                     (lambda (&rest modes) (memq 'agent-shell-mode modes)))
                    ((symbol-function 'agent-shell-subscribe-to)
                     (lambda (&rest args) (push args subscribed) 'tok))
                    ((symbol-function 'agent-shell-unsubscribe)
                     #'ignore))
            (stax-enable-adapters)
            (should (= 2 (length subscribed)))
            (stax-disable-adapters)))))))

(provide 'test-stax-adapters)
;;; test-stax-adapters.el ends here
