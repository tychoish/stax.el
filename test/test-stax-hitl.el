;;; test-stax-hitl.el --- HITL domain and plan export tests -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(add-to-list 'load-path (file-name-directory (or load-file-name buffer-file-name)))
(require 'test-helper)
(require 'stax-hitl)
(require 'hitl-plan-mcp)
(require 'hitl-plan-ui)

(defvar agent-shell-workflow-busy-shell-behavior)
(defvar agent-shell-workflow-debounce-interval)

(ert-deftest stax-hitl/agent-actions-stage-before-dispatch ()
  "Stage workflow and prompt operations without dispatching before review."
  (stax-test-with-env
    (let* ((hitl-plan-directory (expand-file-name "plans/" stax-test-dir))
           (shell (stax-test-make-buffer "*stax-agent*"))
           (entry (stax-add-entry stax-test-tree "root" "source.el"
                                  :target (list :directory stax-test-dir)))
           (second-entry (stax-add-entry stax-test-tree "root" "other.el"
                                         :target (list :directory stax-test-dir)))
           (workflow-calls nil)
           (busy-policy nil)
           (agent-shell-workflow-busy-shell-behavior 'ask)
           (agent-shell-workflow-debounce-interval 2)
           (debounce-policies nil)
           (prompt-calls nil))
      (push shell stax-test-buffers)
      (with-current-buffer shell (setq major-mode 'agent-shell-mode))
      (cl-letf (((symbol-function 'agent-shell-workflow-get)
                 (lambda (id) (and (eq id 'investigate) 'fixture)))
                ((symbol-function 'agent-shell-workflow-spec-args)
                 (lambda (_spec) '((task :type string))))
                ((symbol-function 'agent-shell-workflow-dispatch)
                 (lambda (&rest arguments)
                   (setq busy-policy agent-shell-workflow-busy-shell-behavior)
                   (push agent-shell-workflow-debounce-interval debounce-policies)
                   (push arguments workflow-calls)))
                ((symbol-function 'agent-shell-queue-add)
                 (lambda (&rest arguments) (push arguments prompt-calls))))
        (stax-hitl-setup)
        (let* ((result (hitl-plan-mcp-create
                        :domain "stax"
                        :targets (vector (list :entry_id (stax-entry-id entry))
                                         (list :entry_id (stax-entry-id second-entry)))
                        :ops (vector
                              (list :op "workflow"
                                    :args (list :workflow "investigate"
                                                :buffer (buffer-name shell)
                                                :arguments '(:task "Explain the failure")))
                              (list :op "prompt"
                                    :args (list :prompt "Summarize the findings"
                                                :buffer (buffer-name shell))))
                        :show :json-false))
               (plan (hitl-plan-get (plist-get result :plan_id))))
          (should-not (plist-get result :error))
          (should (hitl-plan-origin-mcp-p plan))
          (should-not workflow-calls)
          (should-not prompt-calls)
          (let ((hitl-plan-agent-may-apply nil))
            (should (equal (plist-get
                            (hitl-plan-mcp-execute :plan_id (hitl-plan-id plan))
                            :status)
                           "awaiting_user_confirmation")))
          (should-not workflow-calls)
          (should-not prompt-calls)
          (let ((hitl-plan-agent-may-apply t))
            (hitl-plan-execute plan))
          (should (eq (hitl-plan-status plan) 'complete))
          (should (eq busy-policy 'queue))
          (should (eq agent-shell-workflow-busy-shell-behavior 'ask))
          (should (= agent-shell-workflow-debounce-interval 2))
          (should (equal debounce-policies '(nil nil)))
          (should (= (length workflow-calls) 2))
          (should (= (length prompt-calls) 2))
          (should (equal (car prompt-calls)
                         (list "Summarize the findings" shell)))
          (let ((call (car workflow-calls)))
            (should (eq (car call) 'investigate))
            (should (equal (plist-get (cdr call) :args)
                           '(:task "Explain the failure")))
            (should (eq (plist-get (cdr call) :target) shell))
            (should (eq (plist-get (cdr call) :submit) t))
            (should (equal (plist-get (cdr call) :context-dir)
                           stax-test-dir))))))))

(ert-deftest stax-hitl/canonical-targets-and-rebinding ()
  "Capture authoritative targets and refuse stale places without side effects."
  (stax-test-with-env
    (let* ((hitl-plan-directory (expand-file-name "plans/" stax-test-dir))
           (entry (stax-add-entry stax-test-tree "root" "source.el"
                                  :target (list :directory stax-test-dir))))
      (stax-hitl-setup)
      (let* ((result (hitl-plan-mcp-create
                      :domain "stax"
                      :targets (vector (list :entry_id (stax-entry-id entry)))
                      :ops [(:op "annotate" :args (:note "reviewed"))]
                      :show :json-false))
             (plan (hitl-plan-get (plist-get result :plan_id)))
             (target (hitl-plan-step-target (car (hitl-plan-steps plan)))))
        (should-not (plist-get result :error))
        (should (equal (plist-get target :label) "source.el"))
        (should (equal (plist-get target :stack-title) "Root"))
        (dolist (bad-target (list (list :entry_id "missing")
                                 (list :entry_id (stax-entry-id entry)
                                       :target '(:directory "/tmp/forged"))))
          (should (plist-get
                   (hitl-plan-mcp-create :domain "stax"
                                         :targets (vector bad-target)
                                         :ops [(:op "review")]
                                         :show :json-false)
                   :error)))
        (setf (stax-entry-target entry) '(:directory "/tmp/rebound"))
        (let ((hitl-plan-agent-may-apply t))
          (hitl-plan-execute plan))
        (should (equal (stax-entry-annotation entry) ""))
        (should (eq (hitl-plan-step-status (car (hitl-plan-steps plan)))
                    'missing))))))

(ert-deftest stax-hitl/place-identity-ignores-cursor-not-mail-or-bookmarks ()
  "Ignore cursor updates but reject mail and bookmark identity changes."
  (stax-test-with-env
    (let* ((entry (stax-add-entry
                   stax-test-tree "root" "place"
                   :target '(:buffer-name "shared" :mailx-msgid "message-one"
                             :mailx-context "work")))
           (snapshot (stax-hitl--capture-target stax-test-tree entry)))
      (cl-letf (((symbol-function 'stax-resolve-target)
                 (lambda (_target) '(:ok nil))))
        (setf (stax-entry-target entry)
              '(:buffer-name "shared" :mailx-msgid "message-two"
                :mailx-context "work"))
        (should-not (stax-hitl--resolve-target snapshot))
        (setf (stax-entry-target entry)
              '(:buffer-name "shared" :point 1
                :bookmark ("place" (filename . "/tmp/source")
                           (position . 1) (front-context-string . "old"))))
        (setq snapshot (stax-hitl--capture-target stax-test-tree entry))
        (setf (stax-entry-target entry)
              '(:buffer-name "shared" :point 9
                :bookmark ("place" (filename . "/tmp/source")
                           (position . 9) (front-context-string . "new"))))
        (should (stax-hitl--resolve-target snapshot))
        (setf (stax-entry-target entry)
              '(:buffer-name "shared"
                :bookmark ("place" (filename . "/tmp/different") (position . 9))))
        (should-not (stax-hitl--resolve-target snapshot))))))

(ert-deftest stax-hitl/visit-through-review-ui ()
  "Honor the review UI's optional other-window argument when visiting."
  (stax-test-with-env
    (let* ((buffer (stax-test-make-buffer "stax-review-target"))
           (entry (stax-add-entry stax-test-tree "root" "target"
                                  :target (stax-capture-target buffer)))
           (plan (hitl-plan--make :id "visit-fixture" :domain 'stax))
           (step (hitl-plan-step--make
                  :id 1 :target (list :entry-id (stax-entry-id entry))))
           (displayed nil))
      (push buffer stax-test-buffers)
      (stax-hitl-setup)
      (cl-letf (((symbol-function 'hitl-plan-ui--plan) (lambda () plan))
                ((symbol-function 'hitl-plan-ui--step) (lambda () step))
                ((symbol-function 'switch-to-buffer-other-window)
                 (lambda (target &rest _arguments) (setq displayed target))))
        (hitl-plan-ui-visit-target)
        (should (eq displayed buffer))))))

(ert-deftest stax-hitl/agent-action-validation-and-lost-destination ()
  "Reject incomplete tasks and recheck the destination at execution time."
  (stax-test-with-env
    (let* ((hitl-plan-directory (expand-file-name "plans/" stax-test-dir))
           (shell (stax-test-make-buffer "*stax-validation-agent*"))
           (entry (stax-add-entry stax-test-tree "root" "source"))
           (calls nil))
      (push shell stax-test-buffers)
      (with-current-buffer shell (setq major-mode 'agent-shell-mode))
      (cl-letf (((symbol-function 'agent-shell-workflow-get)
                 (lambda (id) (and (eq id 'investigate) 'fixture)))
                ((symbol-function 'agent-shell-workflow-spec-args)
                 (lambda (_spec) '((task :type string)
                                   (limit :type integer :optional t)
                                   (kind :type symbol :optional t))))
                ((symbol-function 'agent-shell-workflow-dispatch)
                 (lambda (&rest values) (push values calls)))
                ((symbol-function 'agent-shell-queue-add)
                 (lambda (&rest values) (push values calls))))
        (stax-hitl-setup)
        (dolist (arguments '((:task "") (:limit 2) (:task "explain" :limit "two")))
          (should (plist-get
                   (hitl-plan-mcp-create
                    :domain "stax"
                    :targets (vector (list :entry_id (stax-entry-id entry)))
                    :ops (vector (list :op "workflow"
                                       :args (list :workflow "investigate"
                                                   :buffer (buffer-name shell)
                                                   :arguments arguments)))
                    :show :json-false)
                   :error)))
        (should (equal (stax-hitl--workflow-arguments
                        "investigate" '(:task "explain" :limit 2 :kind "review"))
                       '(:task "explain" :limit 2 :kind review)))
        (should-error (stax-hitl--workflow-arguments "unknown" nil)
                      :type 'user-error)
        (dolist (prompt '("" "   " nil))
          (should (plist-get
                   (hitl-plan-mcp-create
                    :domain "stax"
                    :targets (vector (list :entry_id (stax-entry-id entry)))
                    :ops (vector (list :op "prompt"
                                       :args (list :prompt prompt
                                                   :buffer (buffer-name shell))))
                    :show :json-false)
                   :error)))
        (should-error (stax-hitl--agent-buffer "*missing-agent*") :type 'user-error)
        (with-temp-buffer
          (should-error (stax-hitl--agent-buffer (buffer-name)) :type 'user-error))
        (let* ((result (hitl-plan-mcp-create
                        :domain "stax"
                        :targets (vector (list :entry_id (stax-entry-id entry)))
                        :ops (vector (list :op "prompt"
                                           :args (list :prompt "Explain the failure"
                                                       :buffer (buffer-name shell))))
                        :show :json-false))
               (plan (hitl-plan-get (plist-get result :plan_id))))
          (kill-buffer shell)
          (let ((hitl-plan-agent-may-apply t))
            (hitl-plan-execute plan))
          (should (eq (hitl-plan-step-status (car (hitl-plan-steps plan))) 'failed))
          (should-not calls))))))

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
