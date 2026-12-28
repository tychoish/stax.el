;;; test-stax-plan.el --- ERT tests for stax-plan -*- lexical-binding: t; -*-

;; Author: sam kleinman <sam@tychoish.com>

;;; Commentary:
;; Unit and integration tests for `stax-plan': stream-based routing,
;; plan parking, review gate signoff/revision, execution start, diff
;; review loop, ASQ deduplication, and git commit worktree policy.

;;; Code:

(require 'ert)
(require 'map)
(require 'seq)
(add-to-list 'load-path (file-name-directory (or load-file-name buffer-file-name)))
(require 'test-helper)
(require 'stax-mcp)

(defvar agent-shell-agent-configs)

(defun stax-plan-test--write-plan (dir &optional status questions-org extra-tasks)
  "Create a sample Denote plan file in DIR.
STATUS sets `#+execution_status:', QUESTIONS-ORG populates Open Questions,
and EXTRA-TASKS appends task headings."
  (let ((file (expand-file-name
               "20261219T120000--sample-plan__emacs_agent_plan.org"
               dir)))
    (with-temp-file file
      (insert "#+title: Sample Plan\n"
              "#+date: [2026-12-19 Sat 12:00]\n"
              "#+filetags: :emacs:agent:plan:\n"
              "#+identifier: 20261219T120000\n"
              "#+signature: 7a2a\n"
              (format "#+execution_status: %s\n" (or status "proposed"))
              "#+created_at: [2026-12-19 Sat 12:00]\n"
              "#+started:\n"
              "#+finished:\n"
              "#+TODO: TODO INPROGRESS QUESTION | DONE ANSWERED\n\n"
              "* Execution Plan\n"
              "| Task | Dependencies | Status |\n"
              "|------+--------------+--------|\n"
              "| [[#task-one][Task One]] | - | TODO |\n"
              "| [[#task-two][Task Two]] | [[#task-one][Task One]] | TODO |\n\n"
              "** TODO Task One\n"
              ":PROPERTIES:\n"
              ":CUSTOM_ID: task-one\n"
              ":END:\n"
              "First task body.\n\n"
              "** TODO Task Two\n"
              ":PROPERTIES:\n"
              ":CUSTOM_ID: task-two\n"
              ":END:\n"
              "Second task body.\n"
              (or extra-tasks "")
              "\n* Open Questions\n"
              (or questions-org "")))
    file))

(ert-deftest stax-plan/route-stack-park-and-ui-badge ()
  "Verify stream routing, plan parking, idempotent updates, and UI rendering."
  (stax-test-with-env
    (let* ((stax-plan-stream-routes '(("emacs" . "Emacs Stream")
                                        ("casap" . "Casap Stream")))
           (plan-file (stax-plan-test--write-plan
                       stax-test-dir "proposed"
                       (concat "** QUESTION Required API?\n"
                               "** QUESTION Optional style?\n"
                               ":PROPERTIES:\n"
                               ":OPTIONAL: t\n"
                               ":END:\n")))
           (sid-default (stax-plan-route-stack stax-test-tree nil))
           (sid-stream (stax-plan-route-stack stax-test-tree "casap")))
      (should (equal sid-default "root"))
      (should-not (equal sid-stream "root"))
      (should (equal (stax-stack-title (stax-get-stack stax-test-tree sid-stream))
                     "Casap Stream"))
      ;; Re-routing same stream case-insensitively reuses existing stack.
      (should (equal (stax-plan-route-stack stax-test-tree "CASAP") sid-stream))
      ;; Parking infers route from #+filetags: (:emacs:) when stream is nil.
      (let* ((e1 (stax-plan-park plan-file :stage "gate" :range "HEAD~2..HEAD"))
             (sid (stax-entry-stack-id e1)))
        (should (equal (stax-stack-title (stax-get-stack stax-test-tree sid))
                       "Emacs Stream"))
        (should (equal (stax-entry-annotation e1)
                       "[gate] 2q (1 req) HEAD~2..HEAD"))
        (should (= (plist-get (stax-entry-target e1) :question-count) 2))
        ;; Updating same plan does not duplicate entries.
        (let ((e2 (stax-plan-park plan-file :stream "emacs" :stage "review")))
          (should (equal (stax-entry-id e1) (stax-entry-id e2)))
          (should (= 1 (length (stax-stack-entries stax-test-tree sid)))))
        ;; UI renders age and question count cleanly even if annotation omits q-count.
        (stax-annotate-entry-in-tree stax-test-tree (stax-entry-id e1) "[gate]")
        (setq stax-test-now (+ stax-test-now 300.0))
        (let ((stax-use-unicode-icons nil)
              (dbuf (stax-dashboard-refresh)))
          (with-current-buffer dbuf
            (should (string-match-p "Sample Plan" (buffer-string)))
            (should (string-match-p "5m idle" (buffer-string)))
            (should (string-match-p "2q" (buffer-string)))))))))

(ert-deftest stax-plan/signoff-gate-and-no-mcp-exposure ()
  "Verify signoff guards, default acceptance, force override, and MCP isolation."
  (stax-test-with-env
    (let* ((mcpkit-registry nil)
           (hitl-plan-directory (expand-file-name "plans/" stax-test-dir))
           (service (stax-mcp-register))
           (tools (mcpkit-service-tools service)))
      (map-do (lambda (name _tool)
                (should-not (string-match-p "signoff" name)))
              tools))
    (let* ((plan-file (stax-plan-test--write-plan
                       stax-test-dir "proposed"
                       (concat "** QUESTION Required choice?\n"
                               "** QUESTION Defaulted choice?\n"
                               ":PROPERTIES:\n"
                               ":DEFAULT: option-a\n"
                               ":END:\n")))
           (buf (find-file-noselect plan-file)))
      (push buf stax-test-buffers)
      ;; Refuses unsaved edits when called non-interactively.
      (with-current-buffer buf
        (save-excursion
          (goto-char (point-max))
          (insert "\nunsaved line\n"))
        (should-error (stax-plan-signoff plan-file) :type 'user-error)
        ;; Interactive call saves buffer and hands off to hitl-plan-review.
        (let ((reviewed-plan nil))
          (cl-letf (((symbol-function 'y-or-n-p)
                     (lambda (prompt)
                       (string-match-p "Save modified buffer" prompt)))
                    ((symbol-function 'hitl-plan-review)
                     (lambda (plan &optional _display)
                       (setq reviewed-plan plan))))
            (call-interactively #'stax-plan-signoff))
          (should-not (buffer-modified-p buf))
          (should (hitl-plan-p reviewed-plan))
          (should (eq (hitl-plan-domain reviewed-plan) 'stax))
          (should (equal (plist-get (hitl-plan-metadata reviewed-plan) :denote-file)
                         (expand-file-name plan-file)))))
      ;; Accepting defaults resolves Defaulted choice, blocking on must-stop required question.
      (should-error (stax-plan-signoff plan-file nil t) :type 'user-error)
      (with-current-buffer buf
        (should (string-match-p "Accepted default: option-a" (buffer-string))))
      ;; Force signoff overrides remaining required question and logs override.
      (let ((entry (stax-plan-signoff plan-file t nil)))
        (should (equal (stax-entry-annotation entry) "[approved]"))
        (should (eq (stax-entry-status entry) 'finished))
        (with-current-buffer buf
          (goto-char (point-min))
          (should (re-search-forward "^#\\+execution_status: approved$" nil t))
          (should (string-match-p "force override: 1 required question" (buffer-string)))))
      ;; Plan with only assume-default questions signs off cleanly without force.
      (let* ((auto-dir (expand-file-name "auto" stax-test-dir))
             (_ (make-directory auto-dir t))
             (auto-file (stax-plan-test--write-plan
                         auto-dir "proposed"
                         (concat "** QUESTION Defaulted choice?\n"
                                 ":PROPERTIES:\n"
                                 ":DEFAULT: yes\n"
                                 ":END:\n")))
             (auto-buf (find-file-noselect auto-file)))
        (push auto-buf stax-test-buffers)
        (let ((entry (stax-plan-signoff auto-file nil t)))
          (should (equal (stax-entry-annotation entry) "[approved]"))
          (should (eq (stax-entry-status entry) 'finished))
          (with-current-buffer auto-buf
            (should (string-match-p "^#\\+execution_status: approved$"
                                    (buffer-string)))
            (should (string-match-p "Accepted default: yes"
                                    (buffer-string)))))))))

(ert-deftest stax-plan/revise-enqueues-bounded-asq-prompt ()
  "Verify `stax-plan-revise' enqueues bounded feedback prompt or errors cleanly."
  (stax-test-with-env
    (let* ((plan-file (stax-plan-test--write-plan stax-test-dir "proposed"))
           (fb-buf (stax-test-make-buffer "*feedback*" "Please split task-two."))
           (calls nil))
      (push fb-buf stax-test-buffers)
      (cl-letf (((symbol-function 'agent-shell-queue-add)
                 (lambda (&rest _) (error "Should not call add without agent-shell")))
                ((symbol-function 'agent-shell-queue-enqueue-with-spec)
                 (lambda (&rest kargs)
                   (push (list :prompt (plist-get kargs :args)
                               :dir (plist-get kargs :dir)
                               :shell-spec (plist-get kargs :shell-spec))
                         calls)
                   (list :id "asq-rev-1")))
                ((symbol-function 'agent-shell-queue-add-directory)
                 (lambda (prompt dir &rest _)
                   (push (list :prompt prompt :dir dir) calls)
                   (list :id "asq-rev-1"))))
        (let ((res (stax-plan-revise plan-file fb-buf)))
          (should (equal (plist-get res :plan-id) "20261219T120000"))
          (should (= 1 (length calls)))
          (let ((prompt (plist-get (car calls) :prompt)))
            (should (string-match-p "feedback\\.md" prompt))
            (should (string-match-p "20261219T120000" prompt))
            (should (string-match-p "CUSTOM_ID" prompt))
            (should (string-match-p "Please split task-two\\." prompt)))))
      ;; Signals user-error when ASQ is absent.
      (cl-letf (((symbol-function 'fboundp)
                 (let ((orig (symbol-function 'fboundp)))
                   (lambda (sym)
                     (and (not (memq sym '(agent-shell-queue-add
                                            agent-shell-queue-add-directory
                                            agent-shell-queue-add-unassigned
                                            agent-shell-queue-enqueue-with-spec)))
                          (funcall orig sym))))))
        (should-error (stax-plan-revise plan-file "fix") :type 'user-error)))))

(ert-deftest stax-plan/start-enforces-approved-and-enqueues-round-one ()
  "Verify `stax-plan-start' gate, train instantiation, and round-1 enqueue."
  (stax-test-with-env
    (let* ((stax-plan--enqueued-tasks (make-hash-table :test #'equal))
           (plan-file (stax-plan-test--write-plan stax-test-dir "proposed"))
           (queued nil)
           (train-calls nil)
           (agent-shell-agent-configs
            '(((:identifier . claude-code) (:buffer-name . "Claude"))
              ((:identifier . codex) (:buffer-name . "Codex")))))
      ;; Unapproved plan is rejected.
      (should-error (stax-plan-start plan-file "claude-code") :type 'user-error)
      ;; Verify fallback next-tasks computes round 1 = task-one, round 2 = task-two.
      (let ((nt (stax-plan--next-tasks plan-file)))
        (should (equal (seq-map (lambda (r) (plist-get r :id))
                                (plist-get nt :ready))
                       '("task-one")))
        (should (= 2 (length (plist-get nt :rounds)))))
      ;; Approve first, then start with prompted profile.
      (stax-plan-signoff plan-file nil t)
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (&rest _) "codex"))
                ((symbol-function 'agent-shell-workflow-train-instantiate-denote-plan)
                 (lambda (plan-id next-tasks &rest keys)
                   (push (list :plan-id plan-id :next next-tasks :keys keys) train-calls)
                   (list :id "train-1" :state 'staged)))
                ((symbol-function 'agent-shell-queue-enqueue-with-spec)
                 (lambda (&rest kargs)
                   (let ((id (format "asq-%d" (1+ (length queued)))))
                     (push (list :id id
                                 :prompt (plist-get kargs :args)
                                 :dir (plist-get kargs :dir)
                                 :shell-spec (plist-get kargs :shell-spec))
                           queued)
                     (list :id id))))
                ((symbol-function 'agent-shell-queue-add-directory)
                 (lambda (prompt dir &rest _)
                   (let ((id (format "asq-%d" (1+ (length queued)))))
                     (push (list :id id :prompt prompt :dir dir) queued)
                     (list :id id)))))
        (let ((res (stax-plan-start plan-file nil)))
          (should (equal (plist-get res :profile) "codex"))
          (should (= 1 (length train-calls)))
          (should (= 1 (length queued)))
          (should (string-match-p "task-one" (plist-get (car queued) :prompt)))
          (should-not (string-match-p "task-two" (plist-get (car queued) :prompt)))
          (should (equal (stax-entry-annotation (plist-get res :entry))
                         "[running: codex]"))
          (should (eq (stax-entry-status (plist-get res :entry)) 'active))
          (should (map-elt stax-plan--enqueued-tasks "asq-1"))
          (should (equal (plist-get (stax-plan--read-metadata plan-file)
                                    :execution-status)
                         "in-progress")))))))

(ert-deftest stax-plan/review-loop-dedup-advice-and-submit ()
  "Verify park-for-review, diff-review ASQ dedup, submit, and verdict advice."
  (stax-test-with-env
    (let* ((stax-plan--seen-review-comments (make-hash-table :test #'equal))
           (repo-dir (expand-file-name "repo" stax-test-dir))
           (plan-file (stax-plan-test--write-plan stax-test-dir "in-progress"))
           (review-file (expand-file-name "review.json" stax-test-dir))
           (queued nil)
           (submitted nil))
      (make-directory repo-dir t)
      (let ((parked (stax-plan-park-for-review plan-file repo-dir)))
        (should (equal (stax-entry-annotation parked) "[review] HEAD~1..HEAD"))
        (should (equal (plist-get (stax-plan--read-metadata plan-file)
                                  :execution-status)
                       "in-review")))
      ;; Write diff-review/1 JSON with 1 resolved and 2 unresolved comments.
      (with-temp-file review-file
        (insert
         (json-serialize
          `((format . "diff-review/1")
            (root . ,(file-name-as-directory repo-dir))
            (base . "aaa111")
            (head . nil)
            (request_id . "req-42")
            (verdict . ((state . "changes") (head . "bbb222")))
            (comments . [((id . "c1") (path . "foo.el")
                          (lines . [10 12]) (body . "Fix nil guard")
                          (resolved . :false))
                         ((id . "c2") (path . "bar.el")
                          (lines . [4 4]) (body . "Done")
                          (resolved . t))
                         ((id . "c3") (path . "baz.el")
                          (lines . [20 22]) (body . "Add docstring")
                          (resolved . :false))])))))
      (cl-letf (((symbol-function 'agent-shell-queue-enqueue-with-spec)
                 (lambda (&rest kargs)
                   (let ((id (format "asq-rev-%d" (1+ (length queued)))))
                     (push (list :id id
                                 :prompt (plist-get kargs :args)
                                 :dir (plist-get kargs :dir))
                           queued)
                     (list :id id))))
                ((symbol-function 'agent-shell-queue-add-directory)
                 (lambda (prompt dir &rest _)
                   (let ((id (format "asq-rev-%d" (1+ (length queued)))))
                     (push (list :id id :prompt prompt :dir dir) queued)
                     (list :id id))))
                ((symbol-function 'agent-shell-workflow-review-submit-diff-file)
                 (lambda (rfile rid &rest keys)
                   (push (list :file rfile :rid rid :keys keys) submitted)
                   (list :outcome 'accepted))))
        ;; Submitting review with request_id invokes workflow review adapter.
        (let ((submit-res (stax-plan-submit-review review-file "20261219T120000")))
          (should (= 1 (length submitted)))
          (should (equal (plist-get (car submitted) :rid) "req-42"))
          (should-not (plist-get submit-res :approved)))
        ;; First extraction on fresh comment key already ran; repeat is deduplicated.
        (should (null (stax-plan-diff-review-to-asq review-file "20261219T120000")))
        ;; Worktree review with nil head still extracts new comments.
        (with-temp-file review-file
          (insert
           (json-serialize
            `((format . "diff-review/1")
              (root . ,(file-name-as-directory repo-dir))
              (base . "aaa111")
              (head . nil)
              (comments . [((id . "c4") (path . "wt.el")
                            (lines . [1 2]) (body . "Worktree fix")
                            (resolved . :false))])))))
        (let ((wt-res (stax-plan-submit-review review-file "20261219T120000")))
          (should (= 1 (length (plist-get wt-res :enqueued))))
          (should (= 3 (length queued))))
        ;; Now test verdict advice and approved review completion.
        (with-temp-file review-file
          (insert
           (json-serialize
            `((format . "diff-review/1")
              (root . ,(file-name-as-directory repo-dir))
              (base . "aaa111")
              (head . "bbb222")
              (verdict . ((state . "approved") (head . "bbb222")))
              (comments . [])))))
        (let ((rbuf (find-file-noselect review-file)))
          (push rbuf stax-test-buffers)
          (cl-letf (((symbol-function 'diff-review--set-verdict)
                     (lambda (_state) nil)))
            (stax-enable-adapters)
            (should (advice-member-p #'stax-plan--on-diff-review-verdict
                                     'diff-review--set-verdict))
            (with-current-buffer rbuf
              (setq-local stax-plan--review-plan-id "20261219T120000")
              (diff-review--set-verdict "approved"))
            (let ((entry (stax-plan--find-entry-by-plan
                          stax-test-tree nil "20261219T120000")))
              (should (equal (stax-entry-annotation entry) "[review-approved]"))
              (should (eq (stax-entry-status entry) 'finished)))
            (stax-disable-adapters)
            (should-not (advice-member-p #'stax-plan--on-diff-review-verdict
                                         'diff-review--set-verdict))))))))

(ert-deftest stax-plan/commit-policy-and-keybindings ()
  "Verify git commit worktree policy checks and non-colliding keybindings."
  (stax-test-with-env
    (let ((casap-repo (expand-file-name "casap-repo" stax-test-dir))
          (casap-wt (expand-file-name "casap-wt" stax-test-dir))
          (garen-repo (expand-file-name "garen" stax-test-dir))
          (emacsd-repo (expand-file-name ".emacs.d" stax-test-dir)))
      (make-directory casap-repo t)
      (make-directory garen-repo t)
      (make-directory emacsd-repo t)
      (seq-do
       (lambda (cmd)
         (should (zerop (apply #'call-process (car cmd) nil nil nil (cdr cmd)))))
       `(("git" "-C" ,casap-repo "init" "-b" "main")
         ("git" "-C" ,casap-repo "config" "user.name" "Test")
         ("git" "-C" ,casap-repo "config" "user.email" "test@example.com")
         ("git" "-C" ,casap-repo "remote" "add" "origin"
          "git@github.com:casaphq/backend.git")
         ("git" "-C" ,casap-repo "commit" "--allow-empty" "-m" "init")
         ("git" "-C" ,casap-repo "worktree" "add" "-b" "feat/test" ,casap-wt)
         ("git" "-C" ,garen-repo "init" "-b" "main")
         ("git" "-C" ,garen-repo "config" "user.name" "Test")
         ("git" "-C" ,garen-repo "config" "user.email" "test@example.com")
         ("git" "-C" ,garen-repo "remote" "add" "origin"
          "git@github.com:tychoish/garen.git")
         ("git" "-C" ,garen-repo "commit" "--allow-empty" "-m" "init")
         ("git" "-C" ,emacsd-repo "init" "-b" "main")
         ("git" "-C" ,emacsd-repo "config" "user.name" "Test")
         ("git" "-C" ,emacsd-repo "config" "user.email" "test@example.com")
         ("git" "-C" ,emacsd-repo "commit" "--allow-empty" "-m" "init")))
      ;; casaphq on main without linked worktree fails policy.
      (let ((res (stax-plan-check-commit-policy casap-repo)))
        (should-not (plist-get res :ok))
        (should-not (plist-get res :linked-worktree)))
      (should-error (stax-plan-assert-commit-policy casap-repo) :type 'user-error)
      ;; Linked worktree passes policy.
      (let ((wt-res (stax-plan-check-commit-policy casap-wt)))
        (should (plist-get wt-res :ok))
        (should (plist-get wt-res :linked-worktree)))
      ;; garen and .emacs.d on main pass policy directly.
      (let ((g-res (stax-plan-check-commit-policy garen-repo))
            (e-res (stax-plan-check-commit-policy emacsd-repo)))
        (should (plist-get g-res :ok))
        (should-not (plist-get g-res :linked-worktree))
        (should (plist-get e-res :ok))
        (should-not (plist-get e-res :linked-worktree)))))
  ;; Verify two-key plan bindings under `,` with no capital letters.
  (should (eq (keymap-lookup stax-command-map ", ,") #'stax-plan-dispatch))
  (should (eq (keymap-lookup stax-command-map ", s") #'stax-plan-signoff))
  (should (eq (keymap-lookup stax-command-map ", r") #'stax-plan-revise))
  (should (eq (keymap-lookup stax-command-map ", g") #'stax-plan-start))
  (should (eq (keymap-lookup stax-command-map ", v") #'stax-plan-submit-review))
  (should (eq (keymap-lookup stax-command-map ", p") #'stax-plan-park-for-review))
  (should (eq (keymap-lookup stax-command-map ", c") #'stax-plan-check-commit-policy-command))
  (should-not (keymap-lookup stax-command-map "P"))
  (should (eq (keymap-lookup stax-dashboard-mode-map ", ,") #'stax-plan-dispatch))
  (should (eq (keymap-lookup stax-dashboard-mode-map ", s") #'stax-plan-signoff))
  (should (eq (keymap-lookup stax-dashboard-mode-map ", r") #'stax-plan-revise))
  (should (eq (keymap-lookup stax-dashboard-mode-map ", g") #'stax-plan-start))
  (should (eq (keymap-lookup stax-dashboard-mode-map ", v") #'stax-plan-submit-review))
  (should-not (keymap-lookup stax-dashboard-mode-map "P"))
  (should (get 'stax-plan-dispatch 'transient--layout)))

(ert-deftest stax-plan/enqueue-asq-passes-shell-spec-and-falls-back ()
  "stax-plan--enqueue-asq passes :shell-spec and :dependencies or falls back."
  (let ((spec-calls nil)
        (dir-calls nil))
    (cl-letf (((symbol-function 'agent-shell-queue-enqueue-with-spec)
               (lambda (&rest kargs) (push kargs spec-calls) (list :id "q-spec")))
              ((symbol-function 'agent-shell-queue-add-directory)
               (lambda (p d &rest _) (push (list p d) dir-calls) (list :id "q-dir"))))
      (stax-plan--enqueue-asq "do work" nil "/tmp/wt"
                              '(:strategy new :providers ("codex"))
                              '((:id "q-prev" :on :success)))
      (should (= 1 (length spec-calls)))
      (should (equal '(:strategy new :providers ("codex"))
                     (plist-get (car spec-calls) :shell-spec)))
      (should (equal '((:id "q-prev" :on :success))
                     (plist-get (car spec-calls) :dependencies)))
      (should (null dir-calls)))
    ;; Fallback when enqueue-with-spec is unbound
    (let ((orig-fboundp (symbol-function 'fboundp)))
      (cl-letf (((symbol-function 'fboundp)
                 (lambda (sym)
                   (and (not (eq sym 'agent-shell-queue-enqueue-with-spec))
                        (funcall orig-fboundp sym))))
                ((symbol-function 'agent-shell-queue-add-directory)
                 (lambda (p d &rest _) (push (list p d) dir-calls) (list :id "q-dir"))))
        (stax-plan--enqueue-asq "fallback" nil "/tmp/wt"
                                '(:strategy new :providers ("codex")))
        (should (= 1 (length dir-calls)))))))

(ert-deftest stax-plan/start-drives-real-train-and-profile-shell-spec ()
  "stax-plan-start activates train, preserves profile in shell-spec, and admits rounds."
  (skip-unless (and (require 'agent-shell-queue nil t)
                    (require 'agent-shell-queue-dispatcher nil t)
                    (require 'agent-shell-workflow-train nil t)))
  (stax-test-with-env
    (let* ((plan-file (stax-plan-test--write-plan stax-test-dir "proposed"))
           (stax-plan--enqueued-tasks (make-hash-table :test #'equal))
           (agent-shell-queue--store
            (agent-shell-queue--make-store :items nil :format 'plist :file nil))
           (agent-shell-queue--queue (agent-shell-queue-queue--make))
           (agent-shell-queue--loaded t)
           (agent-shell-queue--subscriptions nil)
           (agent-shell-queue--wait-timers nil)
           (agent-shell-queue--pause-timers nil)
           (agent-shell-queue-train--store (make-hash-table :test #'equal))
           (agent-shell-queue-train--inbox-index (make-hash-table :test #'equal))
           (agent-shell-queue-train--inbox-seq 0)
           (agent-shell-queue-train--dispatch-index (make-hash-table :test #'equal))
           (agent-shell-queue-train--attempt-evidence (make-hash-table :test #'equal))
           (agent-shell-queue-dispatcher--resource-leases (make-hash-table :test #'equal))
           (agent-shell-queue-dispatcher--item-to-attempt (make-hash-table :test #'equal))
           (agent-shell-queue-dispatcher--effect-handlers (make-hash-table :test #'eq))
           (agent-shell-queue-dispatcher--timer nil)
           (agent-shell-workflow-train--templates (make-hash-table :test #'equal)))
      (unwind-protect
          (cl-letf (((symbol-function 'agent-shell-queue--save) #'ignore)
                    ((symbol-function 'agent-shell-queue--refresh-buffer) #'ignore)
                    ((symbol-function 'agent-shell-queue--alert) #'ignore)
                    ((symbol-function 'agent-shell-queue--alert-if-empty) #'ignore)
                    ((symbol-function 'agent-shell-queue--append-done-log) #'ignore)
                    ((symbol-function 'agent-shell-queue--dispatch-ready-item) #'ignore))
            (agent-shell-queue-dispatcher-install-asq-bridge)
            (stax-plan-signoff plan-file nil t)
            (let* ((res (stax-plan-start plan-file "codex"))
                   (train-id (plist-get (plist-get res :train) :id))
                   (enq (plist-get res :enqueued))
                   (item1-id (plist-get (car enq) :item-id))
                   (pair1 (agent-shell-queue--item-by-id item1-id)))
              (should train-id)
              (should (eq 'active (plist-get (agent-shell-queue-train-status train-id) :state)))
              (should pair1)
              (should (equal '("codex")
                             (plist-get (agent-shell-queue-item-shell-spec (cdr pair1))
                                        :providers)))
              ;; Completing Round 1 lets Round 2 be admitted in the next pass
              (agent-shell-queue--complete-item (cdr pair1) (car pair1))
              (let ((pass2 (agent-shell-queue-dispatcher-run-pass :reschedule nil)))
                (should (= 1 (plist-get pass2 :claimed)))
                (should (equal "task-two"
                               (plist-get (car (plist-get pass2 :effects)) :task-id))))))
        (agent-shell-queue-dispatcher-stop)))))

(provide 'test-stax-plan)
;;; test-stax-plan.el ends here
