;;; test-stax-mcp.el --- MCP service tests for stax -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(add-to-list 'load-path (file-name-directory (or load-file-name buffer-file-name)))
(require 'test-helper)
(require 'stax-mcp)

(ert-deftest stax-mcp/register-and-invoke-tools ()
  "Verify `stax-mcp-register' exposes tools and executes them headlessly."
  (stax-test-with-env
    (let* ((mcpkit-registry nil)
           (hitl-plan-directory (expand-file-name "plans/" stax-test-dir))
           (service (stax-mcp-register))
           (tools (mcpkit-service-tools service)))
      (should (map-elt tools "stax_list_stacks"))
      (should (map-elt tools "stax_add_entry"))
      (should (map-elt tools "stax_export_hitl_plan"))
      (should (hitl-plan-get-domain 'stax))
      (let* ((child-res (stax-mcp--create-stack "root" "Agent Work"))
             (child-id (plist-get child-res :id))
             (entry-res (stax-mcp--add-entry child-id "build.log" "check errors"
                                             nil "*compilation*"))
             (eid (plist-get entry-res :id)))
        (should (equal (plist-get (stax-mcp--list-stacks) :count) 2))
        (should (equal (plist-get (stax-mcp--list-entries child-id) :count) 1))
        (should (eq (plist-get (stax-mcp--get-entry eid) :found) t))
        (stax-mcp--annotate eid "updated via mcp")
        (should (equal (stax-entry-annotation (stax-get-entry stax-test-tree eid))
                       "updated via mcp"))
        (stax-mcp--set-status eid "finished" "ok")
        (should (eq (stax-entry-status (stax-get-entry stax-test-tree eid)) 'finished))
        (stax-mcp--snooze eid 15)
        (should (plist-get (stax-entry-reminder (stax-get-entry stax-test-tree eid))
                           :snoozed-until))
        (let ((comp (stax-mcp--record-completion eid "ci" "run-9" "failed" "lint")))
          (should (eq (plist-get comp :recorded) t)))
        (should (string-match-p "Agent Work"
                                (plist-get (stax-mcp--export-org "root") :org)))
        (let ((plan-res (stax-mcp--export-hitl-plan child-id)))
          (should (stringp (plist-get plan-res :plan_id)))
          (should (hitl-plan-origin-mcp-p
                   (hitl-plan-get (plist-get plan-res :plan_id)))))
        (should-error (stax-mcp--remove-entry child-id) :type 'user-error)
        (stax-mcp--remove-entry eid)
        (should (eq (plist-get (stax-mcp--get-entry eid) :found) :json-false))))))

(ert-deftest stax-mcp/park-plan-derives-stage-and-routes-to-root ()
  "`stax_park_plan' derives stage and count and defaults to the root stack."
  (stax-test-with-env
    (let* ((mcpkit-registry nil)
           (stax-plan-stream-routes nil)
           (file (expand-file-name "plan.org" stax-test-dir))
           (service (stax-mcp-register)))
      (should (map-elt (mcpkit-service-tools service) "stax_park_plan"))
      (with-temp-file file
        (insert "#+title: Sample\n#+identifier: 20260101T000000\n\n"
                "* Open Questions\n** QUESTION Which way? :question:\n"))
      (unwind-protect
          (let ((parked (stax-mcp--park-plan :plan-file file)))
            (should (equal (plist-get parked :stack_id)
                           (stax-tree-root-id stax-test-tree)))
            (should (equal (plist-get parked :stage) "questions"))
            (should (= (plist-get parked :question_count) 1))
            (should (equal (plist-get parked :annotation)
                           "[questions] 1q (1 req)"))
            (when-let* ((buffer (find-buffer-visiting file)))
              (kill-buffer buffer))
            (with-temp-file file
              (insert "#+title: Sample\n#+identifier: 20260101T000000\n"))
            (let ((again (stax-mcp--park-plan :note file)))
              (should (equal (plist-get again :entry_id)
                             (plist-get parked :entry_id)))
              (should (equal (plist-get again :stage) "ready"))
              (should (= (plist-get again :question_count) 0))
              (should (equal (plist-get again :annotation) "[ready]")))
            (should-error (stax-mcp--park-plan :plan-file file
                                               :stack-id "missing")
                          :type 'user-error)
            (should-error (stax-mcp--park-plan) :type 'user-error))
        (when-let* ((buffer (find-buffer-visiting file)))
          (kill-buffer buffer))))))

(provide 'test-stax-mcp)
;;; test-stax-mcp.el ends here
