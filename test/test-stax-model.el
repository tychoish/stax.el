;;; test-stax-model.el --- Model and tree invariant tests for stax -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(add-to-list 'load-path (file-name-directory (or load-file-name buffer-file-name)))
(require 'test-helper)

(ert-deftest stax-model/create-tree-and-child-stacks ()
  "Test rooted stack creation and parent-child path invariants."
  (stax-test-with-env
    (let* ((c1 (stax-create-child-stack stax-test-tree "root" "Release"))
           (c2 (stax-create-child-stack stax-test-tree (stax-stack-id c1) "CI")))
      (should (stax-validate-tree stax-test-tree))
      (should (equal (stax-stack-parent-id c1) "root"))
      (should (equal (stax-stack-parent-id c2) (stax-stack-id c1)))
      (should (equal (seq-map #'stax-stack-title
                              (stax-stack-path stax-test-tree (stax-stack-id c2)))
                     '("Root" "Release" "CI"))))))

(ert-deftest stax-model/duplicate-names-and-shared-attention ()
  "Test identical buffer names, repeated memberships, and shared attention."
  (stax-test-with-env
    (let* ((child (stax-create-child-stack stax-test-tree "root" "Review"))
           (buf (stax-test-make-buffer "notes.org" "hello"))
           (e1 (stax-add-entry stax-test-tree "root" "notes.org"
                               :target (list :buffer-name (buffer-name buf))))
           (e2 (stax-add-entry stax-test-tree "root" "notes.org"
                               :target (list :buffer-name "other")))
           (e3 (stax-add-entry stax-test-tree (stax-stack-id child) "notes.org"
                               :target (list :buffer-name (buffer-name buf)))))
      (push buf stax-test-buffers)
      (should-not (equal (stax-entry-id e1) (stax-entry-id e2)))
      (should-not (equal (stax-entry-id e1) (stax-entry-id e3)))
      (setq stax-test-now 1700000500.0)
      (let ((updated (stax-record-attention stax-test-tree buf)))
        (should (equal (seq-map #'stax-entry-id updated)
                       (list (stax-entry-id e1) (stax-entry-id e3))))
        (should (= (stax-entry-last-attended e1) 1700000500.0))
        (should (= (stax-entry-last-attended e3) 1700000500.0))
        (should (= (stax-entry-last-attended e2) 1700000000.0)))
      ;; Removing e1 leaves e3 intact in child stack.
      (stax-remove-entry stax-test-tree (stax-entry-id e1))
      (should-not (stax-get-entry stax-test-tree (stax-entry-id e1)))
      (should (stax-get-entry stax-test-tree (stax-entry-id e3)))
      (should (stax-validate-tree stax-test-tree)))))

(ert-deftest stax-model/entry-only-removal-rejects-stacks ()
  "Verify `stax-remove-entry' rejects stack IDs and unknown IDs."
  (stax-test-with-env
    (let ((child (stax-create-child-stack stax-test-tree "root" "Permanent")))
      (should-error (stax-remove-entry stax-test-tree "root") :type 'user-error)
      (should-error (stax-remove-entry stax-test-tree (stax-stack-id child))
                    :type 'user-error)
      (should-error (stax-remove-entry stax-test-tree "missing-id")
                    :type 'user-error)
      (should (stax-get-stack stax-test-tree (stax-stack-id child))))))

(ert-deftest stax-model/done-status-hides-without-detaching-children ()
  "Verify marking entries `done' hides them by default while preserving children."
  (stax-test-with-env
    (let* ((child (stax-create-child-stack stax-test-tree "root" "Sub"))
           (e1 (stax-add-entry stax-test-tree "root" "buf-a")))
      (stax-set-entry-status stax-test-tree (stax-entry-id e1) 'done)
      (should (null (stax-stack-entries stax-test-tree "root")))
      (should (= 1 (length (stax-stack-entries stax-test-tree "root" t))))
      (should (equal (seq-map #'stax-stack-id (stax-stack-children stax-test-tree "root"))
                     (list (stax-stack-id child)))))))

(ert-deftest stax-model/validate-rejects-malformed-trees ()
  "Verify tree validator catches cycles, orphans, duplicate parents, and collisions."
  (stax-test-with-env
    (let* ((c1 (stax-create-child-stack stax-test-tree "root" "A"))
           (c2 (stax-create-child-stack stax-test-tree (stax-stack-id c1) "B"))
           (e1 (stax-add-entry stax-test-tree "root" "item")))
      ;; Cycle: c2 points back to root as child.
      (setf (stax-stack-child-ids c2) (list "root"))
      (should-error (stax-validate-tree stax-test-tree))
      (setf (stax-stack-child-ids c2) nil)
      (should (stax-validate-tree stax-test-tree))
      ;; Orphan stack unreachable from root.
      (let ((orphan (stax-stack--create :id "orphan" :title "Orphan"
                                        :parent-id "missing" :created-at 1.0)))
        (setf (map-elt (stax-tree-stacks stax-test-tree) "orphan") orphan)
        (should-error (stax-validate-tree stax-test-tree))
        (map-delete (stax-tree-stacks stax-test-tree) "orphan"))
      ;; Duplicate child reference (second parent).
      (push (stax-stack-id c2) (stax-stack-child-ids (stax-get-stack stax-test-tree "root")))
      (should-error (stax-validate-tree stax-test-tree))
      (setf (stax-stack-child-ids (stax-get-stack stax-test-tree "root"))
            (list (stax-stack-id c1)))
      ;; Entry pointing to wrong stack.
      (setf (stax-entry-stack-id e1) (stax-stack-id c1))
      (should-error (stax-validate-tree stax-test-tree)))))

(ert-deftest stax-model/actions-and-entry-reordering ()
  "Verify attaching actions and moving entries up/down within a stack."
  (stax-test-with-env
    (let ((e1 (stax-add-entry stax-test-tree "root" "first"))
          (e2 (stax-add-entry stax-test-tree "root" "second"))
          (e3 (stax-add-entry stax-test-tree "root" "third")))
      (stax-add-entry-action stax-test-tree (stax-entry-id e1) 'annotate "hi")
      (should (equal (stax-entry-actions e1) '((annotate "hi"))))
      (stax-set-entry-actions stax-test-tree (stax-entry-id e1) '((review)))
      (should (equal (stax-entry-actions e1) '((review))))
      ;; Boundary move-up on first item is a no-op.
      (should (equal (stax-move-entry stax-test-tree (stax-entry-id e1) 'up)
                     (list (stax-entry-id e1) (stax-entry-id e2) (stax-entry-id e3))))
      ;; Move e3 up twice to front.
      (stax-move-entry stax-test-tree (stax-entry-id e3) 'up)
      (should (equal (stax-move-entry stax-test-tree (stax-entry-id e3) 'up)
                     (list (stax-entry-id e3) (stax-entry-id e1) (stax-entry-id e2))))
      (should (stax-validate-tree stax-test-tree)))))

(provide 'test-stax-model)
;;; test-stax-model.el ends here
