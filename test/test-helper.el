;;; test-helper.el --- Shared ERT test helpers for stax -*- lexical-binding: t; -*-

;; Author: sam kleinman <sam@tychoish.com>

;;; Commentary:
;; Deterministic fake clock, temporary directories, buffer cleanup, and
;; state reset helpers for stax ERT tests.

;;; Code:

(require 'ert)
(require 'cl-lib)

(let ((root (expand-file-name ".." (file-name-directory
                                    (or load-file-name buffer-file-name)))))
  (add-to-list 'load-path root))

(require 'stax)

(defvar stax-hitl-plan-directory)
(defvar hitl-plan-directory)
(defvar hitl-plan--store)

(defmacro stax-test-with-env (&rest body)
  "Run BODY with isolated stax state, temp dir, fake clock, and fake alerts.
Binds `stax-test-dir', `stax-test-now', `stax-test-alerts',
`stax-test-activity', and `stax-test-tree'."
  (declare (indent 0))
  `(let* ((stax-test-dir (make-temp-file "stax-test-" t))
          (stax-test-now 1700000000.0)
          (stax-test-alerts nil)
          (stax-test-activity 'active)
          (stax-test-buffers nil)
          (stax-state-file (expand-file-name "state.eld" stax-test-dir))
          (stax-hitl-plan-directory (expand-file-name "plans/" stax-test-dir))
          (hitl-plan-directory stax-hitl-plan-directory)
          (hitl-plan--store (make-hash-table :test #'equal))
          (stax-auto-persist nil)
          (stax-current-stack-id nil)
          (stax-clock-function (lambda () stax-test-now))
          (stax-activity-provider-function (lambda () stax-test-activity))
          (stax-notify-function
           (lambda (entry reason message &rest props)
             (push (list :entry-id (stax-entry-id entry)
                         :reason reason
                         :message message
                         :props props)
                   stax-test-alerts)))
          (stax-test-tree (stax-create-tree "Root" stax-test-now)))
     (stax-reset-state stax-test-tree)
     (unwind-protect
         (progn ,@body)
       (when stax-mode
         (stax-mode -1))
       (stax-disable-adapters)
       (stax-disable-reminders)
       (stax-reset-state nil)
       (when (get-buffer stax-dashboard-buffer-name)
         (kill-buffer stax-dashboard-buffer-name))
       (seq-do (lambda (buf)
                 (when (buffer-live-p buf)
                   (with-current-buffer buf
                     (set-buffer-modified-p nil))
                   (kill-buffer buf)))
               stax-test-buffers)
       (delete-directory stax-test-dir t))))

(defun stax-test-make-buffer (name &optional content file-path)
  "Create a temporary buffer NAME with CONTENT, optionally visiting FILE-PATH."
  (let ((buf (if file-path
                 (find-file-noselect file-path)
               (generate-new-buffer name))))
    (with-current-buffer buf
      (when (and content (not file-path))
        (insert content)))
    buf))

(provide 'test-helper)
;;; test-helper.el ends here
