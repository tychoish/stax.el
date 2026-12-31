;;; test-stax-ui.el --- Dashboard and ACR picker tests for stax -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(add-to-list 'load-path (file-name-directory (or load-file-name buffer-file-name)))
(require 'test-helper)

(defvar popper-display-control)
(defvar popper-reference-buffers)
(defvar popper-open-popup-alist)
(defvar popper-buried-popup-alist)
(defvar popper-mode)
(declare-function popper-mode "popper" (&optional arg))
(declare-function popper--update-popups "popper" ())
(declare-function popper-toggle "popper" (&optional arg))
(declare-function popper-cycle "popper" (&optional num))

(ert-deftest stax-ui/picker-disambiguates-duplicates-and-navigates ()
  "Verify ACR picker handles duplicate names and child stack navigation."
  (stax-test-with-env
    (let* ((e1 (stax-add-entry stax-test-tree "root" "notes.org"
                               :annotation "first"))
           (e2 (stax-add-entry stax-test-tree "root" "notes.org"
                               :annotation "second"))
           (child (stax-create-child-stack stax-test-tree "root" "Release"))
           (e3 (stax-add-entry stax-test-tree (stax-stack-id child) "deploy.sh"
                               :annotation "run script"))
           (triples (stax-ui--build-pick-candidates stax-test-tree "root" t))
           (keys (seq-map #'car triples)))
      ;; Duplicate names are disambiguated while preserving exact entry IDs.
      (should (= (length keys) (length (seq-uniq keys))))
      (should (equal (cddr (nth 0 triples)) (list :entry (stax-entry-id e1))))
      (should (equal (cddr (nth 1 triples)) (list :entry (stax-entry-id e2))))
      ;; Simulated pick navigating into child stack and selecting e3.
      (let ((steps (list (format "> %s" (stax-stack-title child))
                         "deploy.sh"))
            (stax-use-unicode-icons nil))
        (cl-letf (((symbol-function 'completing-read)
                   (lambda (&rest _args) (pop steps))))
          (should (equal (stax-ui-pick-entry-id stax-test-tree "root")
                         (stax-entry-id e3)))
          (should (equal stax-current-stack-id (stax-stack-id child))))))))

(ert-deftest stax-ui/dashboard-rendering-text-fallback-and-actions ()
  "Verify dashboard rendering in ASCII mode and keyboard interactions."
  (stax-test-with-env
    (let* ((stax-use-unicode-icons nil)
           (buf-target (stax-test-make-buffer "work.el" "hello"))
           (child (stax-create-child-stack stax-test-tree "root" "Docs"))
           (e1 (stax-add-entry stax-test-tree "root" "work.el"
                               :annotation "fix bug"
                               :target (stax-capture-target buf-target)))
           (e2 (stax-add-entry stax-test-tree (stax-stack-id child) "readme.org"
                               :status 'finished)))
      (push buf-target stax-test-buffers)
      (let ((dbuf (stax-dashboard-refresh)))
        (with-current-buffer dbuf
          (should (derived-mode-p 'stax-dashboard-mode))
          (should (string-match-p "work.el" (buffer-string)))
          (should (string-match-p "\\[ok\\] finished" (buffer-string)))
          (should (string-match-p "fix bug" (buffer-string)))
          ;; Attempting to remove a stack line errors cleanly.
          (goto-char (point-min))
          (search-forward "Docs")
          (beginning-of-line)
          (should-error (stax-dashboard-remove) :type 'user-error)
          ;; Annotate entry at point.
          (goto-char (point-min))
          (search-forward "work.el")
          (beginning-of-line)
          (cl-letf (((symbol-function 'read-string)
                     (lambda (&rest _args) "updated note")))
            (stax-dashboard-annotate))
          (should (equal (stax-entry-annotation e1) "updated note"))
          ;; Remove entry e2 via dashboard.
          (goto-char (point-min))
          (search-forward "readme.org")
          (beginning-of-line)
          (stax-dashboard-remove)
          (should-not (stax-get-entry stax-test-tree (stax-entry-id e2)))
          (should (stax-get-stack stax-test-tree (stax-stack-id child))))))))

(ert-deftest stax-ui/dashboard-collapse-done-child-and-select ()
  "Verify collapse, done toggle, child creation, up-stack, and select stack."
  (stax-test-with-env
    (let* ((buf (stax-test-make-buffer "alpha.el" "alpha"))
           (e1 (stax-add-entry stax-test-tree "root" "alpha.el"
                               :target (stax-capture-target buf)))
           (dbuf (stax-dashboard-refresh)))
      (push buf stax-test-buffers)
      (with-current-buffer dbuf
        (goto-char (point-min))
        (search-forward "alpha.el")
        (beginning-of-line)
        ;; Toggle done hides entry from default view.
        (stax-dashboard-toggle-done)
        (should (eq (stax-entry-status e1) 'done))
        (should-not (string-match-p "alpha.el" (buffer-string)))
        ;; Create child stack and move up back to root.
        (cl-letf (((symbol-function 'read-string)
                   (lambda (&rest _args) "Substack")))
          (stax-dashboard-create-child))
        (should-not (equal stax-current-stack-id "root"))
        (stax-dashboard-up-stack)
        (should (equal stax-current-stack-id "root"))
        ;; Toggle collapse hides child stack line.
        (goto-char (point-min))
        (search-forward "Root" nil nil 2)
        (beginning-of-line)
        (stax-dashboard-toggle-collapse)
        (should-not (string-match-p "Substack" (buffer-string)))
        ;; Select stack via mocked completing-read.
        (cl-letf (((symbol-function 'completing-read)
                   (lambda (&rest _args) "Root / Substack")))
          (stax-ui-select-stack stax-test-tree))
        (should (equal (stax-stack-title
                        (stax-get-stack stax-test-tree stax-current-stack-id))
                       "Substack"))
        ;; Side-window display returns a window cleanly.
        (save-window-excursion
          (let ((stax-dashboard-use-side-window nil))
            (should (windowp (stax-ui-show-dashboard)))))))))

(ert-deftest stax-ui/dashboard-activate-snooze-reminder-and-export ()
  "Verify dashboard activate, snooze, configure-reminder, and export."
  (stax-test-with-env
    (let* ((buf (stax-test-make-buffer "beta.el" "beta"))
           (cap (expand-file-name "dash-cap.org" stax-test-dir))
           (e1 (stax-add-entry stax-test-tree "root" "beta.el"
                               :target (stax-capture-target buf)))
           (dbuf (stax-dashboard-refresh)))
      (push buf stax-test-buffers)
      (with-temp-file cap (insert ""))
      (with-current-buffer dbuf
        (goto-char (point-min))
        (search-forward "beta.el")
        (beginning-of-line)
        (cl-letf (((symbol-function 'read-number)
                   (lambda (&rest _args) 15))
                  ((symbol-function 'completing-read)
                   (lambda (&rest _args) "cadence")))
          (stax-dashboard-snooze)
          (should (plist-get (stax-entry-reminder e1) :snoozed-until))
          (stax-dashboard-configure-reminder)
          (should (= (plist-get (stax-entry-reminder e1) :cadence) 900)))
        (let ((stax-export-target-spec (list 'file cap)))
          (save-window-excursion
            (stax-dashboard-export)
            (org-capture-finalize)))
        (should (string-match-p "beta.el"
                                (with-temp-buffer
                                  (insert-file-contents cap)
                                  (buffer-string))))
        (save-window-excursion
          (stax-dashboard-activate)
          (should (eq (current-buffer) buf)))))))

(ert-deftest stax-ui/pick-anywhere-rebind-reorder-and-dispatch-keys ()
  "Verify cross-stack pick, rebind, reorder, show-done toggle, and dispatch."
  (stax-test-with-env
    (let* ((b1 (stax-test-make-buffer "one.el" "1"))
           (b2 (stax-test-make-buffer "two.el" "2"))
           (child (stax-create-child-stack stax-test-tree "root" "Sub"))
           (e1 (stax-add-entry stax-test-tree "root" "one.el"
                               :target (stax-capture-target b1)))
           (e2 (stax-add-entry stax-test-tree (stax-stack-id child) "two.el"
                               :target (stax-capture-target b2)))
           (hitl-plan-directory (expand-file-name "plans/" stax-test-dir)))
      (push b1 stax-test-buffers)
      (push b2 stax-test-buffers)
      ;; Pick anywhere across stacks.
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (&rest _args) "two.el")))
        (should (equal (stax-ui-pick-anywhere stax-test-tree)
                       (stax-entry-id e2))))
      ;; Reorder, toggle show-done, rebind, and export HITL from dashboard.
      (let ((e3 (stax-add-entry stax-test-tree "root" "three.el"
                                :target (list :buffer-name "dead" :ephemeral t)
                                :status 'done))
            (dbuf (stax-dashboard-refresh)))
        (with-current-buffer dbuf
          (stax-dashboard-toggle-show-done)
          (should stax-dashboard-show-done)
          (should (string-match-p "three.el" (buffer-string)))
          (goto-char (point-min))
          (search-forward "three.el")
          (beginning-of-line)
          (stax-dashboard-move-up)
          (should (equal (car (stax-stack-entry-ids
                               (stax-get-stack stax-test-tree "root")))
                         (stax-entry-id e3)))
          (stax-dashboard-move-down)
          (goto-char (point-min))
          (search-forward "three.el")
          (beginning-of-line)
          (cl-letf (((symbol-function 'completing-read)
                     (lambda (&rest _args) "two.el")))
            (stax-dashboard-rebind))
          (should (equal (stax-entry-label e3) "two.el"))
          (save-window-excursion
            (let ((plan (stax-dashboard-export-hitl)))
              (should (hitl-plan-p plan))))
          (stax-dashboard-toggle-show-done))
        ;; Verify transient command is defined and has unique suffix keys
        ;; across both transient v1 (Emacs 30) and v2 (Emacs 31+) layouts.
        (should (get 'stax-dispatch 'transient--layout))
        (cl-labels ((collect-keys (node)
                      (cond
                       ((vectorp node)
                        (seq-mapcat #'collect-keys (append node nil)))
                       ((and (consp node) (eq (car node) 'transient-suffix))
                        (list (plist-get (cdr node) :key)))
                       ((and (consp node)
                             (or (null (car node)) (integerp (car node)))
                             (consp (cdr node))
                             (eq (cadr node) 'transient-suffix))
                        (let ((props (if (and (consp (cddr node))
                                              (listp (caddr node)))
                                         (caddr node)
                                       (cddr node))))
                          (list (plist-get props :key))))
                       ((proper-list-p node)
                        (seq-mapcat #'collect-keys node))
                       (t nil))))
          (let ((keys (collect-keys (get 'stax-dispatch 'transient--layout)))
                (v1-sample '([1 transient-columns nil
                                ([1 transient-column (:description "G")
                                    ((1 transient-suffix (:key "a" :command foo))
                                     (1 transient-suffix (:key "b" :command bar)))])])))
            (should (= (length keys) 24))
            (should (= (length keys) (length (seq-uniq keys))))
            (should (member "l" keys))
            (should (member "o" keys))
            (should (member "x" keys))
            (should (member ";" keys))
            (should (member "," keys))
            (should-not (seq-some (lambda (k)
                                    (and (stringp k) (= (length k) 1)
                                         (>= (aref k 0) ?A) (<= (aref k 0) ?Z)))
                                  keys))
            (should (equal (collect-keys v1-sample) '("a" "b")))))
        (ignore e1)))))

(ert-deftest stax-ui/dashboard-side-toggle-and-set ()
  "Verify toggling and setting dashboard side, keybinding, and redisplay."
  (stax-test-with-env
    (let ((stax-dashboard-use-side-window t)
          (stax-dashboard-side 'right)
          (buf (stax-test-make-buffer "side.el" "side")))
      (push buf stax-test-buffers)
      (should (eq (keymap-lookup stax-dashboard-mode-map "l")
                  #'stax-dashboard-toggle-side))
      ;; Toggling when not visible flips side without displaying.
      (stax-dashboard-toggle-side)
      (should (eq stax-dashboard-side 'left))
      (should-not (get-buffer-window stax-dashboard-buffer-name t))
      (stax-dashboard-toggle-side)
      (should (eq stax-dashboard-side 'right))
      ;; Invalid side errors cleanly.
      (should-error (stax-dashboard-set-side 'middle) :type 'user-error)
      (save-window-excursion
        (delete-other-windows)
        (switch-to-buffer buf)
        (let* ((main-win (selected-window))
               (right-win (stax-ui-show-dashboard)))
          (should (window-live-p right-win))
          (should (eq (window-parameter right-win 'window-side) 'right))
          (should (eq (selected-window) main-win))
          ;; Toggling from outside keeps focus on main-win and moves pane left.
          (stax-dashboard-toggle-side)
          (let ((left-win (get-buffer-window stax-dashboard-buffer-name t)))
            (should-not (window-live-p right-win))
            (should (window-live-p left-win))
            (should (eq stax-dashboard-side 'left))
            (should (eq (window-parameter left-win 'window-side) 'left))
            (should (= (car (window-edges left-win)) 0))
            (should (eq (selected-window) main-win))
            ;; Toggling from inside *stax* preserves focus in the new window.
            (select-window left-win)
            (cl-letf (((symbol-function 'completing-read)
                       (lambda (&rest _args) "right")))
              (call-interactively #'stax-dashboard-set-side))
            (let ((new-right (get-buffer-window stax-dashboard-buffer-name t)))
              (should-not (window-live-p left-win))
              (should (window-live-p new-right))
              (should (eq stax-dashboard-side 'right))
              (should (eq (window-parameter new-right 'window-side) 'right))
              (should (eq (selected-window) new-right)))))))))

(ert-deftest stax-ui/dashboard-hide-mode-line ()
  "Verify `stax-dashboard-hide-mode-line' hides and restores the mode line."
  (stax-test-with-env
    (let ((stax-dashboard-hide-mode-line t)
          (stax-dashboard-use-side-window nil))
      (save-window-excursion
        (let ((dbuf (stax-dashboard-refresh)))
          (with-current-buffer dbuf
            (should (local-variable-p 'mode-line-format))
            (should (null mode-line-format)))
          (setq stax-dashboard-hide-mode-line nil)
          (stax-ui-show-dashboard)
          (with-current-buffer dbuf
            (should-not (null mode-line-format))
            (should (equal mode-line-format (default-value 'mode-line-format))))
          (setq stax-dashboard-hide-mode-line t)
          (stax-dashboard-refresh)
          (with-current-buffer dbuf
            (should (local-variable-p 'mode-line-format))
            (should (null mode-line-format))))))))

(defun stax-test--transient-pairs (node)
  "Collect `(KEY . COMMAND)' pairs from a transient layout NODE."
  (cond
   ((vectorp node)
    (seq-mapcat #'stax-test--transient-pairs (append node nil)))
   ((and (consp node) (eq (car node) 'transient-suffix))
    (list (cons (plist-get (cdr node) :key)
                (plist-get (cdr node) :command))))
   ((and (consp node)
         (or (null (car node)) (integerp (car node)))
         (consp (cdr node))
         (eq (cadr node) 'transient-suffix))
    (let ((props (if (and (consp (cddr node)) (listp (caddr node)))
                     (caddr node)
                   (cddr node))))
      (list (cons (plist-get props :key)
                  (plist-get props :command)))))
   ((proper-list-p node)
    (seq-mapcat #'stax-test--transient-pairs node))
   (t nil)))

(ert-deftest stax-ui/extended-command-and-focus-dashboard ()
  "Verify ACR extended command dispatch and default keyboard reachability."
  (stax-test-with-env
    (should-not (default-value 'stax-dashboard-no-other-window))
    (should (eq (symbol-function 'execute-extended-stax-command)
                'stax-execute-extended-command))
    (should (eq (keymap-lookup stax-dashboard-mode-map "x")
                #'stax-execute-extended-command))
    ;; Guardrail: every command in global/plan keymaps is represented in the
    ;; ACR catalog, and transient dispatch menus mirror their command maps.
    (let ((catalog-cmds (seq-map #'cadr stax-ui--extended-commands)))
      (dolist (map (list stax-command-map stax-plan-command-map))
        (map-keymap
         (lambda (_event def)
           (when (and (symbolp def)
                      (not (eq def 'stax-execute-extended-command)))
             (should (memq def catalog-cmds))))
         map)))
    (should (eq (keymap-lookup stax-dashboard-mode-map "i")
                #'stax-dashboard-annotate))
    (should (eq (keymap-lookup stax-dashboard-mode-map "t")
                #'stax-dashboard-enqueue-asq))
    (dolist (spec `((stax-dispatch . ,stax-command-map)
                    (stax-plan-dispatch . ,stax-plan-command-map)))
      (let* ((pairs (stax-test--transient-pairs
                     (get (car spec) 'transient--layout)))
             (keys (seq-map #'car pairs)))
        (should (= (length keys) (length (seq-uniq keys))))
        (should-not (seq-some (lambda (k)
                                (and (stringp k) (= (length k) 1)
                                     (>= (aref k 0) ?A) (<= (aref k 0) ?Z)))
                              keys))
        (dolist (pair pairs)
          (let ((map-def (keymap-lookup (cdr spec) (car pair))))
            (when (symbolp map-def)
              (should (eq (cdr pair) map-def)))))))
    (let ((called nil))
      (cl-letf (((symbol-function 'annotated-completing-read)
                 (lambda (table &rest _args)
                   (should (assoc "toggle-dashboard" table))
                   (should (assoc "focus-dashboard" table))
                   (should (assoc "plan-park-for-review" table))
                   "focus-dashboard"))
                ((symbol-function 'stax-focus-dashboard)
                 (lambda () (interactive) (setq called t))))
        (stax-execute-extended-command)
        (should called)))
    (let ((stax-dashboard-use-side-window t)
          (stax-dashboard-side 'right)
          (b1 (stax-test-make-buffer "acc1.el" "1")))
      (push b1 stax-test-buffers)
      (save-window-excursion
        (delete-other-windows)
        (switch-to-buffer b1)
        (let ((w1 (selected-window))
              (dash-win (stax-ui-show-dashboard)))
          (should-not (window-parameter dash-win 'no-other-window))
          (other-window 1)
          (should (eq (selected-window) dash-win))
          (other-window 1)
          (should (eq (selected-window) w1))
          (stax-focus-dashboard)
          (should (eq (selected-window) dash-win)))))))

(ert-deftest stax-ui/dashboard-no-other-window ()
  "Verify `other-window' skips `*stax*' and reused windows update parameter."
  (stax-test-with-env
    (let ((stax-dashboard-use-side-window t)
          (stax-dashboard-side 'right)
          (stax-dashboard-no-other-window t)
          (b1 (stax-test-make-buffer "w1.el" "1"))
          (b2 (stax-test-make-buffer "w2.el" "2")))
      (push b1 stax-test-buffers)
      (push b2 stax-test-buffers)
      (save-window-excursion
        (delete-other-windows)
        (switch-to-buffer b1)
        (let ((w1 (selected-window))
              (w2 (split-window-below)))
          (set-window-buffer w2 b2)
          (select-window w1)
          (let ((side-win (stax-ui-show-dashboard)))
            (should (eq (window-parameter side-win 'no-other-window) t))
            ;; `other-window' cycles between w1 and w2, skipping side-win.
            (other-window 1)
            (should (eq (selected-window) w2))
            (other-window 1)
            (should (eq (selected-window) w1))
            ;; Reusing side-win with option nil clears the parameter.
            (setq stax-dashboard-no-other-window nil)
            (let ((reused (stax-ui-show-dashboard)))
              (should (eq reused side-win))
              (should-not (window-parameter reused 'no-other-window))
              (other-window 1)
              (should (eq (selected-window) w2))
              (other-window 1)
              (should (eq (selected-window) reused))
              ;; Reusing again with option t re-applies `no-other-window'.
              (select-window w1)
              (setq stax-dashboard-no-other-window t)
              (should (eq (stax-ui-show-dashboard) side-win))
              (should (eq (window-parameter side-win 'no-other-window) t))
              (other-window 1)
              (should (eq (selected-window) w2))
              (other-window 1)
              (should (eq (selected-window) w1)))))))))

(ert-deftest stax-ui/dashboard-auto-hide ()
  "Verify dashboard auto-hide timer scheduling, selection guard, and cleanup."
  (stax-test-with-env
    (let ((stax-dashboard-use-side-window t)
          (stax-dashboard-side 'right)
          (stax-dashboard-auto-hide-delay 10)
          (buf (stax-test-make-buffer "auto.el" "auto")))
      (push buf stax-test-buffers)
      (save-window-excursion
        (delete-other-windows)
        (switch-to-buffer buf)
        (let* ((main-win (selected-window))
               (dash-win (stax-ui-show-dashboard))
               (t1 stax-ui--auto-hide-timer))
          (should (window-live-p dash-win))
          (should (timerp t1))
          (should (memq t1 timer-list))
          ;; Re-displaying resets the existing timer cleanly.
          (stax-ui-show-dashboard)
          (let ((t2 stax-ui--auto-hide-timer))
            (should (timerp t2))
            (should-not (eq t1 t2))
            (should-not (memq t1 timer-list))
            (should (memq t2 timer-list)))
          ;; When *stax* IS selected, timer callback re-arms instead of closing.
          (select-window dash-win)
          (let ((prev stax-ui--auto-hide-timer))
            (stax-ui--auto-hide-now)
            (should (window-live-p dash-win))
            (should (timerp stax-ui--auto-hide-timer))
            (should-not (eq prev stax-ui--auto-hide-timer))
            (should (memq stax-ui--auto-hide-timer timer-list)))
          ;; Once unselected, firing deletes the dashboard window.
          (select-window main-win)
          (let ((armed stax-ui--auto-hide-timer))
            (stax-ui--auto-hide-now)
            (should-not (window-live-p dash-win))
            (should-not (get-buffer-window stax-dashboard-buffer-name t))
            (should-not stax-ui--auto-hide-timer)
            (should-not (memq armed timer-list)))
          ;; Real short timer fires and hides unselected dashboard.
          (let ((stax-dashboard-auto-hide-delay 0.02))
            (let ((short-win (stax-ui-show-dashboard)))
              (should (window-live-p short-win))
              (let ((deadline (+ (float-time) 1.0)))
                (while (and (window-live-p short-win)
                            (< (float-time) deadline))
                  (sleep-for 0.02)))
              (should-not (window-live-p short-win))
              (should-not stax-ui--auto-hide-timer)))
          ;; Disabling auto-hide cancels any pending timer.
          (let ((old stax-ui--auto-hide-timer))
            (should-not old))
          (let ((stax-dashboard-auto-hide-delay nil))
            (stax-ui-show-dashboard)
            (should-not stax-ui--auto-hide-timer))
          ;; Killing *stax* buffer cancels pending timer.
          (stax-ui-show-dashboard)
          (let ((kill-timer stax-ui--auto-hide-timer))
            (should (memq kill-timer timer-list))
            (kill-buffer stax-dashboard-buffer-name)
            (should-not stax-ui--auto-hide-timer)
            (should-not (memq kill-timer timer-list)))
          ;; Disabling `stax-mode' cancels pending timer.
          (stax-mode 1)
          (stax-ui-show-dashboard)
          (let ((mode-timer stax-ui--auto-hide-timer))
            (should (memq mode-timer timer-list))
            (stax-mode -1)
            (should-not stax-ui--auto-hide-timer)
            (should-not (memq mode-timer timer-list))))))))

(ert-deftest stax-ui/popper-display-control-contract ()
  "Verify `stax' keeps side-window placement with `popper-display-control' nil."
  (stax-test-with-env
    (let ((stax-dashboard-use-side-window t)
          (stax-dashboard-side 'right)
          (stax-dashboard-no-other-window t)
          (stax-dashboard-hide-mode-line t)
          (stax-dashboard-auto-hide-delay nil)
          (buf (stax-test-make-buffer "pop.el" "pop")))
      (push buf stax-test-buffers)
      ;; Baseline contract: a nil-returning `display-buffer-alist' predicate
      ;; lets `stax-ui-show-dashboard' keep side-window + `no-other-window'.
      (save-window-excursion
        (delete-other-windows)
        (switch-to-buffer buf)
        (let ((display-buffer-alist
               (cons (list (lambda (_b &optional _a) nil)
                           (list #'display-buffer-at-bottom))
                     display-buffer-alist)))
          (let ((win (stax-ui-show-dashboard)))
            (should (eq (window-parameter win 'window-side) 'right))
            (should (eq (window-parameter win 'no-other-window) t))
            (should-not (buffer-local-value 'mode-line-format
                                            (get-buffer stax-dashboard-buffer-name))))))
      ;; Full integration when `popper' is installed.
      (if (not (locate-library "popper"))
          (message "stax-ui test: popper unavailable; skipping live popper checks")
        (require 'popper)
        (let ((was-popper (bound-and-true-p popper-mode))
              (popper-display-control nil)
              (popper-reference-buffers '(stax-dashboard-mode)))
          (unwind-protect
              (save-window-excursion
                (delete-other-windows)
                (switch-to-buffer buf)
                (when was-popper
                  (popper-mode -1))
                (popper-mode 1)
                (let ((win (stax-ui-show-dashboard)))
                  (popper--update-popups)
                  (should (eq (window-parameter win 'window-side) 'right))
                  (should (eq (window-parameter win 'no-other-window) t))
                  (should-not (buffer-local-value 'mode-line-format
                                                  (get-buffer stax-dashboard-buffer-name)))
                  (should (rassq (get-buffer stax-dashboard-buffer-name)
                                 popper-open-popup-alist))
                  ;; `popper-toggle' hides *stax* into `popper-buried-popup-alist'.
                  (popper-toggle)
                  (should-not (window-live-p win))
                  (should-not (rassq (get-buffer stax-dashboard-buffer-name)
                                     popper-open-popup-alist))
                  (should (seq-some
                           (lambda (grp)
                             (rassq (get-buffer stax-dashboard-buffer-name) (cdr grp)))
                           popper-buried-popup-alist))
                  ;; `popper-cycle' restores *stax* from buried popups.
                  (popper-cycle)
                  (popper--update-popups)
                  (should (rassq (get-buffer stax-dashboard-buffer-name)
                                 popper-open-popup-alist))))
            (when (bound-and-true-p popper-mode)
              (popper-mode -1))
            (when was-popper
              (popper-mode 1))))))))

(provide 'test-stax-ui)
;;; test-stax-ui.el ends here
