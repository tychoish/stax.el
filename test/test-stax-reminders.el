;;; test-stax-reminders.el --- Attention and reminder policy tests -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(add-to-list 'load-path (file-name-directory (or load-file-name buffer-file-name)))
(require 'test-helper)

(ert-deftest stax-reminders/cadence-inactivity-completed-and-coalescing ()
  "Verify reminder triggers, coalescing, rate-limiting, snooze, and removal."
  (stax-test-with-env
    (let ((e1 (stax-add-entry stax-test-tree "root" "long-task"
                              :annotation "check progress")))
      (stax-configure-entry-reminder
       stax-test-tree (stax-entry-id e1)
       :cadence 300 :inactivity 600)
      ;; Not due yet at t+100.
      (setq stax-test-now 1700000100.0)
      (should-not (stax-evaluate-reminders stax-test-tree))
      ;; At t+650, both inactivity and cadence are due -> coalesced into 1 alert.
      (setq stax-test-now 1700000650.0)
      (let ((res (stax-evaluate-reminders stax-test-tree)))
        (should (= 1 (length res)))
        (should (= 1 (length stax-test-alerts)))
        (should (equal (plist-get (car res) :reasons) '(inactivity cadence))))
      ;; Immediate re-evaluation is rate-limited.
      (setq stax-test-now 1700000700.0)
      (should-not (stax-evaluate-reminders stax-test-tree))
      ;; Snoozing prevents firing even past repeat interval.
      (stax-snooze-entry stax-test-tree (stax-entry-id e1) 2000 stax-test-now)
      (setq stax-test-now 1700002000.0)
      (should-not (stax-evaluate-reminders stax-test-tree))
      ;; Completed-but-retained reminder fires after snooze expires.
      (stax-set-entry-status stax-test-tree (stax-entry-id e1) 'failed
                             "exit 1" 1700002500.0)
      (stax-configure-entry-reminder stax-test-tree (stax-entry-id e1)
                                     :completed 120)
      (setq stax-test-now 1700003000.0)
      (let ((res (stax-evaluate-reminders stax-test-tree)))
        (should (= 1 (length res)))
        (should (memq 'completed (plist-get (car res) :reasons))))
      ;; Removal stops all future alerts.
      (stax-remove-entry stax-test-tree (stax-entry-id e1))
      (setq stax-test-now 1700010000.0)
      (should-not (stax-evaluate-reminders stax-test-tree)))))

(ert-deftest stax-reminders/unknown-signal-and-wake-burst-suppression ()
  "Verify unknown activity does not break reminders and wake coalesces bursts."
  (stax-test-with-env
    (let ((e1 (stax-add-entry stax-test-tree "root" "buf-1"))
          (e2 (stax-add-entry stax-test-tree "root" "buf-2")))
      (stax-configure-entry-reminder stax-test-tree (stax-entry-id e1) :inactivity 60)
      (stax-configure-entry-reminder stax-test-tree (stax-entry-id e2) :inactivity 60)
      ;; Unknown system activity neither fakes active nor suppresses due alerts.
      (setq stax-test-activity 'unknown)
      (setq stax-test-now 1700000100.0)
      (should (= 2 (length (stax-evaluate-reminders stax-test-tree))))
      ;; Sleep suppresses alerts; wake after clock jump sends 1 summary.
      (setq stax-test-alerts nil)
      (stax-on-sleep)
      (setq stax-test-activity 'asleep)
      (setq stax-test-now 1700002000.0)
      (should-not (stax-evaluate-reminders stax-test-tree))
      (setq stax-test-activity 'active)
      (let ((stax--reminders-active t))
        (stax-on-wake))
      (should (= 1 (length stax-test-alerts)))
      (should (eq (plist-get (car stax-test-alerts) :reason) 'wake-summary)))))

(ert-deftest stax-reminders/quiet-hours-and-teardown ()
  "Verify quiet hours suppress alerts and teardown removes timers and hooks."
  (stax-test-with-env
    (let ((e1 (stax-add-entry stax-test-tree "root" "quiet-task")))
      (stax-configure-entry-reminder stax-test-tree (stax-entry-id e1) :cadence 60)
      (setq stax-test-now 1700000200.0)
      (let ((stax-quiet-predicate (lambda () t)))
        (should-not (stax-evaluate-reminders stax-test-tree)))
      ;; Numeric quiet hours (normal and midnight-wrapping).
      (let ((stax-quiet-hours '(0 . 23)))
        (should (stax-quiet-p 1700000000.0)))
      (let ((stax-quiet-hours '(22 . 6)))
        (should (stax-quiet-p (encode-time 0 0 23 1 1 2025)))
        (should-not (stax-quiet-p (encode-time 0 0 12 1 1 2025))))
      ;; Explicit disable stops reminders.
      (stax-disable-entry-reminder stax-test-tree (stax-entry-id e1) t)
      (should-not (stax-evaluate-reminders stax-test-tree))
      (stax-enable-reminders)
      (should stax--reminders-active)
      (should stax--reminder-timer)
      (should (memq #'stax--on-window-selection-change
                    window-selection-change-functions))
      ;; Background with-current-buffer must NOT update last-attended.
      (let ((bg (stax-test-make-buffer "bg-buf" "bg"))
            (e-bg (stax-add-entry stax-test-tree "root" "bg-buf"
                                  :target (list :buffer-name "bg-buf"))))
        (push bg stax-test-buffers)
        (setq stax-test-now 1700000900.0)
        (with-current-buffer bg
          (insert "background output"))
        (should (= (stax-entry-last-attended e-bg) 1700000200.0)))
      (stax-disable-reminders)
      (should-not stax--reminders-active)
      (should-not stax--reminder-timer)
      (should-not (memq #'stax--on-window-selection-change
                        window-selection-change-functions)))))

(defvar sprite-system-before-sleep-hook nil)
(defvar sprite-system-after-sleep-hook nil)

(ert-deftest stax-reminders/window-attention-and-sprite-hooks ()
  "Verify selected-window attention, location sync, and sprite teardown."
  (stax-test-with-env
    (let* ((file (expand-file-name "tracked.txt" stax-test-dir))
           (_ (with-temp-file file (insert "0123456789\n")))
           (b1 (find-file-noselect file))
           (b2 (stax-test-make-buffer "second-buf" "two"))
           (e1 (with-current-buffer b1
                 (goto-char 2)
                 (stax-add-entry stax-test-tree "root" "tracked.txt"
                                 :target (stax-capture-target b1))))
           (added-idle nil)
           (removed-idle nil)
           (sprite-system-before-sleep-hook nil)
           (sprite-system-after-sleep-hook nil))
      (push b1 stax-test-buffers)
      (push b2 stax-test-buffers)
      (cl-letf (((symbol-function 'featurep)
                 (let ((orig (symbol-function 'featurep)))
                   (lambda (feat &optional sub)
                     (if (eq feat 'sprite-system)
                         t
                       (funcall orig feat sub)))))
                ((symbol-function 'sprite-system-add-on-idle)
                 (lambda (fn) (push fn added-idle)))
                ((symbol-function 'sprite-system-remove-on-idle)
                 (lambda (fn) (push fn removed-idle))))
        (stax-enable-reminders)
        (should (equal added-idle (list #'stax--on-sprite-idle)))
        (should (memq #'stax-on-sleep sprite-system-before-sleep-hook))
        (should (memq #'stax-on-wake sprite-system-after-sleep-hook))
        ;; Visiting b1 then leaving to b2 updates attention and saved point.
        (setq stax-test-now 1700000400.0)
        (with-current-buffer b1 (goto-char 7))
        (stax--record-window-buffer-attention b1)
        (should (= (stax-entry-last-attended e1) 1700000400.0))
        (stax--record-window-buffer-attention b2)
        (should (= (plist-get (stax-entry-target e1) :point) 7))
        (stax-disable-reminders)
        (should (equal removed-idle (list #'stax--on-sprite-idle)))
        (should-not (memq #'stax-on-sleep sprite-system-before-sleep-hook))
        (should-not (memq #'stax-on-wake sprite-system-after-sleep-hook))))))

(ert-deftest stax-reminders/alert-metadata-throttle-and-kill-emacs ()
  "Verify alert `:id'/`:buffer'/`:mode', attention save threshold, and exit flush."
  (stax-test-with-env
    (let* ((buf (stax-test-make-buffer "alerted.el" "code"))
           (b2 (stax-test-make-buffer "other.el" "other"))
           (captured-alert nil)
           (e1 (with-current-buffer buf
                 (emacs-lisp-mode)
                 (stax-add-entry stax-test-tree "root" "alerted.el"
                                 :target (stax-capture-target buf)))))
      (push buf stax-test-buffers)
      (push b2 stax-test-buffers)
      ;; Verify default notify passes :id, :buffer, and :mode to `alert'.
      (cl-letf (((symbol-function 'alert)
                 (lambda (msg &rest args)
                   (setq captured-alert (cons msg args)))))
        (stax--default-notify e1 'inactivity "check alerted.el" :title "stax")
        (should (equal (plist-get (cdr captured-alert) :id) (stax-entry-id e1)))
        (should (eq (plist-get (cdr captured-alert) :buffer) buf))
        (should (eq (plist-get (cdr captured-alert) :mode) 'emacs-lisp-mode)))
      ;; Attention save throttling avoids setting dirty under threshold.
      (let ((stax-attention-save-threshold 60)
            (stax--last-selected-buffer nil))
        (setq stax--dirty nil)
        (setq stax-test-now 1700000010.0)
        (stax--record-window-buffer-attention buf)
        (should-not stax--dirty)
        ;; Past threshold sets dirty.
        (setq stax-test-now 1700000100.0)
        (stax--record-window-buffer-attention buf)
        (should stax--dirty))
      ;; Real window selection hooks update attention and flush on kill-emacs.
      (stax-enable-reminders)
      (should (memq #'stax--on-kill-emacs kill-emacs-hook))
      (setq stax-test-now 1700000300.0)
      (save-window-excursion
        (let ((w1 (selected-window))
              (w2 (split-window)))
          (set-window-buffer w1 b2)
          (set-window-buffer w2 buf)
          (select-window w2)
          (stax--on-window-selection-change (selected-frame))))
      (should (= (stax-entry-last-attended e1) 1700000300.0))
      (setq stax--dirty t)
      (stax--on-kill-emacs)
      (should-not stax--dirty)
      (should (file-exists-p stax-state-file))
      (stax-disable-reminders)
      (should-not (memq #'stax--on-kill-emacs kill-emacs-hook)))))

(ert-deftest stax-reminders/window-hooks-do-not-signal-quit ()
  "Window attention hooks inhibit quit so pending `quit-flag' stays deferred."
  (stax-test-with-env
    (let ((stax--tree stax-test-tree)
          (inhibit-quit t))
      (cl-letf (((symbol-function 'stax--record-window-buffer-attention)
                 (lambda (_buf)
                   (setq quit-flag t)
                   (eval '(progn nil)))))
        (dolist (call (list (cons #'stax--on-window-buffer-change (selected-window))
                            (cons #'stax--on-window-selection-change (selected-frame))))
          (setq quit-flag nil)
          (let ((inhibit-quit nil))
            (funcall (car call) (cdr call)))
          (should quit-flag)
          (setq quit-flag nil))))))

(provide 'test-stax-reminders)
;;; test-stax-reminders.el ends here
