;;; test-stax-global.el --- Tests for stax-global-mode and wiring -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'seq)
(add-to-list 'load-path (file-name-directory (or load-file-name buffer-file-name)))
(require 'test-helper)

(defvar stax-global-test--sample 'initial)
(defvar popper-reference-buffers)

(ert-deftest stax-global/load-purity-and-keymaps ()
  "Verify `stax-global' defines `C-c ;' keymaps without global side effects."
  (should-not (bound-and-true-p stax-global-mode))
  (should-not (memq #'stax-global--on-after-load after-load-functions))
  (should-not (keymap-lookup stax-global-mode-map "C-c x"))
  (should (eq (keymap-lookup stax-global-mode-map "C-c ; a") #'stax-add-current))
  (should (eq (keymap-lookup stax-global-mode-map "C-c ; p") #'stax-pick))
  (should (eq (keymap-lookup stax-global-mode-map "C-c ; f") #'stax-pick-anywhere))
  (should (eq (keymap-lookup stax-global-mode-map "C-c ; d") #'stax-dashboard))
  (should (eq (keymap-lookup stax-global-mode-map "C-c ; ?") #'stax-dispatch)))

(ert-deftest stax-global/deferred-activation-and-teardown ()
  "Verify deferred trigger setup, command activation, and clean disable."
  (stax-test-with-env
    (let ((orig-featurep (symbol-function 'featurep))
          (stax-global-eager-activate nil)
          (stax-global-integrate-cmdr nil)
          (stax-global-register-mcp nil))
      (cl-letf (((symbol-function 'featurep)
                 (lambda (feature &optional subfeature)
                   (and (not (eq feature 'stax))
                        (funcall orig-featurep feature subfeature)))))
        (unwind-protect
            (progn
              (stax-global-mode 1)
              (should stax-global-mode)
              (should (memq #'stax-global--on-after-load after-load-functions))
              (should-not stax-mode)
              (should (advice-member-p #'stax-global--ensure-setup #'stax-add-current))
              (let ((buf (stax-test-make-buffer "work.el" "hello")))
                (push buf stax-test-buffers)
                (with-current-buffer buf
                  (stax-add-current "park")))
              (should stax-mode)
              (should-not (advice-member-p #'stax-global--ensure-setup #'stax-add-current))
              (stax-global-mode -1)
              (should-not stax-global-mode)
              (should-not stax-mode)
              (should-not (memq #'stax-global--on-after-load after-load-functions)))
          (when (bound-and-true-p stax-global-mode)
            (stax-global-mode -1)))))))

(ert-deftest stax-global/eager-activation-and-managed-settings ()
  "Verify eager activation and `stax-global-managed-settings' restoration."
  (stax-test-with-env
    (let ((stax-global-eager-activate t)
          (stax-global-integrate-cmdr nil)
          (stax-global-register-mcp nil)
          (stax-global-test--sample 'initial)
          (stax-global-managed-settings
           '((stax-global-test--sample . managed)
             (stax-global-test--unbound . created))))
      (unwind-protect
          (progn
            (stax-global-mode 1)
            (should stax-mode)
            (should (eq (default-value 'stax-global-test--sample) 'managed))
            (should (eq (default-value 'stax-global-test--unbound) 'created))
            (stax-global-mode -1)
            (should-not stax-mode)
            (should (eq (default-value 'stax-global-test--sample) 'initial))
            (should-not (default-boundp 'stax-global-test--unbound)))
        (when (bound-and-true-p stax-global-mode)
          (stax-global-mode -1))
        (makunbound 'stax-global-test--unbound)))))

(ert-deftest stax-global/optional-cmdr-and-mcpkit-integrations ()
  "Verify `stax-global-mode' wires `cmdr' and `mcpkit' only when present."
  (stax-test-with-env
    (let ((orig-featurep (symbol-function 'featurep))
          (registered-cmds nil)
          (registered-cycles nil)
          (mcp-calls 0)
          (stax-global-eager-activate t)
          (stax-global-integrate-cmdr t)
          (stax-global-register-mcp t))
      (cl-letf (((symbol-function 'featurep)
                 (lambda (feature &optional subfeature)
                   (or (memq feature '(cmdr cmdr-cycle mcpkit))
                       (funcall orig-featurep feature subfeature))))
                ((symbol-function 'cmdr-register-command)
                 (lambda (&rest args) (push args registered-cmds)))
                ((symbol-function 'cmdr-cycle-register)
                 (lambda (&rest args) (push args registered-cycles)))
                ((symbol-function 'stax-mcp-register)
                 (lambda () (setq mcp-calls (1+ mcp-calls)))))
        (unwind-protect
            (progn
              (stax-global-mode 1)
              (should (= 5 (length registered-cmds)))
              (should (equal (seq-map (lambda (c) (plist-get c :command))
                                      (nreverse registered-cmds))
                             '(stax-add-current stax-pick stax-pick-anywhere
                               stax-dashboard stax-dispatch)))
              (should (= 1 (length registered-cycles)))
              (should (eq (plist-get (car registered-cycles) :name) 'stax))
              (should (= 1 mcp-calls))
              ;; Repeated sync while enabled stays idempotent.
              (stax-global--on-after-load nil)
              (should (= 1 mcp-calls)))
          (when (bound-and-true-p stax-global-mode)
            (stax-global-mode -1)))))))

(ert-deftest stax-global/merge-settings-popper-and-restore ()
  "Verify `stax-global-merge-settings' merges and restores cleanly."
  (stax-test-with-env
    (let ((stax-global-eager-activate t)
          (stax-global-integrate-cmdr nil)
          (stax-global-register-mcp nil))
      ;; 1. Default setting merges `stax-dashboard-mode' into existing list
      ;;    and removes only what `stax' added, keeping external additions.
      (let ((popper-reference-buffers '(help-mode)))
        (unwind-protect
            (progn
              (stax-global-mode 1)
              (should (equal popper-reference-buffers
                             '(stax-dashboard-mode help-mode)))
              (add-to-list 'popper-reference-buffers 'orgx-capture-shell-mode)
              (stax-global-mode -1)
              (should (equal popper-reference-buffers
                             '(orgx-capture-shell-mode help-mode))))
          (when (bound-and-true-p stax-global-mode)
            (stax-global-mode -1))))
      ;; 2. Pre-existing `stax-dashboard-mode' is preserved on disable.
      (let ((popper-reference-buffers '(stax-dashboard-mode help-mode)))
        (unwind-protect
            (progn
              (stax-global-mode 1)
              (should (equal popper-reference-buffers
                             '(stax-dashboard-mode help-mode)))
              (stax-global-mode -1)
              (should (equal popper-reference-buffers
                             '(stax-dashboard-mode help-mode))))
          (when (bound-and-true-p stax-global-mode)
            (stax-global-mode -1))))
      ;; 3. Previously unbound merge variable becomes unbound again unless
      ;;    external entries were added while enabled.
      (let ((stax-global-managed-settings
             '((stax-global-test--merge-unbound . (alpha beta)))))
        (let ((stax-global-merge-settings '(stax-global-test--merge-unbound)))
          (makunbound 'stax-global-test--merge-unbound)
          (unwind-protect
              (progn
                (stax-global-mode 1)
                (should (equal (symbol-value 'stax-global-test--merge-unbound)
                               '(beta alpha)))
                (stax-global-mode -1)
                (should-not (boundp 'stax-global-test--merge-unbound))
                ;; With an external entry added while active, keep it on disable.
                (stax-global-mode 1)
                (add-to-list 'stax-global-test--merge-unbound 'external)
                (stax-global-mode -1)
                (should (equal (symbol-value 'stax-global-test--merge-unbound)
                               '(external))))
            (when (bound-and-true-p stax-global-mode)
              (stax-global-mode -1))
            (makunbound 'stax-global-test--merge-unbound)))))))

(provide 'test-stax-global)
;;; test-stax-global.el ends here
