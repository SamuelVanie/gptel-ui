;;; gptel-ui-integration-headers-test.el --- Native header lifecycle -*- lexical-binding: t; -*-

;;; Commentary:
;; Exercise both status locations and shutdown orders in stock chat modes.

;;; Code:

(require 'ert)
(require 'org)
(require 'gptel)
(require 'gptel-ui)

(ert-deftest gptel-ui-integration-late-load-distinguishes-cancelled-and-running-tools ()
  (dolist (gptel-use-header-line '(t nil))
    (with-temp-buffer
      (text-mode)
      (let ((gptel-mode-hook nil)
            (gptel-ui--requests (make-hash-table :test #'eq))
            (gptel-confirm-tool-calls t)
            callback)
        (gptel-mode 1)
        (insert (propertize "Calling a tool.\n" 'gptel 'response))
        (let* ((tool (gptel--make-tool :name "Wait" :async t
                                       :function (lambda (cb) (setq callback cb))))
               (fsm (gptel-make-fsm
                     :state 'TOOL
                     :info (list :buffer (current-buffer) :position (point-marker)
                                 :backend (gptel--make-backend :name "Fixture")
                                 :tools (list tool) :callback #'gptel--insert-response
                                 :tool-use (list (list :name "Wait" :id "call"))))))
          (cl-flet ((startup ()
                      ;; Replay discovery without any prior observations.
                      (clrhash gptel-ui--requests)
                      (gptel-ui--observe-last-request (current-buffer))
                      (gptel-ui--agent-working-p))
                    (decide (command)
                      (let ((ov (car (gptel-ui-tools-pending-approvals))))
                        (funcall command (overlay-get ov 'gptel-tool) ov))))
            (gptel--update-tool-call fsm)
            (gptel--handle-tool-use fsm)
            (gptel--update-tool-ask fsm)
            (should (startup))
            (decide #'gptel--reject-tool-calls)
            (should (eq (gptel-fsm-state fsm) 'TOOL))
            (should-not (startup))
            (gptel--handle-tool-use fsm)
            (should (gptel-ui--agent-working-p))
            (should (startup))
            (decide #'gptel--accept-tool-calls)
            (should callback)
            (should-not (gptel-ui-tools-pending-approvals))
            (should (startup))))))))

(ert-deftest gptel-ui-integration-global-mode-line-status-restores-header ()
  (let ((gptel-mode-hook nil)
        (gptel-ui-global-mode nil)
        (gptel-use-header-line nil))
    (unwind-protect
        (progn
          (gptel-ui-global-mode 1)
          (dolist (mode '(text-mode org-mode))
            (dolist (original '(nil ("Project" (:eval "Info"))))
              (with-temp-buffer
                (funcall mode)
                (when original (setq-local header-line-format original))
                (let ((local (local-variable-p 'header-line-format)))
                  (dotimes (_ 3)
                    (gptel-mode 1)
                    (should gptel-ui-mode)
                    (should (= 1 (cl-count 'gptel-ui--header
                                           (flatten-tree header-line-format))))
                    (let ((inhibit-message t))
                      (gptel--update-status " Waiting" 'warning))
                    (should (equal mode-line-process " Waiting"))
                    (gptel-mode -1)
                    (should-not gptel-ui-mode)
                    (should (eq header-line-format original))
                    (should (eq local (local-variable-p 'header-line-format)))))))))
      (gptel-ui-global-mode -1))))

(ert-deftest gptel-ui-integration-single-buffer-header-shutdown-orders ()
  (let ((gptel-mode-hook nil)
        ;; Like runner, compose controls in place on both UI transitions.
        (gptel-ui-mode-hook
         (list (lambda ()
                 (when gptel-mode
                   (setcar header-line-format
                           (list (car header-line-format) "Worker controls"))))))
        (gptel-use-header-line t)
        (original (list "Project" " Info"))
        (selector '(:eval "Agent selector")))
    (dolist (mode '(text-mode org-mode))
      (dolist (gptel-ui-header-details '(nil t))
        (dolist (native-first '(t nil))
          (with-temp-buffer
            (funcall mode)
            (setq-local header-line-format original)
            (gptel-mode 1)
            (let ((native header-line-format))
              ;; Agent selectors replace the backend before UI setup.
              (setcar native selector)
              (gptel-ui-mode 1)
              (when gptel-ui-header-details
                (should (eq (cadr (caar header-line-format)) selector)))
              (gptel--update-status " Streaming" 'success)
              (should (member "Worker controls" (flatten-tree header-line-format)))
              (should (equal (nth 1 header-line-format) " Streaming"))
              (if native-first
                  (progn
                    (gptel-mode -1)
                    (should (eq header-line-format original))
                    (gptel-ui-mode -1))
                (gptel-ui-mode -1)
                (should (eq header-line-format native))
                (should (eq (caar native) selector))
                (should (member "Worker controls" (flatten-tree native)))
                (should (equal (nth 1 native) " Streaming"))
                (gptel-mode -1))
              (should (eq header-line-format original)))))))))

(provide 'gptel-ui-integration-headers-test)
;;; gptel-ui-integration-headers-test.el ends here
