;;; gptel-ui-plan-test.el --- Plan review affordance -*- lexical-binding: t; -*-

(require 'ert)
(require 'org)
(require 'gptel-ui)

(defconst gptel-ui-plan-test--reply
  "# Plan: Read only\n## S1: Inspect\nToday: No check.\nProposed: Add one.")

(defun gptel-ui-plan-test--buttons ()
  "Return all rendered plan buttons."
  (cl-remove-if-not (lambda (ov) (overlay-get ov 'gptel-ui-plan)) gptel-ui--overlays))

(defmacro gptel-ui-plan-test--chat (&rest body)
  "Run BODY in a visible chat with a fake review command recording VISITS."
  (declare (indent 0))
  `(save-window-excursion
     (with-temp-buffer
       (switch-to-buffer (current-buffer))
       (let (visits)
         (cl-letf (((symbol-function 'gptel-agent-plan-review)
                    (lambda (&optional external)
                      (push (list (current-buffer) (point) external (use-region-p)) visits))))
           (unwind-protect (progn ,@body)
             (when gptel-ui-mode (gptel-ui-mode -1))))))))

(ert-deftest gptel-ui-plan-restored-role-keyboard-mouse-and-source ()
  (dolist (variant '(markdown org markdown-in-org))
    (gptel-ui-plan-test--chat
      (if (eq variant 'markdown) (text-mode) (org-mode))
      (let* ((chat (current-buffer))
             (reply (if (eq variant 'org)
                        "* Plan: Read only\n** S1 Inspect\nProposed: Inspect."
                      gptel-ui-plan-test--reply)))
        (insert reply "\n\nUnsent draft")
        (gptel-ui-mode 1)
        (should-not (gptel-ui-plan-test--buttons))
        ;; Restoration adds native properties after the view starts.
        (put-text-property 1 (1+ (length reply)) 'gptel 'response)
        (buffer-enable-undo)
        (set-buffer-modified-p nil)
        (let ((text (buffer-string)) (undo buffer-undo-list))
          (gptel-ui-refresh)
          (should-not visits)
          (should (= (length (gptel-ui-plan-test--buttons)) 1))
          (goto-char 1)
          (should (string-match-p "Review plan" (get-char-property 1 'display)))
          (should (eq (key-binding (kbd "RET")) #'gptel-ui-review-plan))
          (should (eq (key-binding [mouse-1]) #'gptel-ui-review-plan))
          (set-mark (point-max))
          (let ((transient-mark-mode t) (mark-active t))
            (should (use-region-p))
            (call-interactively (key-binding (kbd "RET")))
            (let ((current-prefix-arg '(4)))
              (call-interactively (key-binding (kbd "RET")))))
          (goto-char (point-max))
          (gptel-ui-review-plan (list 'mouse-1 (list (selected-window) 1 '(0 . 0) 0)))
          (should (= (point) (point-max)))
          (should (equal visits (list (list chat 1 nil nil) (list chat 1 '(4) nil)
                                      (list chat 1 nil nil))))
          (should (equal (filter-buffer-substring 1 (1+ (length reply))) reply))
          (gptel-ui-toggle-source)
          (should-not (gptel-ui-plan-test--buttons))
          (should (equal-including-properties (buffer-string) text))
          (should (eq buffer-undo-list undo))
          (should-not (buffer-modified-p)))))))

(ert-deftest gptel-ui-plan-no-scan-for-regular-turns-or-absent-agent ()
  (gptel-ui-plan-test--chat
    (insert (propertize "# Progress\n## Section 1\nDone.\n" 'gptel 'response))
    (cl-letf (((symbol-function 'gptel-ui--plan-heading-p)
               (lambda (&rest _) (ert-fail "Scanned a regular turn"))))
      (gptel-ui-mode 1)
      (fmakunbound 'gptel-agent-plan-review)
      (insert (propertize gptel-ui-plan-test--reply 'gptel 'response))
      (gptel-ui-refresh)
      (should-not (gptel-ui-plan-test--buttons)))
    (should-not visits)))

(ert-deftest gptel-ui-plan-only-assistant-prose-with-a-step ()
  (let ((reply gptel-ui-plan-test--reply))
    (dolist (fixture (list reply
                           (propertize reply 'gptel '(tool . "call"))
                           (propertize reply 'gptel 'ignore)
                           (propertize (concat "~~~\n" reply "\n~~~") 'gptel 'response)
                           (propertize (concat "#+begin_src text\n" reply "\n#+end_src")
                                       'gptel 'response)
                           (propertize "# Plan: Demo\n~~~\n## S1 Demo\n~~~" 'gptel 'response)
                           (concat (propertize "# Plan: Draft\n" 'gptel 'response)
                                   "Later\n" (propertize "## S1 Task" 'gptel 'response))
                           (propertize "# Plan: Draft\n## S1" 'gptel 'response)
                           (propertize "# Plan: Draft\n## Section 1" 'gptel 'response)))
      (gptel-ui-plan-test--chat
        (insert fixture)
        (gptel-ui-mode 1)
        (should-not (gptel-ui-plan-test--buttons))
        (should-not visits)))))

(ert-deftest gptel-ui-plan-rejects-stale-text-approval-or-missing-command ()
  (dolist (change '(edit approval missing))
    (gptel-ui-plan-test--chat
      (insert (propertize gptel-ui-plan-test--reply 'gptel 'response))
      (gptel-ui-mode 1)
      (goto-char 1)
      (should (gptel-ui-plan-test--buttons))
      (pcase change
        ('edit
         (save-excursion
           (search-forward "Inspect")
           (replace-match (propertize "Revised" 'gptel 'response) t t)))
        ('approval (overlay-put (make-overlay 1 4) 'gptel-tool '(pending)))
        ('missing (fmakunbound 'gptel-agent-plan-review)))
      (should-error (gptel-ui-review-plan) :type 'user-error)
      (unless (eq change 'edit) (should-not (gptel-ui-plan-test--buttons)))
      (should-not visits))))

(ert-deftest gptel-ui-plan-indirect-view-reviews-the-original-reply ()
  (gptel-ui-plan-test--chat
    (insert "Earlier.\n")
    (let ((chat (current-buffer)) (heading (point)))
      (insert (propertize "# Draft Plan: Check\n## Step 1. Test it" 'gptel 'response)
              "\nReconsider.\n" (propertize gptel-ui-plan-test--reply 'gptel 'response))
      (gptel-ui-mode 1)
      (let ((view (clone-indirect-buffer " *plan view*" nil)))
        (unwind-protect
            (progn
              (switch-to-buffer view)
              (should (= (length (gptel-ui-plan-test--buttons)) 2))
              (goto-char heading)
              (call-interactively (key-binding (kbd "RET")))
              (should (equal visits (list (list chat heading nil nil)))))
          (kill-buffer view))))))

(provide 'gptel-ui-plan-test)
;;; gptel-ui-plan-test.el ends here
