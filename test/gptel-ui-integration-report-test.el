;;; gptel-ui-integration-report-test.el --- Agent report links -*- lexical-binding: t; -*-

(require 'ert)
(require 'gptel-ui)

(ert-deftest gptel-ui-integration-report-links-use-original-checkout ()
  (skip-unless (and (require 'gptel-agent-discussion nil t)
                    (fboundp 'gptel-agent-discussion-report-end)))
  (let* ((root (make-temp-file "gptel-ui-checkouts-" t))
         (main (expand-file-name "main/" root))
         (review (expand-file-name "review/" root))
         (child (generate-new-buffer " *ui-review*"))
         (filename (expand-file-name "Makefile" review)))
    (unwind-protect
        (save-window-excursion
          (make-directory main)
          (make-directory review)
          (with-temp-file (expand-file-name "Makefile" main) (insert "parent\nwrong\n"))
          (with-temp-file filename (insert "child\nright\n"))
          (with-current-buffer child (setq default-directory review))
          (with-temp-buffer
            (switch-to-buffer (current-buffer))
            (setq default-directory main)
            (let* ((owner (current-buffer))
                   (chat (gptel-agent-discussion--make-chat
                          :owner owner :id "review-1" :title "Review" :buffer child)))
              ;; Capture a real event, without scheduling a model request.
              (cl-letf (((symbol-function 'gptel-agent-discussion--schedule) #'ignore))
                (gptel-agent-discussion--emit chat 'report "See Makefile:2:3"))
              (insert "Earlier text\n"
                      (gptel-agent-discussion--event-text (gptel-agent-discussion--take))
                      "\n\n[Parent draft](Makefile:2)")
              (with-current-buffer child (setq default-directory main))
              (gptel-ui-mode 1)
              (goto-char (point-min))
              (search-forward "See ")
              (call-interactively (key-binding (kbd "RET")))
              (should (file-equal-p buffer-file-name filename))
              (should (= (line-number-at-pos) 2))
              (should (= (current-column) 2))
              (kill-buffer (current-buffer))
              (switch-to-buffer owner)
              ;; Even a same-named replacement directory must fail closed.
              (rename-file (directory-file-name review) (expand-file-name "old" root))
              (make-directory review)
              (with-temp-file filename (insert "replacement\nwrong\n"))
              (goto-char (point-min))
              (search-forward "See ")
              (should (string-match-p
                       "worktree unavailable"
                       (error-message-string
                        (should-error (gptel-ui-links-open) :type 'user-error))))
              (search-forward "Parent draft")
              (should (equal (gptel-ui-links--resolve "Makefile")
                             (expand-file-name "Makefile" main)))
              (gptel-ui-mode -1))))
      (when-let* ((file (get-file-buffer filename))) (kill-buffer file))
      (kill-buffer child)
      (delete-directory root t))))

(provide 'gptel-ui-integration-report-test)
;;; gptel-ui-integration-report-test.el ends here
