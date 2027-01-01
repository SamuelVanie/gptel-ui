;;; gptel-ui-attention-test.el --- Cross-project decision navigation -*- lexical-binding: t; -*-

;;; Commentary:

;; Exercise the shared picker independently of Agent and Runner.

;;; Code:

(require 'ert)
(require 'gptel-ui)
(require 'gptel-ui-attention)

(defvar gptel-tool-call-actions-map)

(defmacro gptel-ui-attention-test--with-buffers (&rest body)
  "Run BODY from an editing buffer with independent decision providers."
  (declare (indent 0))
  `(let ((origin (generate-new-buffer " *ui-origin*"))
         (worker (generate-new-buffer " *ui-worker*"))
         (questions (generate-new-buffer " *ui-questions*"))
         (gptel-tool-call-actions-map (make-sparse-keymap))
         (gptel-ui-attention--seen (make-hash-table :test #'equal))
         (gptel-ui-attention--extra 0)
         (gptel-ui-attention--timer nil)
         waiting discussions jobs)
     (unwind-protect
         (save-window-excursion
           (delete-other-windows)
           (switch-to-buffer origin)
           (insert "Some unfinished text.")
           (goto-char 8)
           (with-current-buffer worker
             (setq default-directory "/tmp/another-project/")
             (insert "prompt one, prompt two"))
           (cl-letf (((symbol-function 'gptel-agent-waiting-question-buffers)
                      (lambda () waiting))
                     ((symbol-function 'gptel-agent-discussion-attention-items)
                      (lambda () discussions))
                     ((symbol-function 'gptel-runner-attention-items)
                      (lambda () jobs))
                     ((symbol-function 'set-transient-map) #'ignore))
             ,@body))
       (gptel-ui-attention-stop)
       (mapc #'kill-buffer (list origin worker questions)))))

(defun gptel-ui-attention-test--approval (buffer start)
  "Add a native approval to BUFFER with controls at START."
  (with-current-buffer buffer
    (let ((overlay (make-overlay (1- start) (1+ start))))
      (overlay-put overlay 'info (list :position (copy-marker start)))
      (overlay-put overlay 'gptel-tool '(pending))
      (overlay-put overlay 'keymap gptel-tool-call-actions-map)
      (overlay-put overlay 'prompt (list (make-overlay start (1+ start))))
      overlay)))

(defun gptel-ui-attention-test--choose (pattern &optional during)
  "Visit the first completion matching PATTERN, calling DURING before return."
  (cl-letf (((symbol-function 'completing-read)
             (lambda (_ choices _pred required &rest _)
               (should required)
               (let ((choice (cl-find-if (lambda (item) (string-match-p pattern (car item)))
                                         choices)))
                 (should choice)
                 (when during (funcall during))
                 (car choice)))))
    (call-interactively #'gptel-ui-next-decision)))

(ert-deftest gptel-ui-attention-preserves-distinct-prompts-and-native-controls ()
  (gptel-ui-attention-test--with-buffers
    (let ((a (gptel-ui-attention-test--approval worker 3))
          (b (gptel-ui-attention-test--approval worker 14)))
      (with-current-buffer worker (narrow-to-region 1 5))
      (setq waiting (list questions)
            jobs (list (list :id 1 :kind 'tool-approval :label "Duplicate" :buffer worker
                             :visit #'ignore)
                       (list :id 2 :kind 'question :label "Duplicate" :buffer questions
                             :time (- (float-time) 65)
                             :visit #'ignore)))
      (should (= (length (gptel-ui-attention--collect)) 3))
      (should-not (gptel-ui-attention-header))
      (should (eq (current-buffer) origin))
      (should (= (point) 8))
      (gptel-ui-attention-test--choose "worker.*@14.*another-project.*approval.*seen")
      (should (eq (current-buffer) worker))
      (should (= (point) 14))
      (should (eq (get-char-property (point) 'keymap) gptel-tool-call-actions-map))
      (should (equal (gptel-ui-tools-pending-approvals) (list a b)))
      (quit-window)
      (should (eq (current-buffer) origin))
      (should (= (point) 8))
      (gptel-ui-attention-test--choose "question  ·  1m")
      (should (eq (current-buffer) questions))
      (should (equal waiting (list questions)))
      (quit-window)
      (should (eq (current-buffer) origin))
      (should (= (point) 8)))))

(ert-deftest gptel-ui-attention-stale-native-targets-never-redirect ()
  (gptel-ui-attention-test--with-buffers
    (let ((target (gptel-ui-attention-test--approval worker 3)))
      (gptel-ui-attention-test--approval worker 14)
      (setq waiting (list questions))
      (should-error (gptel-ui-attention-test--choose "@3" (lambda () (delete-overlay target)))
                    :type 'user-error)
      (should-error (gptel-ui-attention-test--choose "question" (lambda () (setq waiting nil)))
                    :type 'user-error)
      (should (eq (current-buffer) origin))
      (should (= (point) 8)))))

(ert-deftest gptel-ui-attention-disambiguates-projects-and-provider-ids ()
  (gptel-ui-attention-test--with-buffers
    (let ((called nil))
      (setq discussions
            (list (list :id "same" :kind 'review :buffer worker :label "Read report"
                        :visit (lambda () (setq called 'review)))))
      (setq jobs
            (list (list :id "same" :kind 'feedback :project "remote-job"
                        :label (propertize "Build\nstep" 'display "hidden")
                        :time (- (float-time) 301)
                        :visit (lambda () (setq called 'feedback) (switch-to-buffer worker)))
                  (list :id "other" :kind 'feedback :project "remote-job"
                        :label "Build step" :time (- (float-time) 301)
                        :visit (lambda () (setq called 'other)))))
      (push (copy-sequence (car jobs)) jobs)
      (let* ((choices (gptel-ui-attention--choices (gptel-ui-attention--collect)))
             (first (caar choices)))
        (should (= (length (delete-dups (mapcar #'car choices))) 3))
        (should (string-match-p "Build step.*remote-job.*feedback.*5m" first))
        (should-not (text-property-not-all 0 (length first) 'display nil first))
        (should-not called))
      (gptel-ui-attention-test--choose "^1 .*feedback")
      (should (eq called 'feedback))
      (should (eq (current-buffer) worker))
      (with-current-buffer origin (goto-char 1) (insert "++"))
      (quit-window)
      (should (eq (current-buffer) origin))
      (should (= (point) 10)))))

(ert-deftest gptel-ui-attention-returns-across-reused-windows-and-in-place ()
  (gptel-ui-attention-test--with-buffers
    (let ((first (selected-window))
          (second (split-window-below)))
      (set-window-buffer second worker)
      (set-window-point second 5)
      (setq discussions
            (list (list :id "draft" :kind 'draft :buffer worker :label "Inbox"
                        :visit (lambda () (select-window second) (goto-char 16)))))
      (gptel-ui-attention-test--choose "draft")
      (should (eq second (selected-window)))
      (should (= (point) 16))
      (quit-window)
      (should (eq first (selected-window)))
      (should (eq (current-buffer) origin))
      (should (= (point) 8))
      (should (= (window-point second) 5))
      (gptel-ui-attention-test--approval origin 12)
      (gptel-ui-attention-test--choose "approval")
      (should (= (point) 12))
      (quit-window)
      (should (eq (current-buffer) origin))
      (should (= (point) 8)))))

(ert-deftest gptel-ui-attention-returns-from-an-existing-popup ()
  (gptel-ui-attention-test--with-buffers
    ;; Start with one ordinary editing window and a single popup.
    (set-window-parameter (selected-window) 'quit-restore nil)
    (set-window-parameter (selected-window) 'quit-restore-prev nil)
    (pop-to-buffer-same-window questions)
    (insert "Existing popup")
    (goto-char 6)
    (let ((restore (window-parameter (selected-window) 'quit-restore)))
      (should restore)
      (gptel-ui-attention-test--approval worker 3)
      (gptel-ui-attention-test--choose "approval")
      (quit-window)
      (should (eq (current-buffer) questions))
      (should (= (point) 6))
      (when (>= emacs-major-version 31)
        (should (eq restore (window-parameter (selected-window) 'quit-restore)))
        (quit-window)
        (should (eq (current-buffer) origin))
        (should (= (point) 8))))))

(ert-deftest gptel-ui-attention-in-place-popup-keeps-its-quit-path ()
  (gptel-ui-attention-test--with-buffers
    (let ((parent (selected-window)))
      (pop-to-buffer worker '(display-buffer-pop-up-window))
      (goto-char 5)
      (let ((popup (selected-window))
            (restore (window-parameter nil 'quit-restore)))
        (should (eq (cadr restore) 'window))
        (gptel-ui-attention-test--approval worker 14)
        (gptel-ui-attention-test--choose "approval")
        (should (= (point) 14))
        (quit-window)
        (should (eq popup (selected-window)))
        (should (= (point) 5))
        (when (>= emacs-major-version 31)
          (should (equal (window-parameter popup 'quit-restore) restore))
          (quit-window)
          (should-not (window-live-p popup))
          (should (eq parent (selected-window)))
          (should (= (point) 8)))))))

(ert-deftest gptel-ui-attention-returns-from-reused-draft-popup ()
  (gptel-ui-attention-test--with-buffers
    (let ((parent (selected-window)))
      (pop-to-buffer worker '(display-buffer-pop-up-window))
      (goto-char 5)
      ;; The decision starts in a third window.  Native reuse can overwrite
      ;; the popup's original parent with this window.
      (let ((popup (selected-window))
            (editor (split-window parent nil 'right)))
        (select-window editor)
        (switch-to-buffer questions)
        (insert "Some edits")
        (goto-char 6)
        (setq discussions
              (list (list :id "draft" :kind 'draft :buffer worker :label "Inbox"
                          :visit (lambda () (pop-to-buffer worker) (goto-char 16)))))
        (gptel-ui-attention-test--choose "draft")
        (should (eq (selected-window) popup))
        (should (= (point) 16))
        (quit-window)
        (should (window-live-p popup))
        (should (eq (selected-window) editor))
        (should (= (point) 6))
        (should (= (window-point popup) 5))
        (when (>= emacs-major-version 31)
          (select-window popup)
          (quit-window)
          (should-not (window-live-p popup))
          (should (eq parent (selected-window)))
          (should (= (point) 8)))))))

(ert-deftest gptel-ui-attention-survives-missing-broken-and-invalid-providers ()
  (gptel-ui-attention-test--with-buffers
    (cl-letf (((symbol-function 'gptel-agent-waiting-question-buffers) nil)
              ((symbol-function 'gptel-agent-discussion-attention-items)
               (lambda () (error "Unreachable"))))
      (setq jobs '(invalid (:id 3 :kind approval :label "No visitor")))
      (should (string-match-p
               "Could not check pending decisions with gptel-agent-discussion-attention-items"
               (error-message-string (should-error (gptel-ui-next-decision) :type 'user-error))))
      (gptel-ui-attention-test--approval worker 3)
      (gptel-ui-attention-test--choose "approval")
      (should (eq (current-buffer) worker)))))

(ert-deftest gptel-ui-attention-failed-runner-never-masks-other-choices ()
  (gptel-ui-attention-test--with-buffers
    (cl-letf (((symbol-function 'gptel-runner-attention-items)
               (lambda () (error "History unavailable"))))
      (should-not (gptel-ui-attention--collect t))
      (should-not gptel-ui-attention--failures)
      (should (string-match-p
               "Could not check pending decisions with gptel-runner-attention-items"
               (error-message-string (should-error (gptel-ui-next-decision) :type 'user-error))))
      (setq waiting (list questions))
      (gptel-ui-attention-test--choose "question")
      (should (eq (current-buffer) questions)))
    (setq waiting nil)
    (should (equal "No pending decisions"
                   (error-message-string (should-error (gptel-ui-next-decision)
                                                       :type 'user-error))))))

(ert-deftest gptel-ui-attention-autoloads-only-on-explicit-selection ()
  (gptel-ui-attention-test--with-buffers
    (let ((fixture (make-temp-file
                    "ui-provider-" nil ".el"
                    ";;; -*- lexical-binding: t; -*-
(defun gptel-runner-attention-items ()
  '((:id 1 :kind feedback :label \"Deferred\" :visit ignore)))")))
      (unwind-protect
          (cl-letf (((symbol-function 'gptel-runner-attention-items)
                     (list 'autoload fixture nil nil nil)))
            (should-not (gptel-ui-attention--collect))
            (should (autoloadp (symbol-function 'gptel-runner-attention-items)))
            (gptel-ui-attention-test--choose "Deferred")
            (should-not (autoloadp (symbol-function 'gptel-runner-attention-items))))
        (delete-file fixture)))))

(ert-deftest gptel-ui-attention-header-caches-extras-outside-redisplay ()
  (gptel-ui-attention-test--with-buffers
    (let ((calls 0))
      (cl-letf (((symbol-function 'gptel-runner-attention-items)
                 (lambda () (cl-incf calls) jobs)))
        (setq waiting (list questions)
              jobs (list (list :id 1 :kind 'feedback :label "Review" :visit #'ignore)
                         (list :id 2 :kind 'question :label "Ask" :buffer questions
                               :visit #'ignore)))
        (unwind-protect
            (progn
              (gptel-ui-mode 1)
              (should (eq (key-binding (kbd "C-c !")) #'gptel-ui-next-decision))
              (should (timerp gptel-ui-attention--timer))
              (gptel-ui-attention--refresh)
              (dotimes (_ 3)
                (let* ((header (gptel-ui--header))
                       (position (string-match (regexp-quote "+1 more") header)))
                  (should position)
                  (should (eq (get-text-property position 'local-map header)
                              gptel-ui-attention--map))
                  (should (string-match-p "1 waiting" header))))
              (should (= calls 1))
              (setq waiting nil)
              (gptel-ui-attention--refresh)
              (should (string-match-p "2 decisions" (gptel-ui--header)))
              (setq jobs (cdr jobs))
              (gptel-ui-attention--refresh)
              (should (string-match-p "1 decision " (gptel-ui--header)))
              (should (eq (key-binding (kbd "C-c !")) #'gptel-ui-next-decision))
              (setq jobs nil)
              (gptel-ui-attention--refresh)
              (should-not (gptel-ui-attention-header)))
          (gptel-ui-mode -1))
        (should-not gptel-ui-attention--timer)))))

(provide 'gptel-ui-attention-test)
;;; gptel-ui-attention-test.el ends here
