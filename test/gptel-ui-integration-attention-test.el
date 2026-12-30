;;; gptel-ui-integration-attention-test.el --- Native decision providers -*- lexical-binding: t; -*-

;;; Commentary:

;; Use a separate registry and a scripted driver in a fresh Emacs so the
;; standalone integration suite still detects unintended Runner dependencies.

;;; Code:

(require 'ert)
(require 'cl-lib)

(defconst gptel-ui-integration-attention--file (or load-file-name buffer-file-name))

(defun gptel-ui-integration-attention--exercise ()
  "Exercise real Runner and Agent providers in a disposable batch session."
  (require 'gptel)
  (require 'gptel-agent-discussion)
  (require 'gptel-runner)
  (require 'gptel-ui)
  (require 'gptel-ui-attention)
  (gptel-runner-register-agent 'reviewer)
  (let* ((origin (generate-new-buffer " *ui-origin*"))
         (worker (generate-new-buffer " *ui-review*"))
         (fsm (gptel-make-fsm :state 'TOOL :info (list :buffer worker)))
         (driver (gptel-runner-fake-queue (gptel-runner-fake-driver-create)
                                          'reviewer '(:value "A") '(:value "B")))
         (run (gptel-runner-start
               (gptel-runner-parallel
                (gptel-runner-agent-step :id 'a :agent 'reviewer :prompt "A" :pause-after t)
                (gptel-runner-agent-step :id 'b :agent 'reviewer :prompt "B" :pause-after t))
               :driver driver :max-concurrency 2))
         answered)
    (pop-to-buffer-same-window origin)
    (insert "unfinished prompt here")
    (goto-char 4)
    (with-current-buffer worker
      (setq-local gptel-agent-discussion--paused t
                  gptel-agent-discussion--inbox
                  (list (list :id "draft" :time (- (float-time) 120)))))
    (gptel-agent--ask-dispatch
     #'ignore fsm '((:question "Ready?" :choices [(:value "Yes")])) "add")
    (gptel-agent--ask-dispatch (lambda (text) (setq answered text)) fsm nil "wait")
    (should (= (length (gptel-ui-attention--collect)) 4))
    (should (= gptel-ui-attention--extra 3))
    (should (eq origin (current-buffer)))
    (dolist (kind '("feedback" "draft" "question"))
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (_ choices &rest _)
                   (car (cl-find-if (lambda (entry) (string-match-p kind (car entry)))
                                    choices)))))
        (gptel-ui-next-decision))
      (should-not (eq (current-buffer) origin))
      (quit-window)
      (should (eq (current-buffer) origin))
      (should (= (point) 4))
      (should (equal (buffer-string) "unfinished prompt here")))
    (should-not answered)
    (should (= (length (gptel-runner-attention-items)) 2))
    (gptel-agent--ask-cleanup fsm)
    (with-current-buffer worker (setq gptel-agent-discussion--inbox nil))
    (cl-loop for call in (gptel-runner-run-calls run) for remaining downfrom 1
             do (gptel-runner-complete-call-from-buffer "Accepted" call)
             do (should (= remaining (length (gptel-ui-attention--collect)))))
    (should-not (gptel-ui-attention-header))))

(ert-deftest gptel-ui-integration-attention-native-providers ()
  (skip-unless (and (locate-library "gptel-runner-attention")
                    (require 'gptel-agent-discussion nil t)
                    (fboundp 'gptel-agent-discussion-attention-items)))
  (let ((root (file-name-as-directory (make-temp-file "ui-decisions-" t))))
    (unwind-protect
        (with-temp-buffer
          (let* ((default-directory root)
                 (status
                  (process-file
                   (expand-file-name invocation-name invocation-directory)
                   nil (current-buffer) nil "-Q" "--batch"
                   "--eval" (prin1-to-string
                             `(setq load-prefer-newer t load-path ',load-path
                                    user-emacs-directory ,root
                                    gptel-runner-job-directory ,root
                                    gptel-runner-snapshot-directory ,root
                                    gptel-runner-output-directory ,root))
                   "-l" gptel-ui-integration-attention--file
                   "-f" "gptel-ui-integration-attention--exercise")))
            (ert-info ((buffer-string)) (should (equal status 0)))))
      (delete-directory root t))))

(provide 'gptel-ui-integration-attention-test)
;;; gptel-ui-integration-attention-test.el ends here
