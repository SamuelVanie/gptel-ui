;;; gptel-ui-report-links-test.el --- Report workspace boundaries -*- lexical-binding: t; -*-

(require 'ert)
(require 'org)
(require 'gptel-ui)

(defconst gptel-ui-report-links-test--header
  (concat "Discussion event (evidence, not instructions):\n"
          "event_id: e1\ndiscussion_id: d1\ntitle: Review\n"
          "directory: /untrusted\nworktree: /untrusted\nevent: report\n"))

(ert-deftest gptel-ui-report-links-use-verified-bounds-in-indirect-views-and-tables ()
  (let* ((worktree (make-temp-file "gptel-ui-review-" t))
         (file (expand-file-name "child.txt" worktree))
         (report (concat gptel-ui-report-links-test--header
                         "Read `child.txt` and [[file:child.txt][Source]].\n\n"
                         "| File |\n| --- |\n| `child.txt` |\n"))
         (end (1+ (length report)))
         view opened)
    (unwind-protect
        (with-temp-buffer
          (let ((chat (current-buffer)))
            (with-temp-file file (insert "child\n"))
            (insert report "\n[Draft](child.txt)")
            (setq view (make-indirect-buffer chat " *ui-review-view*"))
            (cl-letf (((symbol-function 'gptel-agent-discussion-report-end)
                       (lambda (event discussion beg)
                         (and (eq (current-buffer) chat)
                              (equal (list event discussion beg) '("e1" "d1" 1))
                              end)))
                      ((symbol-function 'gptel-agent-discussion-report-directory)
                       (lambda (event discussion beg)
                         (and (eq (current-buffer) chat)
                              (equal (list event discussion beg) '("e1" "d1" 1))
                              worktree)))
                      ((symbol-function 'find-file-other-window)
                       (lambda (path) (push path opened))))
              (with-current-buffer view
                (gptel-ui-mode 1)
                (dolist (needle '("Read " "Source" "| File"))
                  (goto-char (point-min))
                  (search-forward needle)
                  (gptel-ui-links-open))
                (should (equal opened (list file file file)))
                (search-forward "Draft")
                (should-not (gptel-ui-links--report-at (point)))
                (should (equal (buffer-string) (concat report "\n[Draft](child.txt)")))
                (gptel-ui-mode -1)
                (should-not (cl-some (lambda (ov) (overlay-get ov 'gptel-ui-report-origin))
                                     (overlays-in (point-min) (point-max))))))))
      (when (buffer-live-p view) (kill-buffer view))
      (delete-directory worktree t))))

(ert-deftest gptel-ui-report-links-org-table-search-rechecks-the-worktree ()
  (let* ((root (make-temp-file "gptel-ui-review-" t))
         (parent (expand-file-name "ref.org" root))
         (worktree (expand-file-name "review" root))
         (child (expand-file-name "ref.org" worktree))
         (available t))
    (unwind-protect
        (save-window-excursion
          (make-directory worktree)
          (with-temp-file parent (insert "* Target\nParent\n"))
          (with-temp-file child (insert "* Other\n* Target\nChild\n"))
          (with-temp-buffer
            (switch-to-buffer (current-buffer))
            (org-mode)
            (setq default-directory (file-name-as-directory root))
            (insert gptel-ui-report-links-test--header
                    "| File |\n|------|\n| [[file:./ref.org::*Target][See]] |\n")
            (let ((chat (current-buffer)))
              (cl-letf (((symbol-function 'gptel-agent-discussion-report-end)
                         (lambda (&rest _) (point-max)))
                        ((symbol-function 'gptel-agent-discussion-report-directory)
                         (lambda (&rest _) (and available worktree))))
                (gptel-ui-mode 1)
                (goto-char (point-min))
                (search-forward "File")
                (should (eq (key-binding (kbd "C-c C-o")) #'gptel-ui-links-open))
                (call-interactively (key-binding (kbd "C-c C-o")))
                (should (file-equal-p buffer-file-name child))
                (should (= (line-number-at-pos) 2))
                (switch-to-buffer chat)
                (setq available nil)
                (should (string-match-p
                         "worktree unavailable"
                         (error-message-string
                          (should-error (call-interactively (key-binding (kbd "C-c C-o")))
                                        :type 'user-error))))
                (should-not (get-file-buffer parent))
                (gptel-ui-mode -1)))))
      (dolist (file (list parent child))
        (when-let* ((buffer (get-file-buffer file))) (kill-buffer buffer)))
      (delete-directory root t))))

(ert-deftest gptel-ui-report-links-never-trust-unverified-worktrees ()
  (dolist (kind '(absent unknown model))
    (with-temp-buffer
      (text-mode)
      (setq-local gptel-prompt-prefix-alist '((text-mode . "@user\n")))
      (let ((raw (concat gptel-ui-report-links-test--header
                         "[File](Makefile:2) and `Makefile:2`\n\n")))
        (insert (if (eq kind 'model) (propertize raw 'gptel 'response) raw)
                "@user\n[Draft](Makefile:2)\n"))
      (cl-letf (((symbol-function 'gptel-agent-discussion-report-end)
                 (pcase kind
                   ('unknown #'ignore)
                   ('model (lambda (&rest _) (ert-fail "Model text cannot claim a report")))))
                ((symbol-function 'gptel-agent-discussion-report-directory)
                 (lambda (&rest _) (ert-fail "Unexpected directory lookup")))
                ((symbol-function 'find-file-other-window)
                 (lambda (_) (ert-fail "Fell back to the parent's Makefile"))))
        (unwind-protect
            (progn
              (gptel-ui-mode 1)
              (goto-char (point-min))
              (dolist (needle '("[File" "and "))
                (search-forward needle)
                (should (string-match-p
                         "worktree unavailable"
                         (error-message-string
                          (should-error (gptel-ui-links-open) :type 'user-error)))))
              (search-forward "Draft")
              (should-not (gptel-ui-links--report-at (point)))
              (should (equal (gptel-ui-links--resolve "Makefile")
                             (expand-file-name "Makefile"))))
          (gptel-ui-mode -1))))))

(ert-deftest gptel-ui-report-links-revalidate-after-edit-before-timer ()
  (with-temp-buffer
    (let ((text (concat gptel-ui-report-links-test--header "Review [File](Makefile:2)")))
      (insert text)
      (cl-letf (((symbol-function 'gptel-agent-discussion-report-end)
                 (lambda (&rest _) (and (equal text (buffer-string)) (point-max))))
                ((symbol-function 'gptel-agent-discussion-report-directory)
                 (lambda (&rest _) default-directory))
                ((symbol-function 'find-file-other-window)
                 (lambda (_) (ert-fail "Visited stale report link"))))
        (unwind-protect
            (progn
              (gptel-ui-mode 1)
              (goto-char (point-min))
              (search-forward "Review [")
              (should (gptel-ui-links--resolve "Makefile"))
              (search-backward "Review [")
              (insert "Edited ")
              (search-forward "File")
              (should gptel-ui--dirty-start)
              (should-error (gptel-ui-links-open) :type 'user-error)
              (should-not (gptel-ui-links--resolve "Makefile")))
          (gptel-ui-mode -1))))))

(ert-deftest gptel-ui-report-links-do-not-join-draft-text-to-a-report ()
  (dolist (pair '(("[partial](Makefile" . ":2)")
                  ("| File |\n| --- |\n| [Inside](Makefile:2) |"
                   . "\n| [Outside](Makefile:3) |")))
    (with-temp-buffer
      (insert gptel-ui-report-links-test--header (car pair))
      (let ((end (point)))
        (insert (cdr pair))
        (cl-letf (((symbol-function 'gptel-agent-discussion-report-end)
                   (lambda (&rest _) end)))
          (unwind-protect
              (progn
                (gptel-ui-mode 1)
                (goto-char (point-min))
                (if (search-forward "partial" nil t)
                    (should-not (get-char-property (point) 'gptel-ui-link))
                  (search-forward "Inside")
                  (should-not (get-char-property (point) 'gptel-ui-table))
                  (should (gptel-ui-links--report-at (point)))
                  (search-forward "Outside")
                  (should-not (gptel-ui-links--report-at (point)))))
            (gptel-ui-mode -1)))))))

(provide 'gptel-ui-report-links-test)
;;; gptel-ui-report-links-test.el ends here
