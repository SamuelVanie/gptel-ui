;;; gptel-ui-roles-test.el --- Speaker prefix and role boundaries -*- lexical-binding: t; -*-

(require 'ert)
(require 'cl-extra)
(require 'gptel-ui)

(defvar gptel-prompt-prefix-alist)
(defvar gptel-response-prefix-alist)
(defvar gptel-mode)

(ert-deftest gptel-ui-roles-heading-prefixes-only-start-the-user-turn-once ()
  (require 'org)
  (dolist (mode '(text-mode org-mode))
    (with-temp-buffer
      (funcall mode)
      (let* ((prefix (if (eq mode 'org-mode) "*** " "### "))
             (gptel-prompt-prefix-alist (list (cons mode prefix)))
             (gptel-response-prefix-alist nil)
             turns)
        (dotimes (_ 2)
          (push (point) turns)
          (insert prefix "Review this.\n\n" prefix "Context\nText.\n"
                  prefix "Examples\nMore text.\n\n")
          (push (point) turns)
          (insert (propertize "Reply" 'gptel 'response) "\n\n"))
        (unwind-protect
            (progn
              (gptel-ui-mode 1)
              (should (equal gptel-ui--turns (nreverse turns)))
              (goto-char (point-min))
              (gptel-ui-next-turn)
              (should (looking-at-p "Reply"))
              (gptel-ui-previous-turn)
              (should (= (point) (point-min))))
          (gptel-ui-mode -1))))))

(ert-deftest gptel-ui-roles-unprefixed-follow-up-after-tool-continuations ()
  (dolist (response '("" "Assistant: " "  @assistant\n"))
    (ert-info ((format "Response prefix %S" response))
      (with-temp-buffer
        (text-mode)
        (let ((gptel-prompt-prefix-alist '((text-mode . "User: ")))
              (gptel-response-prefix-alist (list (cons major-mode response)))
              turns continuation)
          (push (point) turns)
          (insert "User: Check this.\n\n")
          (push (point) turns)
          (insert response (propertize "Checking." 'gptel 'response)
                  "\n\n#+begin_tool Read\n"
                  (propertize "Result\n" 'gptel '(tool . "read-1"))
                  "#+end_tool\n\n" response)
          (setq continuation (point))
          ;; Neither an untagged gap nor a repeated assistant marker
          ;; starts a new user turn.
          (insert (propertize "One." 'gptel 'response) "\n \t\n"
                  (propertize "Two." 'gptel 'response) "\n\n" response
                  (propertize "Partial." 'gptel 'response) "\n  ")
          (push (point) turns)
          (insert "Try again.\n\n")
          (push (point) turns)
          (insert response (propertize "Done." 'gptel 'response))
          (unwind-protect
              (progn
                (gptel-ui-mode 1)
                (should (equal gptel-ui--turns (nreverse turns)))
                (should (equal gptel-ui--tool-response-starts (list continuation))))
            (when gptel-ui-mode (gptel-ui-mode -1))))))))

(ert-deftest gptel-ui-roles-code-first-follow-up-keeps-headings-in-one-turn ()
  (dolist (prompt '("### " "*** " ""))
    (ert-info ((format "Prompt %S" prompt))
      (with-temp-buffer
        (text-mode)
        (let ((gptel-prompt-prefix-alist (list (cons major-mode prompt)))
              (gptel-response-prefix-alist '((text-mode . "@assistant\n")))
              turns)
          (push (point) turns)
          (insert "@assistant\n" (propertize "Partial" 'gptel 'response) "\n\n  ")
          (push (point) turns)
          (insert "~~~text\n" prompt "Literal\n@assistant\n~~~\n\n"
                  prompt "Details\nWhat does this mean?\n\n")
          (push (point) turns)
          (insert "@assistant\n" (propertize (concat "Answer\n" prompt "Summary")
                                             'gptel 'response))
          (let ((source (buffer-string)))
            (unwind-protect
                (progn
                  (gptel-ui-mode 1)
                  (gptel-ui-refresh)
                  (should (equal gptel-ui--turns (nreverse turns)))
                  (should (equal-including-properties source (buffer-string))))
              (when gptel-ui-mode (gptel-ui-mode -1)))))))))

(ert-deftest gptel-ui-roles-dialogue-is-not-a-speaker-marker ()
  (require 'org)
  (dolist (mode '(text-mode org-mode))
    (dolist (prefix '("Assistant: " "@assistant\n"))
      (ert-info ((format "%S with %S" mode prefix))
        (with-temp-buffer
          (funcall mode)
          (let* ((gptel-prompt-prefix-alist (list (cons mode "User: ")))
                 (gptel-response-prefix-alist (list (cons mode prefix)))
                 (question (concat "User: Continue this dialogue.\n" prefix "Hello.\n\n"))
                 (reply (concat prefix "Hi!\nUser: Who are you?\n" prefix "A friend."))
                 (marker (1+ (length question))))
            (insert question prefix (propertize reply 'gptel 'response
                                               'front-sticky '(gptel)))
            (let ((source (buffer-string)))
              (unwind-protect
                  (progn
                    (gptel-ui-mode 1)
                    (should (equal gptel-ui--turns (list (point-min) marker)))
                    (should (get-char-property marker 'gptel-ui-copy-prefix))
                    (should-not (get-char-property (+ marker (length prefix)) 'display))
                    (let ((copy (filter-buffer-substring (point-min) (point-max))))
                      (should (equal copy (concat question reply)))
                      (should-not (text-property-not-all 0 (length copy) 'gptel nil copy)))
                    (should (equal-including-properties source (buffer-string)))
                    (gptel-ui-toggle-source)
                    (should (equal-including-properties
                             source (filter-buffer-substring (point-min) (point-max))))
                    (gptel-ui-toggle-source)
                    (should (equal-including-properties
                             source (filter-buffer-substring (point-min) (point-max) t)))
                    (should (zerop (buffer-size))))
                (when gptel-ui-mode (gptel-ui-mode -1))))))))))

(ert-deftest gptel-ui-roles-prefix-at-start-of-untagged-draft-is-prose ()
  (with-temp-buffer
    (text-mode)
    (let ((gptel-mode t)
          (gptel-prompt-prefix-alist nil)
          (gptel-response-prefix-alist '((text-mode . "Assistant: "))))
      (insert "Assistant: Hello.\nAssistant: Goodbye.")
      (unwind-protect
          (progn
            (gptel-ui-mode 1)
            (should (equal gptel-ui--turns (list (point-min))))
            (should-not (get-char-property (point-min) 'gptel-ui-copy-prefix))
            (should (equal (buffer-string)
                           (filter-buffer-substring (point-min) (point-max)))))
        (when gptel-ui-mode (gptel-ui-mode -1))))))

(ert-deftest gptel-ui-roles-copy-keeps-response-leading-newline ()
  (dolist (spacing '("" "  "))
    (with-temp-buffer
      (text-mode)
      (let ((gptel-response-prefix-alist '((text-mode . "Assistant: "))))
        (insert "Assistant: " spacing (propertize "\nAssistant: Hello." 'gptel 'response))
        (unwind-protect
            (progn
              (gptel-ui-mode 1)
              (should (equal (filter-buffer-substring (point-min) (point-max))
                             (concat spacing "\nAssistant: Hello."))))
          (when gptel-ui-mode (gptel-ui-mode -1)))))))

(ert-deftest gptel-ui-roles-empty-prefix-preserves-turns-and-tool-continuations ()
  (dolist (prompt '(nil ""))
    (dolist (response '(nil "" "@assistant\n" "### "))
      (ert-info ((format "Prompt %S, response %S" prompt response))
        (with-temp-buffer
          (text-mode)
          (let ((gptel-prompt-prefix-alist (list (cons 'text-mode prompt)))
                (gptel-response-prefix-alist (list (cons 'text-mode response)))
                turns final continuation)
            (push (point) turns)
            (insert "First user.\n\n")
            (push (point) turns)
            (insert (or response "")
                    (propertize "First answer.\n\n" 'gptel 'response))
            (insert "#+begin_tool Read\n"
                    (propertize "(:name \"Read\" :args nil)\n\nFile contents\n"
                                'gptel '(tool . "read-1"))
                    "#+end_tool\n\n")
            (setq continuation (point))
            (insert (or response ""))
            (setq final (point))
            (insert (propertize "Continued answer.\n\n" 'gptel 'response))
            (push (point) turns)
            (insert "Second user.\n\n")
            (push (point) turns)
            (insert (or response "")
                    (propertize "Second answer.\n" 'gptel 'response))
            (let ((source (buffer-string)))
              (unwind-protect
                  (progn
                    (gptel-ui-mode 1)
                    (gptel-ui-refresh)
                    (should (equal gptel-ui--turns (nreverse turns)))
                    (should (equal gptel-ui--tool-response-starts (list final)))
                    (when (and response (not (string-empty-p response)))
                      (should (cl-some
                               (lambda (ov) (overlay-get ov 'gptel-ui-continuation))
                               (overlays-at continuation))))
                    (should (equal-including-properties source (buffer-string))))
                (when gptel-ui-mode (gptel-ui-mode -1))))))))))

(ert-deftest gptel-ui-roles-newline-only-prefixes-use-native-role-boundaries ()
  (dolist (prefixes '(("\n" "@assistant\n") ("@user\n" "\n") ("\n" "\n")
                      ("\n\n" "\n\n")))
    (ert-info ((format "Prefixes %S" prefixes))
      (with-temp-buffer
        (text-mode)
        (let* ((prompt (car prefixes))
               (response (cadr prefixes))
               (gptel-prompt-prefix-alist (list (cons major-mode prompt)))
               (gptel-response-prefix-alist (list (cons major-mode response)))
               (skip (symbol-function 'gptel-ui--skip-p))
               turns)
          (dolist (_ '(first second))
            (insert prompt)
            (push (if (equal prompt "@user\n") (- (point) (length prompt)) (point)) turns)
            (insert "Question\n\nMore detail\n\n" response)
            (push (if (equal response "@assistant\n") (- (point) (length response)) (point)) turns)
            (insert (propertize "Answer\n\nMore detail" 'gptel 'response) "\n\n"))
          (setq turns (nreverse turns))
          (let ((source (buffer-string)))
            ;; Fail immediately if the role scan offers a zero-width match.
            ;; Otherwise the buggy loop would never return control to ERT.
            (cl-letf (((symbol-function 'gptel-ui--skip-p)
                       (lambda (beg end) (should (< beg end)) (funcall skip beg end))))
              (unwind-protect
                  (progn
                    (gptel-ui-mode 1)
                    (should (equal gptel-ui--turns turns))
                    (gptel-ui-toggle-source)
                    (should-not gptel-ui--overlays)
                    (gptel-ui-toggle-source)
                    (should (equal gptel-ui--turns turns))
                    (should (equal-including-properties source (buffer-string))))
                (when gptel-ui-mode (gptel-ui-mode -1))))))))))

(defun gptel-ui-roles-test--boundary-work (count response)
  "Count boundary lookup and predicate work for COUNT turns with RESPONSE.
Counting visited candidates detects repeated transcript scans without relying
on elapsed time, allocation details, or a particular lookup data structure."
  (with-temp-buffer
    (text-mode)
    (let ((gptel-prompt-prefix-alist '((text-mode . "")))
          (gptel-response-prefix-alist (list (cons 'text-mode response)))
          (some (symbol-function 'cl-some))
          (excluded (symbol-function 'gptel-ui--excluded-p))
          (work 0))
      (dotimes (_ count)
        (insert "User.\n\n" (or response "")
                (propertize "Answer.\n\n" 'gptel 'response)))
      (cl-letf (((symbol-function 'cl-some)
                 (lambda (predicate &rest sequences)
                   (apply some
                          (lambda (&rest values)
                            (cl-incf work)
                            (apply predicate values))
                          sequences)))
                ((symbol-function 'gptel-ui--excluded-p)
                 (lambda (beg end)
                   (cl-incf work)
                   (funcall excluded beg end))))
        (gptel-ui--roles))
      (should (= (length gptel-ui--turns) (* 2 count)))
      work)))

(ert-deftest gptel-ui-roles-empty-prefix-boundary-work-scales-subquadratically ()
  (dolist (response '(nil "" "@assistant\n"))
    (ert-info ((format "Response prefix %S" response))
      (let ((small (gptel-ui-roles-test--boundary-work 64 response))
            (large (gptel-ui-roles-test--boundary-work 256 response)))
        ;; Four times the transcript may cost modestly more than four times
        ;; the work, but must not approach the sixteenfold quadratic growth.
        (should (> small 0))
        (should (< large (* 6 small)))))))

(provide 'gptel-ui-roles-test)
;;; gptel-ui-roles-test.el ends here
