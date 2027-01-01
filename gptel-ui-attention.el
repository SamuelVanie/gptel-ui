;;; gptel-ui-attention.el --- Visit pending decisions across projects -*- lexical-binding: t; -*-

;; Package-Requires: ((emacs "29.1"))

;;; Commentary:

;; Gather live destinations from their owners.  Keep approval and question
;; controls native, and leave the choice to answer to the user.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'gptel-ui-tools)

(declare-function gptel-agent--question-queue-source "gptel-agent-tools" (queue))
(declare-function gptel-ui--cached-approvals "gptel-ui" ())
(defvar gptel-agent--question-queue)

(defcustom gptel-ui-attention-refresh-interval 10
  "Seconds between checks for additional decisions in visible chats.
Set to nil to disable the extra header count.  Changes take effect when
the first Atelier view opens.  The picker always requests fresh data."
  :type '(choice (const :tag "Disabled" nil) (number :tag "Seconds"))
  :group 'gptel-ui)

(defvar gptel-ui-attention--timer nil)
(defvar gptel-ui-attention--extra 0)
(defvar gptel-ui-attention--allow-autoloads nil
  "Non-nil only when explicitly gathering choices, never while polling.")
(defvar gptel-ui-attention--failures nil
  "Providers that failed during the current explicit decision lookup.")
(defvar gptel-ui-attention--seen (make-hash-table :test #'equal)
  "First observation of requests lacking a timestamp, for estimated ages.")

(defun gptel-ui-attention--read (provider)
  "Ask optional PROVIDER for entries, tolerating an unavailable backend."
  (when (and (fboundp provider)
             (or gptel-ui-attention--allow-autoloads
                 (not (autoloadp (symbol-function provider)))))
    (condition-case nil
        (let ((entries (funcall provider)))
          (unless (proper-list-p entries) (error "Invalid decision list"))
          entries)
      (error
       (when gptel-ui-attention--allow-autoloads
         (push provider gptel-ui-attention--failures))
       nil))))

(defun gptel-ui-attention--questions ()
  "Return the current waiting question buffers, if Agent supplies them."
  (cl-remove-if-not #'buffer-live-p
                    (gptel-ui-attention--read 'gptel-agent-waiting-question-buffers)))

(defun gptel-ui-attention--question-source (buffer)
  "Return BUFFER's request source, falling back to BUFFER on older Agent."
  (or (with-current-buffer buffer
        (when-let* ((queue (bound-and-true-p gptel-agent--question-queue))
                    ((fboundp 'gptel-agent--question-queue-source))
                    (source (gptel-agent--question-queue-source queue))
                    ((buffer-live-p source)))
          source))
      buffer))

(defun gptel-ui-attention--additional (native)
  "Collect provider entries beyond NATIVE prompts, merging known times."
  (let ((ids (make-hash-table :test #'equal))
        (targets (make-hash-table :test #'equal))
        extra)
    ;; Match only against native queues.  Distinct feedback and review
    ;; IDs on a single worker are separate decisions.
    (dolist (item native)
      (let ((kind (plist-get item :kind)))
        (push item (gethash (cons kind (plist-get item :buffer)) targets))
        (when (eq kind 'question)
          (puthash (cons kind (plist-get item :id)) (list item) targets))))
    (dolist (provider '(gptel-agent-discussion-attention-items
                        gptel-runner-attention-items))
      (dolist (item (gptel-ui-attention--read provider))
        (when-let* (((proper-list-p item))
                    (id (plist-get item :id))
                    (key (cons provider id))
                    ((not (gethash key ids)))
                    (request-kind (plist-get item :kind))
                    ((symbolp request-kind))
                    ;; Runner names the raw request tool-approval and the
                    ;; corresponding decision approval.
                    (kind (if (eq request-kind 'tool-approval) 'approval request-kind))
                    ((stringp (plist-get item :label)))
                    ((functionp (plist-get item :visit))))
          (puthash key t ids)
          (if-let* ((matches (gethash (cons kind (plist-get item :buffer)) targets)))
              ;; Only attribute a timestamp to an unambiguous prompt.
              (when (and (not (cdr matches)) (numberp (plist-get item :time)))
                (setf (plist-get (car matches) :time) (plist-get item :time)))
            (let ((copy (copy-sequence item)))
              (setf (plist-get copy :kind) kind (plist-get copy :id) key)
              (push copy extra))))))
    (nreverse extra)))

(defun gptel-ui-attention--native (&optional polling)
  "Collect approvals and questions, using the header cache when POLLING."
  (let ((approvals (if (and polling (fboundp 'gptel-ui--cached-approvals))
                       (gptel-ui--cached-approvals)
                     (gptel-ui-tools-pending-approvals)))
        items)
    (dolist (prompt approvals)
      (let ((buffer (overlay-buffer prompt)))
        (push (list :id prompt :kind 'approval :buffer buffer :time nil
                    :label (format "%s @%d" (buffer-name buffer)
                                   (gptel-ui-tools--approval-position prompt))
                    :visit (lambda () (gptel-ui-tools-visit-approval prompt approvals)))
              items)))
    (dolist (buffer (gptel-ui-attention--questions))
      (push (list :id buffer :kind 'question :time nil
                  :buffer (gptel-ui-attention--question-source buffer)
                  :label (buffer-name buffer)
                  :visit (lambda ()
                           (unless (memq buffer (gptel-ui-attention--questions))
                             (user-error "These questions are no longer pending"))
                           (if-let* ((window (get-buffer-window buffer 'visible)))
                               (select-window window)
                             (pop-to-buffer-same-window buffer))))
            items))
    (nreverse items)))

(defun gptel-ui-attention--collect (&optional polling)
  "Return live decisions without visiting them.
POLLING allows reuse of cached native approvals."
  (let* ((native (gptel-ui-attention--native polling))
         (extra (gptel-ui-attention--additional native))
         (now (float-time))
         (seen (make-hash-table :test #'equal))
         items)
    (setq items
          (cl-loop for item in (nconc native extra)
                   ;; Keep only age hints, never references to old prompts,
                   ;; worker buffers or their callbacks between refreshes.
                   for target = (plist-get item :id)
                   for id = (if (or (bufferp target) (overlayp target))
                                (sxhash-eq target) target)
                   for time = (plist-get item :time)
                   for start = (if (numberp time) time
                                 (or (gethash id gptel-ui-attention--seen) now))
                   do (puthash id start seen)
                   collect (plist-put item :since start)))
    (setq gptel-ui-attention--seen seen)
    (unless (= (length extra) gptel-ui-attention--extra)
      (setq gptel-ui-attention--extra (length extra))
      (force-mode-line-update t))
    (cl-stable-sort items #'< :key (lambda (item) (plist-get item :since)))))

(defun gptel-ui-attention--age (item)
  "Format ITEM's age, distinguishing a first observation from a timestamp."
  (let ((age (max 0 (floor (- (float-time) (plist-get item :since))))))
    (concat (unless (numberp (plist-get item :time)) "seen ")
            (cond ((>= age 86400) (format "%dd" (/ age 86400)))
                  ((>= age 3600) (format "%dh" (/ age 3600)))
                  ((>= age 60) (format "%dm" (/ age 60)))
                  (t (format "%ds" age))))))

(defun gptel-ui-attention--project (item)
  "Use ITEM's project label or its originating directory."
  (let* ((buffer (plist-get item :buffer))
         (project (or (plist-get item :project)
                      (plist-get item :directory)
                      (and (buffer-live-p buffer)
                           (buffer-local-value 'default-directory buffer)))))
    (if (stringp project) (file-name-nondirectory (directory-file-name project))
      "—")))

(defun gptel-ui-attention--choices (items)
  "Return unique, plain completion candidates for ITEMS."
  (cl-loop for item in items for n from 1
           for buffer = (plist-get item :buffer)
           for label = (format "%d  %s%s  ·  %s  ·  %s  ·  %s"
                               n (if (and (memq (plist-get item :kind) '(draft review))
                                          (buffer-live-p buffer))
                                     (concat (buffer-name buffer) " / ")
                                   "")
                               (plist-get item :label)
                               (gptel-ui-attention--project item)
                               (plist-get item :kind)
                               (gptel-ui-attention--age item))
           collect (cons (replace-regexp-in-string
                          "[[:cntrl:]]+" " " (substring-no-properties label))
                         item)))

(defvar gptel-ui-attention--popup-returns (make-hash-table :test #'eq :weakness 'key)
  "Temporary return records owned by existing popups, without retaining them.")

(defun gptel-ui-attention--popup-deletable-p (window _frame)
  "Let WINDOW restore a pending decision visit before deleting its popup.
Emacs checks for implicit popup deletion before using `quit-restore-prev'.
Only veto while our exact return record is still installed.  Agent removes
a question from its waiting list before closing the form on dismissal."
  (let* ((record (window-parameter window 'quit-restore-prev))
         (kind (gethash record gptel-ui-attention--popup-returns)))
    (or (not kind)
        (not (eq (nth 3 record) (window-buffer window)))
        (and (eq kind 'question)
             (not (memq (window-buffer window) (gptel-ui-attention--questions)))))))

(defun gptel-ui-attention--visit (item)
  "Visit ITEM, retaining the source position for `quit-window'."
  (let* ((origin (selected-window))
         (positions
          (mapcar (lambda (window)
                    (with-current-buffer (window-buffer window)
                      ;; Reusing a popup can mutate its return window in place.
                      (list window (copy-sequence (window-parameter window 'quit-restore))
                            (current-buffer) (window-start window)
                            (copy-marker (window-point window)))))
                  (window-list-1 nil 'no-minibuffer 'visible))))
    (funcall (plist-get item :visit))
    ;; Providers may switch buffers directly or select an existing window.
    ;; Keep a native popup's own restoration instructions for new windows.
    (when-let* ((window (selected-window))
                (saved (assq window positions))
                (previous (cddr saved))
                ((window-live-p origin))
                ((buffer-live-p (car previous))))
      (let* ((buffer (window-buffer window))
             (restore (cadr saved))
             (nested (and (>= emacs-major-version 31) restore))
             (record (list 'other previous origin buffer)))
        (when (and nested (eq buffer (car previous))
                   (eq buffer (nth 3 restore)) (memq (cadr restore) '(window frame)))
          (set-window-parameter window 'quit-restore restore)
          (puthash record (if (eq (plist-get item :id) buffer) 'question 'visit)
                   gptel-ui-attention--popup-returns)
          (with-current-buffer buffer
            (add-hook 'window-deletable-functions
                      #'gptel-ui-attention--popup-deletable-p nil t)))
        (set-window-parameter window (if nested 'quit-restore-prev 'quit-restore)
                              record)))))

;;;###autoload
(defun gptel-ui-next-decision ()
  "Choose a pending decision in any project, oldest first.
Visit its native controls without answering.  Use `quit-window' to return."
  (interactive)
  (let* ((gptel-ui-attention--failures nil)
         (choices (let ((gptel-ui-attention--allow-autoloads t))
                    (gptel-ui-attention--choices (gptel-ui-attention--collect)))))
    (unless choices
      (if gptel-ui-attention--failures
          (user-error "Could not check pending decisions with %s"
                      (mapconcat #'symbol-name gptel-ui-attention--failures ", "))
        (user-error "No pending decisions")))
    (let* ((choice (completing-read "Decision: " choices nil t nil nil (caar choices)))
           (item (cdr (assoc choice choices))))
      (unless item (user-error "No matching decision"))
      (gptel-ui-attention--visit item))))

(defun gptel-ui-attention--click (event &optional action)
  "Run ACTION or the decision picker from the header clicked by EVENT."
  (interactive "e")
  (let ((window (posn-window (event-start event))))
    (when (window-live-p window) (select-window window)))
  (funcall (or action #'gptel-ui-next-decision)))

(defun gptel-ui-attention--header-map (command)
  "Bind COMMAND to mouse clicks on a decision indicator in the header."
  (let ((map (make-sparse-keymap)))
    (define-key map [header-line mouse-1] command)
    (define-key map [mouse-1] command)
    map))

(defvar gptel-ui-attention--map
  (gptel-ui-attention--header-map #'gptel-ui-attention--click))

(defun gptel-ui-attention-header (&optional native)
  "Show the cached count alongside any NATIVE approval or question count."
  (when (and gptel-ui-attention-refresh-interval (> gptel-ui-attention--extra 0))
    (propertize (format (cond (native "  +%d more  ")
                              ((= 1 gptel-ui-attention--extra) "  %d decision  ")
                              (t "  %d decisions  "))
                        gptel-ui-attention--extra)
                'face 'shadow 'mouse-face 'highlight
                'local-map gptel-ui-attention--map
                'help-echo "Click or press C-c ! to choose a decision across projects")))

(defun gptel-ui-attention--refresh ()
  "Update the shared count outside redisplay while a chat is visible."
  (when (and (boundp 'gptel-ui-mode)
             gptel-ui-attention-refresh-interval
             (not (active-minibuffer-window))
             (cl-some (lambda (window)
                        (buffer-local-value 'gptel-ui-mode (window-buffer window)))
                      (window-list-1 nil 'no-minibuffer 'visible)))
    (gptel-ui-attention--collect t)))

(defun gptel-ui-attention-start ()
  "Schedule checks for additional decisions while Atelier is active."
  (when (and gptel-ui-attention-refresh-interval (not gptel-ui-attention--timer))
    (setq gptel-ui-attention--timer
          (run-with-timer 1 (max 1 gptel-ui-attention-refresh-interval)
                          #'gptel-ui-attention--refresh))))

(defun gptel-ui-attention-stop ()
  "Release the shared timer and cached count after the last view closes."
  (when gptel-ui-attention--timer (cancel-timer gptel-ui-attention--timer))
  (setq gptel-ui-attention--timer nil gptel-ui-attention--extra 0)
  (clrhash gptel-ui-attention--seen))

(provide 'gptel-ui-attention)
;;; gptel-ui-attention.el ends here
