;;; gptel-ui-table-edit.el --- Select and edit one chat table -*- lexical-binding: t; -*-

;;; Commentary:

;; Edit a table in a plain text draft.  Opening the draft and working in it
;; leave the chat's render cache alone.  Applying it makes one source edit.

;;; Code:

(require 'cl-lib)

(declare-function gptel-ui-refresh "gptel-ui" (&rest _))

(defvar-local gptel-ui-table-edit--bounds nil
  "Pair of markers delimiting the original table in the chat.")
(defvar-local gptel-ui-table-edit--original nil
  "Original table text with its conversation roles.")
(defvar-local gptel-ui-table-edit--runs nil
  "Role boundaries, as (original offset . draft marker) in reverse order.")

(defvar gptel-ui-table-edit-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-c C-c") #'gptel-ui-table-edit-finish)
    (define-key map (kbd "C-c C-k") #'gptel-ui-table-edit-cancel)
    map))

(define-derived-mode gptel-ui-table-edit-mode text-mode "Chat Table"
  "Select, copy, and edit the pipe-delimited source of a chat table."
  (setq-local header-line-format
              " Table source     C-c C-c  Apply and return     C-c C-k  Discard and return"))

(defun gptel-ui-table-edit--snapshot (beg end)
  "Return the text between BEG and END with only its gptel roles."
  (let ((text (buffer-substring-no-properties beg end))
        (pos beg))
    (while (< pos end)
      (let ((next (next-single-property-change pos 'gptel nil end))
            (role (get-text-property pos 'gptel)))
        (when role (put-text-property (- pos beg) (- next beg) 'gptel role text))
        (setq pos next)))
    text))

;;;###autoload
(defun gptel-ui-edit-table (&optional event)
  "Open the rendered table at point or mouse EVENT for selection and editing.
In the table editor, \\<gptel-ui-table-edit-mode-map>\\[gptel-ui-table-edit-finish] applies edits.
Use \\[gptel-ui-table-edit-cancel] to discard the draft and return."
  (interactive (list (when (mouse-event-p last-input-event) last-input-event)))
  (when event (mouse-set-point event))
  ;; A pending edit may have split the table or removed its separator.
  (when (bound-and-true-p gptel-ui--dirty-start) (gptel-ui-refresh))
  (let ((table (cl-find-if (lambda (ov) (overlay-get ov 'gptel-ui-table))
                           (overlays-at (point)))))
    (unless table (user-error "No rendered table at point"))
    (save-restriction
      (widen)
      (let* ((beg (overlay-start table))
             (limit (overlay-end table))
             ;; Leave the separating newline in the transcript.  In particular,
             ;; streaming prose after it cannot become part of the edited range.
             (end (if (eq (char-before limit) ?\n) (1- limit) limit))
             (offset (min (- (point) beg) (- end beg)))
             (bounds (cons (copy-marker beg t) (copy-marker end)))
             (original (gptel-ui-table-edit--snapshot beg end))
             (read-only buffer-read-only)
             (draft (generate-new-buffer (format "*Table in %s*" (buffer-name)))))
        (with-current-buffer draft
          (gptel-ui-table-edit-mode)
          (let ((buffer-undo-list t))
            (insert (substring-no-properties original)))
          ;; A marker tracks each role boundary as the draft changes.  Text
          ;; copied from the draft never carries conversation metadata.
          (let ((pos 0) (len (length original)))
            (while (< pos len)
              (push (cons pos (copy-marker (1+ pos))) gptel-ui-table-edit--runs)
              (setq pos (next-single-property-change pos 'gptel original len))))
          (setq gptel-ui-table-edit--bounds bounds
                gptel-ui-table-edit--original original
                buffer-read-only read-only)
          (goto-char (+ (point-min) offset))
          (set-buffer-modified-p nil))
        (pop-to-buffer-same-window draft)))))

(defun gptel-ui-table-edit-cancel ()
  "Close this table draft and return to the chat."
  (interactive)
  (unless gptel-ui-table-edit--bounds (user-error "No table draft here"))
  (let ((draft (current-buffer))
        (chat (marker-buffer (car gptel-ui-table-edit--bounds))))
    (when chat (switch-to-buffer chat))
    (kill-buffer draft)))

(defun gptel-ui-table-edit--apply (beg original text runs)
  "Apply draft TEXT to ORIGINAL at BEG using its tracked role RUNS."
  ;; Diff each role separately.  Identical rows either side of a role
  ;; boundary must retain the role of the row the user kept.  Working from
  ;; the end keeps the remaining source offsets valid.
  (undo-boundary)
  (let ((group (prepare-change-group))
        (source-end (length original)) (draft-end (length text)))
    (atomic-change-group
      (dolist (run runs)
        (let ((source-start (car run)) (draft-start (1- (cdr run))))
          (unless (eq t (compare-strings original source-start source-end
                                         text draft-start draft-end))
            (let ((part (substring text draft-start draft-end))
                  (role (get-text-property source-start 'gptel original)))
              (when role
                (add-text-properties 0 (length part)
                                     (list 'gptel role 'front-sticky '(gptel)) part))
              (save-restriction
                (narrow-to-region (+ beg source-start) (+ beg source-end))
                ;; The thunk works on Emacs 29.  Bound diff time for large edits.
                (replace-region-contents (point-min) (point-max) (lambda () part) 0.2))))
          (setq source-end source-start draft-end draft-start))))
    (undo-amalgamate-change-group group)))

(defun gptel-ui-table-edit-finish ()
  "Apply the edited table to the chat as one undoable change and return."
  (interactive)
  (unless gptel-ui-table-edit--bounds (user-error "No table draft here"))
  (save-restriction
    (widen)
    (let ((original gptel-ui-table-edit--original)
          (runs gptel-ui-table-edit--runs)
          (text (buffer-substring-no-properties (point-min) (point-max)))
          (beg (car gptel-ui-table-edit--bounds))
          (end (cdr gptel-ui-table-edit--bounds)))
      (unless (equal text original)
        (unless (marker-buffer beg) (user-error "The original chat has been closed"))
        (with-current-buffer (marker-buffer beg)
          (barf-if-buffer-read-only)
          (save-restriction
            (widen)
            (unless (and (<= beg end)
                         (equal-including-properties original
                                                     (gptel-ui-table-edit--snapshot beg end)))
              (user-error "The original table changed while this draft was open"))
            (gptel-ui-table-edit--apply (marker-position beg) original text runs))))))
  (gptel-ui-table-edit-cancel))

(provide 'gptel-ui-table-edit)
;;; gptel-ui-table-edit.el ends here
