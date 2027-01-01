;;; gptel-ui-tools.el --- Quiet tool activity cards -*- lexical-binding: t; -*-

;; Package-Requires: ((emacs "29.1"))

;;; Commentary:

;; Style completed native gptel tool blocks without rewriting their contents,
;; taking ownership of their folding, or intercepting approval controls.
;; The chat renderer owns and removes the overlays returned by this module.

;;; Code:

(require 'gptel-ui-compat)
(require 'gptel-ui-canvas)

(require 'cl-lib)
(require 'subr-x)

(defgroup gptel-ui-tools nil
  "Tool activity in gptel conversations."
  :group 'convenience)

(defface gptel-ui-tool-header
  '((((class color) (background dark))
     (:inherit fixed-pitch :background "#14333e" :foreground "#83b9cf"
      :weight normal :slant normal :height 0.95 :extend t
      :underline nil :overline nil :box nil :inverse-video nil))
    (((class color) (background light))
     (:inherit fixed-pitch :background "#e8f0f4" :foreground "#376478"
      :weight normal :slant normal :height 0.95 :extend t
      :underline nil :overline nil :box nil :inverse-video nil))
    (t (:inherit fixed-pitch :weight bold)))
  "Compact activity row for a tool call."
  :group 'gptel-ui-tools)

(defface gptel-ui-tool-body
  '((((class color) (background dark))
     (:inherit fixed-pitch :background "#0c2e38" :weight normal
      :slant normal :height 0.95 :extend t :inverse-video nil
      :underline nil :overline nil :box nil))
    (((class color) (background light))
     (:inherit fixed-pitch :background "#f1f5f7" :weight normal
      :slant normal :height 0.95 :extend t :inverse-video nil
      :underline nil :overline nil :box nil))
    (t (:inherit fixed-pitch)))
  "Expanded tool details, distinct from quoted prose."
  :group 'gptel-ui-tools)

(defface gptel-ui-tool-label
  '((t (:inherit (gptel-ui-tool-body shadow) :weight bold :height 0.85)))
  "Small INPUT and OUTPUT captions within tool details."
  :group 'gptel-ui-tools)

(defvar gptel-tool-call-actions-map)
(declare-function org-cycle "org-cycle" (&optional arg))
(declare-function gptel-markdown-cycle-block "gptel" ())
(declare-function gptel-ui-refresh "gptel-ui" (&rest ignored))

(defun gptel-ui-tools--native-p (beg end)
  "Whether BEG through END contains a native gptel tool result."
  (let ((pos beg) found)
    (while (and (< pos end) (not found))
      (setq found (eq (car-safe (get-text-property pos 'gptel)) 'tool)
            pos (next-single-property-change pos 'gptel nil end)))
    found))

(defun gptel-ui-tools--approval-map-p (overlay)
  "Whether OVERLAY has the native approval keymap."
  (and (bound-and-true-p gptel-tool-call-actions-map)
       (eq (overlay-get overlay 'keymap) gptel-tool-call-actions-map)))

(defun gptel-ui-tools--approval-overlay-p (overlay)
  "Whether OVERLAY covers source text reserved for native approval controls."
  (and (or (overlay-get overlay 'gptel-tool)
           (gptel-ui-tools--approval-map-p overlay))
       (< (overlay-start overlay) (overlay-end overlay))))

(defun gptel-ui-tools--approval-p (beg end)
  "Whether native approval controls overlap BEG through END."
  (cl-some #'gptel-ui-tools--approval-overlay-p (overlays-in beg end)))

(defun gptel-ui-tools--dispatch-overlay-p (overlay)
  "Whether OVERLAY carries the native tool approval actions."
  (and (overlay-buffer overlay)
       (overlay-get overlay 'gptel-tool)
       (gptel-ui-tools--approval-map-p overlay)))

(defun gptel-ui-tools--approval-buffer (overlay)
  "Return the buffer where gptel displays the request for OVERLAY."
  ;; A worker can direct its prompt to a buffer other than INFO's :buffer.
  (let ((position (plist-get (overlay-get overlay 'info) :position)))
    (if (markerp position)
        (marker-buffer position)
      ;; Older gptel dispatchers carried the original prompt without INFO.
      (let ((prompt (car (ensure-list (overlay-get overlay 'prompt)))))
        (and (overlayp prompt) (overlay-buffer prompt))))))

(defun gptel-ui-tools--pending-approval-p (overlay)
  "Whether OVERLAY is a live dispatch overlay in its request's display buffer."
  (and (gptel-ui-tools--dispatch-overlay-p overlay)
       (eq (overlay-buffer overlay) (gptel-ui-tools--approval-buffer overlay))))

(defun gptel-ui-tools--detach-cloned-approval (dispatch overlays)
  "Remove the clone's copies of DISPATCH and its controls from OVERLAYS."
  ;; Cloning copies the overlays but leaves the dispatcher's references to
  ;; the source prompts and preview handles intact.  Never run their teardown
  ;; or change shared text.  Match each overlay handle to its shallow copy.
  (let ((base (buffer-base-buffer)))
    (dolist (part (append (ensure-list (overlay-get dispatch 'prompt))
                          (mapcar #'cadr (overlay-get dispatch 'previews))))
      (when (and (overlayp part) (overlay-buffer part)
                 (eq base (or (buffer-base-buffer (overlay-buffer part))
                              (overlay-buffer part))))
        (let ((copy (cl-find-if
                     (lambda (ov)
                       (and (equal (overlay-start ov) (overlay-start part))
                            (equal (overlay-end ov) (overlay-end part))
                            (not (cl-mismatch (overlay-properties ov)
                                              (overlay-properties part) :test #'eq))))
                     overlays)))
          (when copy (delete-overlay copy))))))
  (delete-overlay dispatch))

(defun gptel-ui-tools--approval-position (overlay)
  "Return a position at OVERLAY's prompt with native approval keys active."
  (let* ((start (overlay-start overlay))
         (end (overlay-end overlay))
         (position
          (cl-loop for prompt in (ensure-list (overlay-get overlay 'prompt))
                   when (and (overlayp prompt)
                             (eq (overlay-buffer prompt) (overlay-buffer overlay))
                             (<= start (overlay-start prompt) end))
                   minimize (overlay-start prompt))))
    ;; A custom tool preview can leave a zero-width prompt at the end of the
    ;; dispatch overlay.  Its keys are active only before that end.
    (max start (min (or position start) (1- end)))))

(defun gptel-ui-tools--approval-before-p (left right)
  "Whether LEFT precedes RIGHT by buffer name and prompt position.
Either overlay can be nil to compare against point in the current buffer."
  (let ((a (if left (overlay-buffer left) (current-buffer)))
        (b (if right (overlay-buffer right) (current-buffer))))
    (if (eq a b)
        (< (if left (gptel-ui-tools--approval-position left) (point))
           (if right (gptel-ui-tools--approval-position right) (point)))
      (string< (buffer-name a) (buffer-name b)))))

(defun gptel-ui-tools--buffer-overlays ()
  "Return all overlays in the current buffer, including outside narrowing."
  (let ((lists (overlay-lists)))
    (nconc (car lists) (cdr lists))))

(defun gptel-ui-tools-pending-approvals ()
  "Return live native tool approval overlays across all buffers.
Include hidden subagent buffers, even without `gptel-ui-mode'.  The stable
order is by buffer name, then prompt position; switching buffers does not
reorder the queue.  Each overlay represents one native approval group."
  (let (approvals)
    (dolist (buffer (buffer-list))
      (with-current-buffer buffer
        (dolist (overlay (gptel-ui-tools--buffer-overlays))
          (when (gptel-ui-tools--pending-approval-p overlay)
            (push overlay approvals)))))
    (sort approvals #'gptel-ui-tools--approval-before-p)))

(defvar gptel-ui-tools-navigation-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-c ]") #'gptel-ui-next-approval)
    (define-key map (kbd "C-c [") #'gptel-ui-previous-approval)
    map)
  "Navigation bindings for chat views and temporary visits to approvals.
Native approval actions continue to come from the original overlay.")

(defun gptel-ui-tools--keep-navigation-p ()
  "Keep temporary navigation through native approval and inspection actions."
  ;; Steering reads instructions in the minibuffer.  Its input is part of
  ;; the approval action; unrelated commands end the map before prompting.
  (or (minibufferp)
      (memq this-command '(gptel-ui-next-approval gptel-ui-previous-approval
                          gptel--accept-tool-calls gptel--reject-tool-calls
                          gptel--steer-tool-calls gptel--inspect-tool-calls
                          gptel--inspect-accept-tool-calls
                          gptel--inspect-reject-tool-calls
                          gptel--inspect-steer-tool-calls
                          gptel--inspect-quit-tool-calls
                          gptel-agent-allow-outside-access))))

(defun gptel-ui-next-approval (&optional previous)
  "Visit the next pending tool approval across all buffers, wrapping around.
Display the prompt in the selected window.
With PREVIOUS non-nil, visit the previous approval instead.  At the prompt,
native bindings for `gptel--accept-tool-calls', `gptel--reject-tool-calls',
`gptel--steer-tool-calls' and `gptel--inspect-tool-calls' remain available.
No tool is run by moving."
  (interactive)
  (let* ((approvals (gptel-ui-tools-pending-approvals))
         (ordered (if previous (reverse approvals) approvals))
         (target
          (or (cl-find-if
               (lambda (overlay)
                 (if previous (gptel-ui-tools--approval-before-p overlay nil)
                   (gptel-ui-tools--approval-before-p nil overlay)))
               ordered)
              (car ordered))))
    (unless target (user-error "No pending tool approvals"))
    (gptel-ui-tools-visit-approval target approvals)))

(defun gptel-ui-tools-visit-approval (target approvals)
  "Visit live approval TARGET in APPROVALS without taking an action."
  (unless (and (memq target approvals)
               (gptel-ui-tools--pending-approval-p target))
    (user-error "This approval is no longer pending"))
  (let ((switch-to-buffer-obey-display-actions nil))
    (switch-to-buffer (overlay-buffer target) nil t))
  (let ((destination (gptel-ui-tools--approval-position target)))
    ;; Native actions delete every preview from the first prompt to the
    ;; dispatch end.  The preceding response can stay outside narrowing.
    (unless (<= (point-min) destination (overlay-end target) (point-max))
      (widen))
    (goto-char destination))
  ;; Hidden worker buffers need not run either gptel or Atelier mode.
  ;; Keep cycling available there without changing their modes or keymaps.
  (unless (or (bound-and-true-p gptel-ui-mode)
              (and (eq (key-binding (kbd "C-c ]")) #'gptel-ui-next-approval)
                   (eq (key-binding (kbd "C-c [")) #'gptel-ui-previous-approval)))
    (set-transient-map gptel-ui-tools-navigation-map
                       #'gptel-ui-tools--keep-navigation-p))
  (message "Approval %d/%d in %s: C-c C-c accept, C-c C-k cancel"
           (1+ (cl-position target approvals)) (length approvals) (buffer-name))
  target)

(defun gptel-ui-previous-approval ()
  "Visit the previous pending tool approval across all buffers."
  (interactive)
  (gptel-ui-next-approval t))

(defconst gptel-ui-tools--read-limit 16384
  "Maximum number of source characters to pass to the Lisp reader.")

(defun gptel-ui-tools--large-metadata (beg end)
  "Locate an oversized native call in BEG to END without reading its payload.
Keep only short arguments for identifying the call.  In particular, HTML
may contain arbitrary blank lines, closing fences and JSON lookalikes."
  (save-excursion
    (save-restriction
      (narrow-to-region beg end)
      (goto-char beg)
      (when (looking-at (rx "(:name \"" (group (1+ (any alnum "_.-"))) "\" :args ("))
        (let ((name (match-string-no-properties 1))
              (pos (match-end 0))
              (parse-sexp-lookup-properties nil)
              (syntax-propertize-function nil)
              args)
          (with-syntax-table emacs-lisp-mode-syntax-table
            ;; Native arguments are a short plist or a positional list.
            ;; Scan past long values in place, keeping key/value alignment.
            (goto-char pos)
            (while (and (< (length args) 32) (not (looking-at-p "))")))
              (let ((next (scan-sexps (point) 1)))
                (push (when (<= (- next (point)) 256)
                        (car (read-from-string
                              (buffer-substring-no-properties (point) next))))
                      args)
                (goto-char next)
                (skip-chars-forward " \n\t")))
            (when (looking-at-p "))")
              (cons (list :name name :args (nreverse args) :large t)
                    (+ 2 (point))))))))))

(defun gptel-ui-tools--metadata (beg end)
  "Read the bounded native metadata at BEG, before END, without evaluation.
Return (PLIST . POSITION) where POSITION ends the serialized metadata."
  (condition-case nil
      (let* ((read-circle nil)
             (limit (min end (+ beg gptel-ui-tools--read-limit)))
             (text (buffer-substring-no-properties beg limit)))
        (condition-case nil
            (pcase-let ((`(,value . ,length) (read-from-string text)))
              (when (and (proper-list-p value) (eq (car value) :name)
                         (stringp (plist-get value :name)) (plist-member value :args))
                (cons value (+ beg length))))
          (end-of-file (and (< limit end) (gptel-ui-tools--large-metadata beg end)))))
    (error nil)))

(defun gptel-ui-tools--input (args)
  "Return a readable, bounded presentation of native ARGS."
  (let ((print-length 40) (print-level 8))
    (cond
     ((null args) "No arguments")
     ((stringp args) args)
     ((and (proper-list-p args) (keywordp (car args)))
      (let (lines)
        (while args
          (let ((key (pop args)) (value (pop args)))
            (push (format "%s: %s" (string-remove-prefix ":" (format "%s" key))
                          (if (stringp value) value (prin1-to-string value))) lines)))
        (string-join (nreverse lines) "\n")))
     ((proper-list-p args)
      (mapconcat (lambda (value) (if (stringp value) value (prin1-to-string value))) args "\n"))
     (t (prin1-to-string args)))))

(defun gptel-ui-tools--shorten (string limit)
  "Keep STRING within LIMIT characters, counting any ellipsis."
  (if (<= (length string) limit) string
    (concat (substring string 0 (1- limit)) "…")))

(defun gptel-ui-tools--summary (info metadata)
  "Return (NAME SUMMARY INPUT) from fence INFO and parsed METADATA.
INPUT is nil for a fence alone or when displaying the original arguments."
  ;; The Lisp reader can restore text properties on serialized strings.
  ;; Keep display substitutions and keymaps out of both the header and body.
  (let* ((name (and metadata (substring-no-properties (plist-get (car metadata) :name))))
         (args (plist-get (car metadata) :args))
         (large (plist-get (car metadata) :large))
         ;; Leave Canvas source in its native fold.  Never copy app HTML
         ;; or potentially private arguments into display properties.
         (input (and metadata (not large) (not (equal name "Canvas"))
                     (substring-no-properties (gptel-ui-tools--input args))))
         (summary (if large "Large input · expand for source" (and args input))))
    (unless metadata
      (setq info (string-trim (string-remove-prefix "tool" (string-trim info))))
      (when (string-match "\\`(\\([^()[:space:]]+\\)[ \t]*\\(.*\\)" info)
        (setq name (match-string-no-properties 1 info)
              summary (string-remove-suffix ")" (match-string-no-properties 2 info)))))
    (list (gptel-ui-tools--shorten (or name "Tool") 64)
          (if (equal name "Canvas") ""
            (string-trim (replace-regexp-in-string
                          "[\n\r\t ]+" " " (gptel-ui-tools--shorten (or summary "") 160))))
          input)))

(defun gptel-ui-tools--width ()
  "Available header width in columns, leaving space for the fold marker."
  (let* ((windows (get-buffer-window-list (current-buffer) nil t))
         (columns (if windows
                      (cl-loop for window in windows minimize
                               (/ (window-body-width window t)
                                  (max 1 (window-font-width window 'gptel-ui-tool-header))))
                    (window-body-width))))
    (max 12 (- columns 5))))

(defun gptel-ui-tools--caption (name summary folded)
  "Fit the tool NAME and SUMMARY in a header reflecting FOLDED state."
  (let ((caption (concat "  " (if folded "▸" "▾") "  TOOL  ·  " name
                         (unless (string-empty-p summary) (concat "   " summary)))))
    (propertize (truncate-string-to-width caption (gptel-ui-tools--width) nil nil "…")
                'face 'gptel-ui-tool-header)))

(defun gptel-ui-tools-toggle (&optional event)
  "Toggle native tool details at point or mouse EVENT."
  (interactive (list (when (mouse-event-p last-input-event) last-input-event)))
  (when event (mouse-set-point event))
  (let ((header (cl-find-if
                 (lambda (ov) (overlay-get ov 'gptel-ui-tool-header))
                 (overlays-at (point)))))
    (unless header (user-error "No tool activity header at point"))
    (when (gptel-ui-tools--approval-p (overlay-start header) (overlay-end header))
      (user-error "Use the pending tool approval controls first"))
    (goto-char (overlay-start header))
    (cond ((derived-mode-p 'org-mode) (org-cycle))
          ((fboundp 'gptel-markdown-cycle-block) (gptel-markdown-cycle-block))
          (t (user-error "Native gptel block folding is unavailable")))
    (when (fboundp 'gptel-ui-refresh) (gptel-ui-refresh))))

(defvar gptel-ui-tools-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "RET") #'gptel-ui-tools-toggle)
    (define-key map [mouse-1] #'gptel-ui-tools-toggle)
    map)
  "Native-fold toggle bindings for tool result headers.")

(defun gptel-ui-tools-render-block (beg opening-end body-beg close-beg end info)
  "Return display overlays for a native tool block from BEG to END.
OPENING-END ends the opening line, BODY-BEG starts its details, and CLOSE-BEG
starts the closing line, or is nil for an incomplete block.  INFO is the
opening fence's description.  Native text, role properties, fold state and
approval overlays remain untouched.  The caller owns the returned overlays."
  (save-excursion
    (save-match-data
      (let ((body-end (or close-beg end)) overlays)
        (when (gptel-ui-tools--native-p body-beg body-end)
          (cl-labels ((decorate (start finish &rest properties)
                        (let ((ov (make-overlay start finish nil nil nil)))
                          (overlay-put ov 'gptel-ui-tool t)
                          (overlay-put ov 'evaporate t)
                          (while properties
                            (overlay-put ov (pop properties) (pop properties)))
                          (push ov overlays)
                          ov)))
            (pcase-let* ((metadata (gptel-ui-tools--metadata body-beg body-end))
                         (`(,name ,summary ,input) (gptel-ui-tools--summary info metadata))
                         (folded (invisible-p body-beg))
                         (header (decorate beg opening-end
                                           'display (gptel-ui-tools--caption name summary folded)
                                           'face 'gptel-ui-tool-header
                                           'invisible (unless (eq buffer-invisibility-spec t)
                                                        'gptel-ui-visible)
                                           'priority 25
                                           'gptel-ui-block-opening t
                                           'gptel-ui-tool-header t)))
              ;; A pending approval can span earlier result blocks.  A new
              ;; keymap there would otherwise shadow the approval's C-c keys.
              (when (and close-beg (not (gptel-ui-tools--approval-p beg opening-end)))
                (overlay-put header 'keymap gptel-ui-tools-map)
                (overlay-put header 'mouse-face 'highlight)
                (overlay-put header 'help-echo
                             (concat name "  " summary
                                     "\nRET or click: expand/collapse native tool details"))
                ;; Give each link its own source position so keyboard users
                ;; can move across the folded header with ordinary C-f.
                (when-let* (((equal name "Canvas"))
                            (prefix (if folded "  ▸ Canvas  " "  ▾ Canvas  "))
                            (actions (gptel-ui-canvas-actions
                                      body-beg body-end metadata
                                      (- (gptel-ui-tools--width) (length prefix))))
                            (pos (- opening-end (length actions)))
                            ((> pos beg)))
                  (move-overlay header beg pos)
                  (overlay-put header 'display (propertize prefix 'face 'gptel-ui-tool-header))
                  (pcase-dolist (`(,id ,action ,label ,hint) actions)
                    (decorate pos (1+ pos)
                              'display (propertize label 'face '(link gptel-ui-tool-header))
                              'invisible (overlay-get header 'invisible)
                              'priority 25 'mouse-face 'highlight 'help-echo hint
                              'keymap gptel-ui-canvas-map
                              'gptel-ui-canvas-id id 'gptel-ui-canvas-action action)
                    (cl-incf pos))))
              (when (< body-beg body-end)
                (decorate body-beg body-end 'face 'gptel-ui-tool-body
                          ;; The opening fence can repeat the arguments.
                          'gptel-ui-copy-tool (cons beg end)
                          'line-prefix "   │  " 'wrap-prefix "   │  " 'priority 2))
              (if metadata
                  (let ((input-end (cdr metadata)))
                    (if input
                        (decorate body-beg input-end 'priority 15
                                  'display (concat
                                            (propertize "INPUT\n" 'face 'gptel-ui-tool-label)
                                            (propertize input 'face 'gptel-ui-tool-body)))
                      (decorate body-beg (1+ body-beg) 'priority 15
                                'before-string (propertize "INPUT · original source\n"
                                                           'face 'gptel-ui-tool-label)))
                    (goto-char input-end)
                    (skip-chars-forward " \t\n" body-end)
                    (when (< (point) body-end)
                      (decorate (point) (1+ (point)) 'priority 15
                                'before-string (propertize "OUTPUT\n" 'face 'gptel-ui-tool-label))))
                (when (< body-beg body-end)
                  (decorate body-beg (1+ body-beg) 'priority 15
                            'before-string (propertize "DETAILS\n" 'face 'gptel-ui-tool-label))))
              (when close-beg
                (decorate close-beg end 'priority 25 'face 'gptel-ui-tool-body
                          'display (propertize "   ╰────────────────────"
                                               'face 'gptel-ui-tool-label))))))
        (nreverse overlays)))))

(provide 'gptel-ui-tools)
;;; gptel-ui-tools.el ends here
