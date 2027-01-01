;;; gptel-ui-canvas.el --- Chat-scoped Canvas links -*- lexical-binding: t; -*-

;; Package-Requires: ((emacs "29.1"))

;;; Commentary:

;; A completed native Canvas result is only a hint.  Get the actual title
;; and availability from Agent in the current chat, including on activation.
;; Never store a live app, launch URL, grant or browser key in a decoration.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'json)

(declare-function gptel-agent-canvas-reference "gptel-agent-canvas" (id))
(declare-function gptel-agent-canvas-visit "gptel-agent-canvas" (id &optional display))
(declare-function gptel-canvas-history "gptel-canvas" (id number))
(declare-function gptel-canvas--choose-version "gptel-canvas" (id prompt))
(declare-function gptel-ui-refresh "gptel-ui" (&rest ignored))

(defvar gptel-ui-canvas--references nil
  "Reference cache bound only while rendering one chat's tool blocks.")

(defun gptel-ui-canvas--reference (id)
  "Ask Agent to identify ID in this chat, tolerating absent or older hosts."
  (when (and (stringp id)
             (string-match-p (rx string-start (repeat 1 64 (any alnum "_-")) string-end) id)
             (fboundp 'gptel-agent-canvas-reference))
    (ignore-errors
      (let ((ref (gptel-agent-canvas-reference (substring-no-properties id))))
        (when (and (equal (plist-get ref :id) id)
                   (stringp (plist-get ref :title))
                   (memq (plist-get ref :status) '(online offline saved unavailable)))
          ref)))))

(defun gptel-ui-canvas--render-reference (id)
  "Resolve ID at most once per rendering pass, even for closed saved apps.
Agent may need to read a complete saved file for its title.  Activation
always uses a fresh `gptel-ui-canvas--reference' lookup."
  (when (stringp id)
    (if (not gptel-ui-canvas--references)
        (gptel-ui-canvas--reference id)
      (let ((ref (gethash id gptel-ui-canvas--references 'missing)))
        (if (eq ref 'missing)
            (puthash id (gptel-ui-canvas--reference id) gptel-ui-canvas--references)
          ref)))))

(defun gptel-ui-canvas--result-id (args result)
  "Find the single app named by successful Canvas ARGS and JSON RESULT.
Results of invoked browser actions can contain arbitrary IDs.  Only the
requested app identifies such a call."
  (when (proper-list-p args)
    (let* ((named (keywordp (car args)))
           (action (if named (plist-get args :action) (car args)))
           (id (if named (plist-get args :id) (cadr args)))
           (object (and (hash-table-p result) result)))
      (unless (and object (gethash "error" object))
        (pcase action
          ("invoke" id)
          ("read" (and object (stringp (gethash "html" object)) id))
          ("save" (and object (equal id (gethash "saved" object)) id))
          ("create" (and object (gethash "id" object)))
          ("whiteboard"
           ;; Agent treats empty or null IDs as requests for the current board.
           (let ((board (and object (gethash "id" object))))
             (and (stringp board) (not (string-blank-p board))
                  (or (member id '(nil :null "")) (equal id board))
                  board)))
          ((or "open" "actions" "inspect" "screenshot" "update" "edit" "restore" "patch")
           (and object (equal id (gethash "id" object)) id)))))))

(defun gptel-ui-canvas--result (beg end metadata)
  "Return a validated reference for METADATA in one native tool at BEG..END.
Decline incomplete, ambiguous or very large results.  Never search HTML
or other free-form text for the ID."
  (when (and (equal (plist-get (car metadata) :name) "Canvas")
             (fboundp 'gptel-agent-canvas-reference)
             (fboundp 'gptel-agent-canvas-visit)
             (<= (- end (cdr metadata)) 65536))
    (save-excursion
      (goto-char end)
      (skip-chars-backward " \t\r\n" (cdr metadata))
      (let ((limit (point)) (role (get-text-property beg 'gptel)) (pos beg))
        (goto-char (cdr metadata))
        (when (and (eq (car-safe role) 'tool)
                   (> (skip-chars-forward " \t\r\n" limit) 0)
                   (< (point) limit)
                   (progn
                     (while (and (< pos limit) (equal (get-text-property pos 'gptel) role))
                       (setq pos (next-single-property-change pos 'gptel nil limit)))
                     (= pos limit)))
          (when-let* ((result (ignore-errors
                                (json-parse-string (buffer-substring-no-properties
                                                    (point) limit))))
                      (id (gptel-ui-canvas--result-id (plist-get (car metadata) :args)
                                                      result)))
            (gptel-ui-canvas--render-reference id)))))))

(defun gptel-ui-canvas--title (title)
  "Return plain TITLE on one line, omitting URLs and host credentials."
  (let ((plain (substring-no-properties title)))
    (if (or (string-blank-p plain)
            (string-match-p (rx (or "://" (repeat 64 xdigit))) plain))
        "Canvas"
      (string-trim (replace-regexp-in-string "[[:cntrl:]\u202a-\u202e\u2066-\u2069]+" " " plain)))))

(defun gptel-ui-canvas-actions (beg end metadata width)
  "Return title and action segments for a native call at BEG..END.
METADATA identifies the call.  WIDTH is the available space in columns.
Each segment is (ID ACTION LABEL HINT)."
  (when-let* ((ref (gptel-ui-canvas--result beg end metadata)))
    (let* ((id (substring-no-properties (plist-get ref :id)))
           (title (gptel-ui-canvas--title (plist-get ref :title)))
           (status (pcase (plist-get ref :status)
                     ('online "connected") ('offline "disconnected")
                     ('saved "closed · saved") ('unavailable "needs attachment")))
           (history (and (not (equal id "runner"))
                         (fboundp 'gptel-canvas-history)
                         (fboundp 'gptel-canvas--choose-version)))
           (columns (max 8 (- width (length status) (if history 34 25)))))
      (append
       (list (list id 'xwidget (concat (truncate-string-to-width title columns nil nil "…")
                                      " · " status)
                   "RET opens beside the chat. C-u RET opens in the browser.")
             (list id 'xwidget "  Open beside" "Show Canvas beside the chat in WebKit")
             (list id 'browser "  Browser" "Open Canvas in the external browser"))
       (when history
         (list (list id 'history "  History" "Inspect a saved version without running it")))))))

(defun gptel-ui-canvas--check (id)
  "Require a current reference to ID before following a card."
  (let ((ref (gptel-ui-canvas--reference id)))
    (unless (and ref (not (eq (plist-get ref :status) 'unavailable)))
      (user-error "Canvas unavailable here.  Check the library or attach it explicitly"))))

(defun gptel-ui-canvas-activate (&optional event external)
  "Visit the Canvas action at point or mouse EVENT.
With prefix EXTERNAL, open a view in the external browser."
  (interactive (list (when (mouse-event-p last-input-event) last-input-event)
                     current-prefix-arg))
  (let ((pos (and event (event-start event))))
    (with-selected-window (if pos (posn-window pos) (selected-window))
      (save-excursion
        (let* ((at (if pos (posn-point pos) (point)))
               (card (and (integerp at)
                          (cl-find-if (lambda (ov) (overlay-get ov 'gptel-ui-canvas-id))
                                      (overlays-at at))))
               (id (and card (overlay-get card 'gptel-ui-canvas-id)))
               (action (and card (overlay-get card 'gptel-ui-canvas-action))))
          (unless id (user-error "No Canvas action here"))
          ;; An edit or a new approval may have overtaken the renderer's
          ;; timer.  Never let a click on the previous row change targets.
          (when (bound-and-true-p gptel-ui--dirty-start)
            (gptel-ui-refresh))
          (unless (and (equal id (get-char-property at 'gptel-ui-canvas-id))
                       (eq action (get-char-property at 'gptel-ui-canvas-action))
                       (not (get-char-property at 'gptel-tool)))
            (user-error "Canvas card changed.  Choose it again"))
          (gptel-ui-canvas--check id)
          (pcase action
            ('history
             (unless (and (fboundp 'gptel-canvas--choose-version)
                          (fboundp 'gptel-canvas-history))
               (user-error "Canvas history unavailable"))
             (let ((version (gptel-canvas--choose-version id "Inspect version: ")))
               (gptel-ui-canvas--check id)
               (gptel-canvas-history id version)))
            ((or 'browser 'xwidget)
             (unless (fboundp 'gptel-agent-canvas-visit)
               (user-error "Canvas support unavailable"))
             (gptel-agent-canvas-visit id (if external 'browser action)))))))))

(defvar gptel-ui-canvas-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "RET") #'gptel-ui-canvas-activate)
    ;; A plain click should leave the draft point where it was.
    (define-key map [down-mouse-1] #'ignore)
    (define-key map [mouse-1] #'gptel-ui-canvas-activate)
    map)
  "Commands on a Canvas title or action, separate from the fold toggle.")

(provide 'gptel-ui-canvas)
;;; gptel-ui-canvas.el ends here
