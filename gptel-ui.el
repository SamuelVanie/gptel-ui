;;; gptel-ui.el --- A quiet, readable gptel workspace -*- lexical-binding: t; -*-

;; Version: 0.1.0
;; Keywords: convenience
;; Package-Requires: ((emacs "29.1"))

;;; Commentary:

;; Optional presentation for gptel chats in plain text, Org, or Markdown.
;; Enable `gptel-ui-global-mode' to dress existing and future chats.
;; All decorations are overlays: transcripts, role properties, and undo remain
;; untouched.  C-c C-v toggles source, C-c C-n / C-c C-p move between turns.

;;; Code:

(require 'gptel-ui-compat)

(require 'cl-lib)
(require 'subr-x)
(require 'face-remap)
(require 'gptel-ui-links)
(require 'gptel-ui-tables)
(require 'gptel-ui-tools)
(require 'gptel-ui-attention)

(defgroup gptel-ui nil
  "Readable conversations without changing their contents."
  :group 'convenience :prefix "gptel-ui-")

(defcustom gptel-ui-width 100
  "Preferred reading width, in columns, including the side padding."
  :type 'integer :group 'gptel-ui)

(defcustom gptel-ui-refresh-delay 0.18
  "Seconds between display updates while a response is streaming."
  :type 'number :group 'gptel-ui)

(defcustom gptel-ui-assistant-name "Assistant"
  "Fallback name for responses without a named response prefix."
  :type 'string :group 'gptel-ui)

(defcustom gptel-ui-header-details nil
  "Whether to retain gptel's backend, model and prompt header controls.
The compact header always retains the native request status and highlights
pending tool approvals across conversations.  Re-enable `gptel-ui-mode'
after changing this option."
  :type 'boolean :group 'gptel-ui)

(defface gptel-ui-user
  '((t (:inherit font-lock-keyword-face :weight bold :height 0.95)))
  "Speaker label for the user's messages." :group 'gptel-ui)
(defface gptel-ui-assistant
  '((t (:inherit font-lock-function-name-face :weight bold :height 0.95)))
  "Speaker label for assistant responses." :group 'gptel-ui)
(defface gptel-ui-heading
  '((t (:inherit default :weight bold :height 1.18)))
  "Section heading." :group 'gptel-ui)
(defface gptel-ui-subheading
  '((t (:inherit default :weight semi-bold :height 1.06)))
  "Smaller section heading." :group 'gptel-ui)
(defface gptel-ui-muted
  '((t (:inherit shadow :height 0.9)))
  "Secondary information and structural punctuation." :group 'gptel-ui)
(defface gptel-ui-code
  '((((class color) (background dark))
     (:inherit fixed-pitch :background "#12333b" :extend t :weight normal :slant normal))
    (((class color) (background light))
     (:inherit fixed-pitch :background "#edf2f3" :extend t :weight normal :slant normal))
    (t (:inherit fixed-pitch)))
  "Code panel, keeping syntax highlighting from the major mode."
  :group 'gptel-ui)
(defface gptel-ui-code-label
  '((t (:inherit (gptel-ui-code shadow) :height 0.9 :weight bold)))
  "Language caption on a code panel." :group 'gptel-ui)
(defface gptel-ui-inline-code
  '((t (:inherit (fixed-pitch font-lock-constant-face))))
  "Inline code." :group 'gptel-ui)
(defface gptel-ui-report
  '((t (:inherit font-lock-type-face :weight bold)))
  "Discussion report caption." :group 'gptel-ui)
(defface gptel-ui-quote
  '((t (:inherit font-lock-doc-face :slant italic)))
  "Quoted prose." :group 'gptel-ui)
(defface gptel-ui-approval
  '((t (:inherit warning :weight bold)))
  "Pending tool approvals in the conversation header." :group 'gptel-ui)

(defvar gptel-mode)
(defvar gptel-use-header-line)
(defvar gptel--request-alist)
(defvar gptel--fsm-last)
(defvar gptel-agent--runs)
(defvar gptel-agent-discussion--requests)
(defvar gptel-prompt-prefix-alist)
(defvar gptel-response-prefix-alist)
(defvar gptel-ui-mode)
(declare-function gptel-highlight-mode "gptel" (&optional arg))
(declare-function gptel-fsm-p "gptel-request" (fsm))
(declare-function gptel-fsm-state "gptel-request" (fsm))
(declare-function gptel-fsm-info "gptel-request" (fsm))
(declare-function gptel-agent-discussion--active-p "gptel-agent-discussion" (fsm))
(declare-function gptel-agent-discussion-report-end "gptel-agent-discussion"
                  (event-id discussion-id beg))
(declare-function gptel-agent-next-question "gptel-agent-tools" (&optional previous))
(declare-function gptel-agent-plan-review "gptel-agent" (&optional external))

(defvar-local gptel-ui--overlays nil)
(cl-defstruct (gptel-ui--render-cache (:constructor gptel-ui--make-render-cache))
  tick directory mode exclusions table-width table-ranges)
(defvar-local gptel-ui--render-cache nil
  "Context of the last completed table and link render in this view.")
(defvar-local gptel-ui--dirty-start nil
  "Start of the earliest edited source line since the last refresh, or nil.")
(defvar-local gptel-ui--timer nil)
(defvar-local gptel-ui--saved nil)
(defvar-local gptel-ui--face-cookie nil)
(defvar-local gptel-ui--window-margins nil)
(defvar-local gptel-ui--source nil)
(defvar-local gptel-ui--expanded-reports nil)
(defvar-local gptel-ui--incomplete-replies nil
  "Marker pairs for interrupted responses in this chat.")
(defvar-local gptel-ui--excluded nil)
(defvar-local gptel-ui--indexed-ranges nil)
(defvar-local gptel-ui--range-index [])
(defvar-local gptel-ui--turns nil)
(defvar-local gptel-ui--tool-starts nil)
(defvar-local gptel-ui--tool-response-starts nil)
(defvar-local gptel-ui--highlight-was-on nil)
(defvar-local gptel-ui--native-header nil)
(defvar-local gptel-ui--installed-header nil)
(defvar-local gptel-ui--clone-state nil)
(defvar gptel-ui--creating-inline-prompt nil
  "Non-nil while `gptel-inline' creates its indirect prompt buffer.")
(defvar gptel-ui--text-views (make-hash-table :test #'eq)
  "Enabled presentation buffers indexed by their shared base buffer.")
(defvar gptel-ui--approval-cache nil)
(defvar gptel-ui--approval-cache-dirty t)
(defvar gptel-ui--watching-approvals nil)
(defvar gptel-ui--requests (make-hash-table :test #'eq :weakness 'key)
  "Outstanding request FSMs.  A paused value marks explicitly cancelled tools.")

(defconst gptel-ui--approval-functions
  '(gptel--display-tool-calls gptel--accept-tool-calls
    gptel--reject-tool-calls gptel--steer-tool-calls)
  "Native operations that change pending approval prompts.")

(defun gptel-ui--overlay (beg end &rest properties)
  "Create an owned overlay from BEG to END with PROPERTIES."
  (let ((ov (make-overlay beg end nil nil nil)))
    (overlay-put ov 'gptel-ui t)
    (overlay-put ov 'evaporate t)
    (while properties
      (overlay-put ov (pop properties) (pop properties)))
    (push ov gptel-ui--overlays)
    ov))

(defun gptel-ui--clear (&optional keep-cached)
  "Remove owned overlays, preserving links and tables when KEEP-CACHED."
  (setq gptel-ui--overlays
        (cl-delete-if-not
         (lambda (ov)
           (if (and keep-cached (overlay-buffer ov)
                    (or (overlay-get ov 'gptel-ui-links)
                        (overlay-get ov 'gptel-ui-tables)))
               (progn
                 ;; Tool response spacing is recomputed on every refresh.
                 (when (overlay-get ov 'gptel-ui-tool-gap)
                   (overlay-put ov 'before-string nil)
                   (overlay-put ov 'gptel-ui-tool-gap nil))
                 t)
             (delete-overlay ov)
             nil))
         gptel-ui--overlays))
  (unless keep-cached
    (setq gptel-ui--render-cache nil gptel-ui--dirty-start nil))
  (setq gptel-ui--turns nil
        gptel-ui--tool-starts nil
        gptel-ui--tool-response-starts nil
        gptel-ui--excluded nil
        gptel-ui--indexed-ranges nil
        gptel-ui--range-index []))

(defun gptel-ui--sort-ranges (ranges)
  "Sort RANGES in place by start position, then by end position."
  (sort ranges (lambda (a b)
                 (if (= (car a) (car b))
                     (< (cdr a) (cdr b))
                   (< (car a) (car b))))))

(defun gptel-ui--excluded-p (beg end)
  "Find an excluded range overlapping BEG through END in logarithmic time."
  (unless (eq gptel-ui--indexed-ranges gptel-ui--excluded)
    (setq gptel-ui--indexed-ranges gptel-ui--excluded
          gptel-ui--range-index
          (vconcat (gptel-ui--sort-ranges (copy-sequence gptel-ui--excluded)))))
  (gptel-ui-links--overlap-p beg end gptel-ui--range-index))

(defun gptel-ui--skip-p (beg end)
  "Whether BEG through END overlaps code or native tool content."
  (or (gptel-ui-tools--approval-p beg end)
      (let ((pos beg) found)
        (while (and (< pos end) (not found))
          (let ((role (get-text-property pos 'gptel)))
            (setq found (and role (not (eq role 'response)))))
          (setq pos (next-single-property-change pos 'gptel nil end)))
        found)
      (gptel-ui--excluded-p beg end)))

(defun gptel-ui--reasoning-bounds (org closing)
  "Return (CLOSE-BEG . END) for native reasoning starting at point.
ORG selects Org wrappers, and CLOSING matches the closing delimiter.
After an abort CLOSE-BEG is nil and END stops before the next prompt."
  (let (close-beg end)
    (while (not end)
      ;; Both ignored and included reasoning are tagged.  Markdown wrappers
      ;; are ignored too, so a closing fence can end the same property run.
      (goto-char (or (text-property-any (point) (point-max) 'gptel nil)
                     (point-max)))
      (let ((limit (point)))
        (if (and (not org) (not (bolp))
                 (save-excursion (beginning-of-line) (looking-at closing)))
            (beginning-of-line)
          ;; Org wrappers and non-streaming separators are untagged.
          (skip-chars-forward " \t\r\n"))
        (cond
         ((and (eq (get-text-property (point) 'gptel) (unless org 'ignore))
               (looking-at closing))
          (setq close-beg (point) end (match-end 0)))
         ;; A tool result can interrupt reasoning.  Cross only its native
         ;; wrappers, never arbitrary untagged text between two responses.
         ((and (looking-at "^\\(?:#\\+begin_tool\\|```+ tool\\) .*$")
               (eq (car-safe (get-text-property (match-end 0) 'gptel)) 'tool))
          (goto-char (match-end 0)))
         ((and org (> limit (point-min))
               (eq (car-safe (get-text-property (1- limit) 'gptel)) 'tool)
               (looking-at "^#\\+end_tool\n"))
          (goto-char (match-end 0)))
         (t (setq end limit)))))
    (cons close-beg end)))

(defun gptel-ui--blocks ()
  "Give code, quotations and native tools distinct visual treatments."
  (goto-char (point-min))
  (let ((case-fold-search t) (role-end (point-min))
        (gptel-ui-canvas--references (make-hash-table :test #'equal)))
    (while (re-search-forward
            "^[ \t]*\\(```+\\|~~~+\\|#\\+begin_\\([[:alnum:]_]+\\)\\)\\([^\n]*\\)$" nil t)
      (let* ((beg (line-beginning-position))
             (opening-end (line-end-position))
             (fence-beg (match-beginning 1))
             (fence (match-string-no-properties 1))
             (kind (match-string-no-properties 2))
             (info (string-trim (match-string-no-properties 3)))
             (tool (or (equal (downcase (or kind "")) "tool")
                       (string-match-p "\\`tool\\b" info)))
             (code (or (null kind) (member (downcase kind) '("src" "example"))))
             (closing (if kind
                          (concat "^[ \t]*#\\+end_" (regexp-quote kind) "[ \t]*$")
                        (format "^[ \t]*%s\\{%d,\\}[ \t]*$"
                                (regexp-quote (substring fence 0 1)) (length fence))))
             (body-beg (min (point-max) (1+ opening-end)))
             close-beg end)
        (forward-line 1)
        (let ((role (get-text-property body-beg 'gptel))
              (opening-role (get-text-property fence-beg 'gptel)))
          (cond
           ((if kind
                (and (equal (downcase kind) "reasoning") (null opening-role)
                     (memq role '(ignore response)))
              (and (equal (downcase info) "reasoning") (eq opening-role 'ignore)))
            (pcase-setq `(,close-beg . ,end) (gptel-ui--reasoning-bounds kind closing)))
           ((and tool (eq (car-safe role) 'tool))
            ;; Native results can contain arbitrary fences.  Their role
            ;; boundary, not a fence in the output, ends the tool body.
            (while (and (< (point) (point-max))
                        (equal (get-text-property (point) 'gptel) role))
              (goto-char (next-single-property-change
                          (point) 'gptel nil (point-max))))
            (setq end (point))
            ;; gptel puts this separator newline outside the tool role.
            (when (eq (char-after) ?\n) (forward-char))
            (when (and (bolp)
                       (memq (get-text-property (point) 'gptel) '(nil ignore))
                       (looking-at closing))
              (setq close-beg (point) end (match-end 0))))
           (t
            ;; Ordinary blocks belong to the message that opened them.
            ;; Reuse the limit for blocks in the same run.
            (let ((limit (point-max)))
              (when (memq opening-role '(nil response))
                (when (<= role-end fence-beg)
                  (setq role-end (next-single-property-change
                                  fence-beg 'gptel nil (point-max))))
                (setq limit role-end))
              (if (and (<= (point) limit) (re-search-forward closing limit t))
                  (setq close-beg (line-beginning-position) end (line-end-position))
                (setq end limit))))))
        (push (cons beg end) gptel-ui--excluded)
        (when tool
          (let ((decorations (gptel-ui-tools-render-block
                              beg opening-end body-beg close-beg end info)))
            (when decorations
              (push beg gptel-ui--tool-starts)
              (setq gptel-ui--overlays
                    (nconc decorations gptel-ui--overlays)))))
        (when (equal (downcase (or kind "")) "quote")
          (gptel-ui--overlay
           beg opening-end 'display (propertize "❝" 'face 'gptel-ui-quote)
           'face '(:inherit default :underline nil :overline nil :box nil)
           'invisible (unless (eq buffer-invisibility-spec t) 'gptel-ui-visible)
           'priority 20 'gptel-ui-block-opening t)
          (when close-beg
            (gptel-ui--overlay
             close-beg end 'display (propertize "❞" 'face 'gptel-ui-muted)
             'face '(:inherit default :underline nil :overline nil :box nil)
             'priority 20))
          (when (< body-beg (or close-beg end))
            (let ((rail (propertize "  │  " 'face 'gptel-ui-muted)))
              (gptel-ui--overlay
               body-beg (or close-beg end) 'face 'gptel-ui-quote
               'line-prefix rail 'wrap-prefix rail 'priority 2
               'gptel-ui-quotation t))))
        (when (and code (not tool))
          (gptel-ui--overlay beg end 'face 'gptel-ui-code 'priority 1)
          (gptel-ui--overlay
           beg opening-end 'face
           '(:inherit gptel-ui-code-label :underline nil :overline nil :box nil)
           'display
           (propertize (concat "  ┌  " (if (string-empty-p info) (or kind "code") info))
                       'face 'gptel-ui-code-label) 'priority 20
           'gptel-ui-code-opening t)
          (when close-beg
            (gptel-ui--overlay
             close-beg end 'face
             '(:inherit gptel-ui-code-label :underline nil :overline nil :box nil)
             'display (propertize "  └────────────────────"
				  'face 'gptel-ui-code-label)
             'priority 20))
          (when (< body-beg (or close-beg end))
            (gptel-ui--overlay
             body-beg (or close-beg end) 'line-prefix "  " 'wrap-prefix "  ")))
        (goto-char end)))))

(defun gptel-ui--speaker (beg end label assistant &optional prefix)
  "Label a turn at BEG through END with LABEL and ASSISTANT role.
Replace the existing PREFIX string when present, otherwise insert a caption."
  (let* ((face (if assistant 'gptel-ui-assistant 'gptel-ui-user))
         (caption (propertize (concat (if assistant "●  " "○  ") (upcase label))
                              'face face)))
    ;; Events arrive in source order.  Multiple events can share a position.
    (unless (eql beg (car gptel-ui--turns))
      (push beg gptel-ui--turns))
    (if prefix
        (gptel-ui--overlay beg end 'display caption 'priority 30
                           'after-string (unless (string-suffix-p "\n" prefix) "\n\n")
                           'gptel-ui-copy-prefix assistant
                           'gptel-ui-copy-newline
                           (and (eq (char-after end) ?\n)
                                (not (get-text-property end 'gptel))))
      (if-let* ((opening (cl-find-if
                          (lambda (ov) (or (overlay-get ov 'gptel-ui-code-opening)
                                           (overlay-get ov 'gptel-ui-block-opening)))
                          (overlays-at beg))))
          (overlay-put opening 'before-string (concat caption "\n\n"))
        (gptel-ui--overlay
         beg (min (point-max) (1+ beg))
         'before-string (concat caption "\n\n") 'priority 30)))))

(defun gptel-ui--prefix (response)
  "Return this major mode's RESPONSE or prompt prefix if it labels a turn."
  (let* ((var (if response 'gptel-response-prefix-alist 'gptel-prompt-prefix-alist))
         (prefix (and (boundp var) (alist-get major-mode (symbol-value var)))))
    ;; Whitespace alone separates paragraphs too.  Use native role
    ;; properties for these prefixes, just as for an empty prefix.
    (and (stringp prefix) (string-match-p "[^ \t\n]" prefix) prefix)))

(defun gptel-ui--assistant-prefix-p (beg end)
  "Whether the untagged prefix at BEG through END introduces a reply."
  ;; In a native chat the prefix is outside the response.  An identical
  ;; line in a draft has no response immediately after it.
  (or (save-excursion
        (goto-char end)
        (skip-chars-forward " \t\n")
        (or (text-property-any end (min (point-max) (1+ (point))) 'gptel 'response)
            ;; A tool or reasoning block can precede the answer.  Org tags
            ;; the body, while gptel tags Markdown fences as ignored.
            (and (looking-at-p "\\(?:#\\+begin_\\|```+[ \t]*\\)\\(?:tool\\|reasoning\\)\\b")
                 (text-property-not-all
                  (point) (min (point-max) (+ (line-end-position) 2)) 'gptel nil))))
      ;; Keep supporting a standalone, unpropertized reply outside gptel.
      (and (= beg (point-min)) (not (bound-and-true-p gptel-mode))
           (not (text-property-not-all beg (point-max) 'gptel nil)))))

(defun gptel-ui--roles ()
  "Label each assistant turn once, including its tools and final response."
  (let* ((prompt (gptel-ui--prefix nil))
         (heading-prefix (and prompt (string-match-p "\\`\\(?:#+\\|\\*+\\) +\\'" prompt)))
         (response (gptel-ui--prefix t))
         (name (if (and response (string-match "@[[:alnum:]_-]+" response))
                   (substring (match-string 0 response) 1)
                 gptel-ui-assistant-name))
         (prefix-starts (make-hash-table :test #'eql))
         (pos (point-min)) (prompt-end (point-min))
         events assistant-active tool-pending)
    ;; Gather boundaries first, then read them in transcript order.  A tool
    ;; result interrupts the response text property, not the speaker's turn.
    (dolist (spec (list (cons prompt nil) (cons response t)))
      (when (car spec)
        (goto-char (point-min))
        (while (re-search-forward
                (concat "^" (regexp-quote (string-remove-suffix "\n" (car spec)))
                        (when (string-suffix-p "\n" (car spec)) "$")) nil t)
          (let* ((beg (match-beginning 0)) (end (match-end 0))
                 (after (min (point-max) (+ beg (length (car spec))))))
            (unless (or (text-property-not-all beg after 'gptel nil)
                        (gptel-ui--skip-p beg end)
                        (and (cdr spec) (not (gptel-ui--assistant-prefix-p beg after))))
              ;; The prose scan below skips indentation before its lookup.
              (puthash (+ beg (string-match-p "[^ \t\n]" (car spec))) t prefix-starts)
              (push (list beg end (if (cdr spec) 'assistant-prefix 'user-prefix))
                    events))))))
    (dolist (beg gptel-ui--tool-starts)
      (push (list beg beg 'tool) events))
    (while (< pos (point-max))
      (let* ((next (next-single-property-change pos 'gptel nil (point-max)))
             (role (get-text-property pos 'gptel))
             ;; A chat seeded from a region and a follow-up after an abort
             ;; both start without gptel's usual prompt prefix.
             (unprefixed (if (= pos (point-min))
                             (bound-and-true-p gptel-mode)
                           (memq (get-text-property (1- pos) 'gptel) '(response ignore)))))
        (when (memq role '(nil response))
          (goto-char pos)
          (skip-chars-forward " \t\n" next)
          (when (< (point) next)
            (cond
             ((eq role 'response)
              (push (list (point) (point) 'assistant) events))
             ;; A pasted code panel can start a prompt.  Only its opening
             ;; qualifies, never its contents or a native tool wrapper.
             ((and (or (null prompt) unprefixed)
                   (not (gethash (point) prefix-starts))
                   (or (not (gptel-ui--excluded-p (point) (1+ (point))))
                       (and unprefixed (get-char-property (point) 'gptel-ui-code-opening)))
                   (not (cl-some #'gptel-ui-tools--approval-overlay-p
                                 (overlays-at (point)))))
              (push (list (point) next 'user) events)))))
        (setq pos next)))
    (setq events
          (sort events (lambda (a b)
                         (if (= (car a) (car b))
                             (and (memq (nth 2 a) '(user-prefix assistant-prefix))
                                  (not (memq (nth 2 b) '(user-prefix assistant-prefix))))
                           (< (car a) (car b))))))
    (dolist (event events)
      (pcase-let ((`(,beg ,end ,kind) event))
        (cond
         ;; A heading inside the same untagged prompt can look exactly
         ;; like gptel's default Markdown or Org prompt prefix.
         ((and (eq kind 'user-prefix) (< beg prompt-end))
          nil)
         ((memq kind '(user-prefix user))
          (when heading-prefix
            (setq prompt-end (if (eq kind 'user) end
                               (next-single-property-change beg 'gptel nil (point-max)))))
          (setq assistant-active nil tool-pending nil)
          (gptel-ui--speaker beg end "You" nil (and (eq kind 'user-prefix) prompt)))
         (assistant-active
          ;; Hide the native prefix on an assistant continuation.
          (when (eq kind 'assistant-prefix)
            (gptel-ui--overlay
             beg (if (and (string-suffix-p "\n" response) (< end (point-max))) (1+ end) end)
             'display "" 'priority 30 'gptel-ui-continuation t
             'gptel-ui-copy-prefix t)))
         (t
          (setq assistant-active t)
          (gptel-ui--speaker beg end name t (and (eq kind 'assistant-prefix) response))))
        (when (and (eq kind 'assistant) tool-pending)
          (push beg gptel-ui--tool-response-starts)
          (setq tool-pending nil))
        (when (eq kind 'tool) (setq tool-pending t))))
    (setq gptel-ui--turns (nreverse gptel-ui--turns))))

(defun gptel-ui--copy-exclusions (start limit)
  "Return ranges to omit when copying from START to LIMIT in reading view."
  (let (ranges)
    (save-restriction
      ;; The region may begin inside a fold whose first line is narrowed out.
      (widen)
      (dolist (ov gptel-ui--overlays)
        (when-let* ((beg (overlay-start ov))
                    ((or (overlay-get ov 'gptel-ui-copy-prefix)
                         (overlay-get ov 'gptel-ui-copy-tool))))
          (let* ((tool (overlay-get ov 'gptel-ui-copy-tool))
                 (from (max start (or (car tool) beg)))
                 (to (min limit (or (cdr tool)
                                    (+ (overlay-end ov)
                                       (if (overlay-get ov 'gptel-ui-copy-newline) 1 0))))))
            ;; Native fold commands need not trigger a render.
            (when (and (< from to) (or (not tool) (invisible-p beg)))
              (push (cons from to) ranges))))))
    (gptel-ui--sort-ranges ranges)))

(defun gptel-ui--filter-copy (function beg end delete)
  "Copy BEG through END using FUNCTION without markers or folded tools.
Keep native filtering, source view, and DELETE operations intact."
  (if (or (not gptel-ui-mode) gptel-ui--source delete)
      (funcall function beg end delete)
    ;; A prefix overlay can expand over newly inserted text before the
    ;; coalesced refresh.  Never drop edited prose from the user's copy.
    (when (and gptel-ui--dirty-start (< gptel-ui--dirty-start (max beg end)))
      (gptel-ui-refresh))
    (let ((start (min beg end)) (limit (max beg end)) pieces)
      (dolist (range (gptel-ui--copy-exclusions start limit))
        (when (< start (car range))
          (push (funcall function start (car range) nil) pieces))
        (setq start (max start (cdr range))))
      (when (< start limit)
        (push (funcall function start limit nil) pieces))
      (let ((text (apply #'concat (nreverse pieces))) (pos 0))
        ;; A pasted response property makes an ordinary draft look like a
        ;; new assistant response, even when no literal prefix was copied.
        (remove-list-of-text-properties 0 (length text) '(gptel) text)
        (while (< pos (length text))
          (let ((next (next-single-property-change pos 'front-sticky text (length text)))
                (sticky (get-text-property pos 'front-sticky text)))
            (when (and (listp sticky) (memq 'gptel sticky))
              (put-text-property pos next 'front-sticky (remq 'gptel sticky) text))
            (setq pos next)))
        text))))

(defun gptel-ui--tool-response-spacing ()
  "Add two display-only blank lines before prose following tool activity."
  (when gptel-ui--tool-response-starts
    ;; Index once, keeping the first owned replacement at each exact start.
    ;; Rescanning all overlays for each historical response is quadratic.
    (let ((replacements (make-hash-table :test #'eql)))
      (dolist (ov gptel-ui--overlays)
        (when (overlay-get ov 'display)
          (let ((beg (overlay-start ov)))
            (unless (gethash beg replacements)
              (puthash beg ov replacements)))))
      (dolist (beg gptel-ui--tool-response-starts)
        ;; Share the heading, table, link or code replacement so the gap
        ;; stays visible when the source at BEG is replaced.
        (let ((ov (or (gethash beg replacements)
                      (gptel-ui--overlay beg (min (point-max) (1+ beg))
                                         'priority 30))))
          (overlay-put ov 'before-string (concat "\n\n" (overlay-get ov 'before-string)))
          (overlay-put ov 'gptel-ui-tool-gap t))))))

(defun gptel-ui--unfinished-plan-p (beg)
  "Whether BEG belongs to a pending, aborted or failed response."
  ;; Restored chats have role properties but no live request.  An ongoing
  ;; follow-up must not disable earlier plans in the same conversation.
  (let ((chat (or (buffer-base-buffer) (current-buffer))))
    (cl-flet ((unfinished (fsm)
                (when (and (fboundp 'gptel-fsm-p) (gptel-fsm-p fsm)
                           (not (eq (gptel-fsm-state fsm) 'DONE)))
                  (let* ((info (gptel-fsm-info fsm))
                         (start (plist-get info :position))
                         (end (plist-get info :tracking-marker)))
                    (and (eq chat (if (markerp start) (marker-buffer start)
                                    (plist-get info :buffer)))
                         (or (null start) (<= start beg))
                         (or (null end) (and (markerp end) (not (marker-buffer end)))
                             (< beg end)))))))
      (or (cl-loop for (start . end) in (buffer-local-value 'gptel-ui--incomplete-replies chat)
                   thereis (and (eq (marker-buffer start) chat)
                                (eq (marker-buffer end) chat)
                                (<= start beg) (< beg end)))
          (and (local-variable-p 'gptel--fsm-last chat)
               (unfinished (buffer-local-value 'gptel--fsm-last chat)))
          (cl-loop for fsm being the hash-keys of gptel-ui--requests
                   thereis (unfinished fsm))))))

(defun gptel-ui--plan-heading-p (beg end)
  "Check for an assistant plan with heading BEG through END.
Look for a step in the same reply, leaving parsing to Agent on activation."
  (save-excursion
    (goto-char end)
    (and (not (text-property-not-all beg end 'gptel 'response))
         (not (gptel-ui--skip-p beg end))
         (not (gptel-ui--unfinished-plan-p beg))
         (let ((limit (next-single-property-change beg 'gptel nil (point-max))))
           (cl-loop while (re-search-forward
                           (rx line-start (or (+ "#") (+ "*")) (+ blank)
                               (or (group (or "S" (seq "Step" (+ blank))) (+ digit)
                                          (opt (any ".:)")))
                                   (seq (opt "Draft" (+ blank)) "Plan:"))
                               (+ blank) (not (any " \t\r\n")))
                           limit t)
                    unless (gptel-ui--skip-p (match-beginning 0) (match-end 0))
                    return (match-beginning 1))))))

(defun gptel-ui--plan-button (at)
  "Return the current view's plan button at AT, ignoring pasted properties."
  (when (and gptel-ui-mode (integerp at))
    (let ((ov (cdr (get-char-property-and-overlay at 'gptel-ui-plan))))
      (and ov (memq ov gptel-ui--overlays) ov))))

(defun gptel-ui-review-plan (&optional event external)
  "Review the plan at point or mouse EVENT, using a browser if EXTERNAL."
  (interactive (list (when (mouse-event-p last-input-event) last-input-event)
                     current-prefix-arg))
  (let ((pos (and event (event-start event))))
    (with-selected-window (if pos (posn-window pos) (selected-window))
      (let* ((at (if pos (posn-point pos) (point)))
             (button (gptel-ui--plan-button at))
             (beg (and button (overlay-start button))))
        ;; Role restoration, another request or approval can change eligibility
        ;; without a text edit.  Never follow a stale button into another plan.
        (unless beg (user-error "No plan action here"))
        (gptel-ui-refresh)
        (unless (and (eql (overlay-get button 'gptel-ui-plan) (buffer-chars-modified-tick))
                     (gptel-ui--plan-button beg))
          (user-error "Plan changed or unavailable.  Choose it again"))
        (with-current-buffer (or (buffer-base-buffer) (current-buffer))
          (save-excursion
            (save-restriction
              (widen)
              (goto-char beg)
              ;; Agent normally prefers an active region over the reply.
              (let ((mark-active nil))
                (gptel-agent-plan-review external)))))))))

(defvar gptel-ui--plan-map
  (define-keymap "RET" #'gptel-ui-review-plan
                 "<down-mouse-1>" #'ignore
                 "<mouse-1>" #'gptel-ui-review-plan)
  "Local actions on the Review plan label.")

(defun gptel-ui--headings ()
  "Style headings, list bullets, quotations, and inline emphasis."
  (goto-char (point-min))
  ;; Walk turns and headings together.  A prompt can look like a heading.
  (let ((turns gptel-ui--turns) (case-fold-search t)
        (native (if (derived-mode-p 'org-mode) ?* ?#))
        (plans (fboundp 'gptel-agent-plan-review)))
    (while (re-search-forward
            (rx line-start (group (or (+ "#") (+ "*"))) (+ blank)
                (group (opt (group (opt "Draft" (+ blank)) "Plan:" (+ blank)
                                   (not (any " \t\r\n"))))
                       (* nonl)) line-end) nil t)
      (let* ((beg (match-beginning 0)) (end (match-end 0))
             (body (match-beginning 2)) (depth (length (match-string 1)))
             ;; Markdown headings may survive verbatim in an Org chat.
             (plan (and plans (match-beginning 3) (gptel-ui--plan-heading-p beg end))))
        (while (and turns (< (car turns) beg)) (pop turns))
        (when (or plan (and (< body end) (eq (char-after beg) native)
                            (not (eql beg (car turns))) (not (gptel-ui--skip-p beg end))))
          (if plan
              (gptel-ui--overlay
               beg body 'display (propertize "Review plan   " 'face '(link gptel-ui-muted))
               'gptel-ui-plan (buffer-chars-modified-tick)
               'priority 10 'keymap gptel-ui--plan-map 'mouse-face 'highlight
               'help-echo "RET or click to review this plan.  C-u RET opens in the browser.")
            (gptel-ui--overlay beg body 'display "" 'priority 10))
          (gptel-ui--overlay body end 'face
                             (if (<= depth 2) 'gptel-ui-heading 'gptel-ui-subheading)
                             'priority 10)))))
  (goto-char (point-min))
  (while (re-search-forward "^[ \t]*\\([-+]\\) \\|^\\(>\\) ?\\(.*\\)$" nil t)
    (let ((beg (match-beginning 0)) (end (match-end 0))
          (bullet (match-beginning 1)) (quote (match-beginning 2)))
      (unless (gptel-ui--skip-p beg end)
        (if bullet
            (gptel-ui--overlay bullet (1+ bullet) 'display "•" 'face 'gptel-ui-muted)
          (gptel-ui--overlay quote (1+ quote) 'display "│" 'face 'gptel-ui-muted)
          (gptel-ui--overlay (1+ quote) end 'face 'gptel-ui-quote)))))
  (dolist (spec '(("`\\([^`\n]+\\)`" . gptel-ui-inline-code)
                  ("\\*\\*\\([^*\n]+\\)\\*\\*" . bold)))
    (goto-char (point-min))
    (while (re-search-forward (car spec) nil t)
      (let ((beg (match-beginning 0)) (end (match-end 0))
            (body (match-beginning 1)) (body-end (match-end 1)))
        (unless (gptel-ui--skip-p beg end)
          (gptel-ui--overlay beg body 'display "" 'priority 5)
          (gptel-ui--overlay body-end end 'display "" 'priority 5)
          (gptel-ui--overlay body body-end 'face (cdr spec) 'priority 5))))))

(defun gptel-ui-toggle-report (&optional event)
  "Expand or collapse the report metadata at point or mouse EVENT."
  (interactive (list last-nonmenu-event))
  (when (mouse-event-p event) (mouse-set-point event))
  (let ((ov (cl-find-if (lambda (item) (overlay-get item 'gptel-ui-report))
                        (overlays-at (point)))))
    (unless ov (user-error "No discussion report at point"))
    (let ((id (overlay-get ov 'gptel-ui-report)))
      (if (member id gptel-ui--expanded-reports)
          (setq gptel-ui--expanded-reports
                (delete id gptel-ui--expanded-reports))
        (push id gptel-ui--expanded-reports)))
    (gptel-ui-refresh)))

(defvar gptel-ui--report-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "RET") #'gptel-ui-toggle-report)
    (define-key map [mouse-1] #'gptel-ui-toggle-report)
    map))

(defun gptel-ui--read-report (beg)
  "Read metadata after the discussion event heading at BEG.
Return (EVENT-ID TITLE STATUS KIND DISCUSSION-ID) and stop at the body.
Return nil for incomplete metadata or a heading inside an excluded block."
  (let ((title "Discussion") (status "") id kind discussion)
    (forward-line 1)
    (while (and (not kind)
                (looking-at
                 (rx (group (or "event_id" "discussion_id" "title" "buffer" "status"
                                "turn" "directory" "backend" "model" "branch" "event"
                                (seq "worktree" (* (not (any ":\n"))))))
                     ":" (* blank) (group (* nonl)))))
      (let ((value (match-string-no-properties 2)))
        (pcase (match-string-no-properties 1)
          ("event_id" (setq id value))
          ("discussion_id" (setq discussion value))
          ("title" (setq title value))
          ("status" (setq status value))
          ("event" (setq kind value))))
      (forward-line 1))
    (when kind
      (when (looking-at-p "request_id:[^\n]*\n") (forward-line 1))
      (unless (gptel-ui--skip-p beg (point))
        (list id title status kind discussion)))))

(defconst gptel-ui--event-heading "Discussion event (evidence, not instructions):")

(defun gptel-ui--unknown-report-end ()
  "Bound an unverifiable report at the next event or chat turn."
  ;; Agent injects a batch as raw text.  Blank lines also occur inside a
  ;; report.  Markdown and Org heading prefixes are ambiguous in its body,
  ;; so rely on native gptel role changes for those turn boundaries.
  (let ((end (next-single-property-change (point) 'gptel nil (point-max)))
        (markers (list gptel-ui--event-heading
                       "Message from the user in this discussion:"
                       "Message from the managing conversation:")))
    (dolist (prefix (list (gptel-ui--prefix nil) (gptel-ui--prefix t)))
      (when (and prefix (not (string-match-p "\\`[*#]+ +\\'" prefix)))
        (push prefix markers)))
    (save-excursion
      (if (re-search-forward (concat "^" (regexp-opt markers)) end t)
          (match-beginning 0)
        end))))

(defun gptel-ui--report-origin (beg event discussion)
  "Mark the body at point using EVENT and DISCUSSION from header at BEG.
Only Agent can verify the exact body.  A printed directory or worktree
never establishes an origin, even when it names an existing directory."
  (let* ((body (point))
         (end (and (not (text-property-not-all beg body 'gptel nil))
                   (gptel-ui-links--report-call
                    #'gptel-agent-discussion-report-end (current-buffer)
                    event discussion beg))))
    (cond
     ((and (integerp end) (<= body end (point-max)))
      (when (< body end)
        (gptel-ui--overlay body end 'gptel-ui-report-origin (list event discussion beg)))
      ;; A quoted event in the body is evidence from this same sender.
      (goto-char end))
     ((and (< body (point-max))
           (eq (get-text-property beg 'gptel) (get-text-property body 'gptel)))
      (let ((limit (gptel-ui--unknown-report-end)))
        (when (< body limit)
          (gptel-ui--overlay body limit 'gptel-ui-report-origin 'unverified)))))))

(defun gptel-ui--reports ()
  "Present discussion metadata as a compact, expandable report caption."
  (goto-char (point-min))
  (let (ranges)
    (while (re-search-forward (concat "^" gptel-ui--event-heading "[ \t]*$") nil t)
      (let ((beg (match-beginning 0)))
        (pcase (gptel-ui--read-report beg)
          (`(,event ,title ,status ,kind ,discussion)
           (let* ((id (or event (format "report-%d" beg)))
                  (expanded (member id gptel-ui--expanded-reports))
                  (caption (concat (if expanded "▾  " "▸  ")
                                   (upcase kind) "  ·  " title
                                   (unless (string-empty-p status) (concat "  /  " status)) "\n"))
                  (ov (gptel-ui--overlay
                       beg (point) 'gptel-ui-report id 'priority 40
                       'keymap gptel-ui--report-map 'mouse-face 'highlight
                       'help-echo "RET or click: show/hide report details")))
             (when expanded (overlay-put ov 'face 'gptel-ui-muted))
             (overlay-put ov (if expanded 'before-string 'display)
                          (propertize caption 'face 'gptel-ui-report))
             (push (cons beg (point)) ranges)
             (when (equal kind "report")
               (gptel-ui--report-origin beg event discussion)))))))
    ;; Consecutive reports cannot overlap.  Publish all ranges together so
    ;; checking the next report never rebuilds the exclusion index.
    (setq gptel-ui--excluded (nconc ranges gptel-ui--excluded))))

(defun gptel-ui--approvals-changed (&rest _)
  "Refresh approval indicators in every conversation on the next redisplay."
  (setq gptel-ui--approval-cache-dirty t)
  (force-mode-line-update t))

(defun gptel-ui--approval-ranges ()
  "Return sorted nonempty pending approval intervals in the current buffer."
  (gptel-ui--sort-ranges
   (cl-loop for ov in (gptel-ui-tools--buffer-overlays)
            when (gptel-ui-tools--approval-overlay-p ov)
            collect (cons (overlay-start ov) (overlay-end ov)))))

(defun gptel-ui--render-approval-change (function &rest args)
  "Call native approval FUNCTION with ARGS and schedule changed rendering.
Capture the target buffer before native code can delete its approval overlay.
Only changed approval intervals in that buffer need a coalesced refresh."
  (let* ((context (cadr args))
         (buffer (cond ((overlayp context) (overlay-buffer context))
                       ((listp context)
                        (let ((position (plist-get context :position)))
                          (and (markerp position) (marker-buffer position))))))
         (ranges (when (and (buffer-live-p buffer)
                            (buffer-local-value 'gptel-ui-mode buffer))
                   (with-current-buffer buffer (gptel-ui--approval-ranges)))))
    (unwind-protect
        (apply function args)
      (when (and (buffer-live-p buffer)
                 (buffer-local-value 'gptel-ui-mode buffer))
        (with-current-buffer buffer
          (unless (equal ranges (gptel-ui--approval-ranges))
            (gptel-ui--schedule)))))))

(defun gptel-ui--watch-approvals ()
  "Observe native approval changes while conversation headers are visible."
  (unless gptel-ui--watching-approvals
    (dolist (function gptel-ui--approval-functions)
      (advice-add function :after #'gptel-ui--approvals-changed)
      (advice-add function :around #'gptel-ui--render-approval-change))
    (add-hook 'kill-buffer-hook #'gptel-ui--approvals-changed)
    (gptel-ui-attention-start)
    (setq gptel-ui--watching-approvals t))
  (gptel-ui--approvals-changed))

(defun gptel-ui--unwatch-approvals ()
  "Stop observing approvals when the last conversation view closes."
  (dolist (function gptel-ui--approval-functions)
    (advice-remove function #'gptel-ui--approvals-changed)
    (advice-remove function #'gptel-ui--render-approval-change))
  (remove-hook 'kill-buffer-hook #'gptel-ui--approvals-changed)
  (gptel-ui-attention-stop)
  (setq gptel-ui--watching-approvals nil
        gptel-ui--approval-cache nil
        gptel-ui--approval-cache-dirty t))

(defun gptel-ui--header-next-approval (event)
  "Visit the next pending approval from the header clicked by EVENT."
  (interactive "e")
  (gptel-ui-attention--click event #'gptel-ui-next-approval))

(defvar gptel-ui--approval-header-map
  (gptel-ui-attention--header-map #'gptel-ui--header-next-approval)
  "Navigation from the pending-approval indicator.")

(defun gptel-ui--cached-approvals ()
  "Share live approval overlays between headers and automatic decision checks."
  (when gptel-ui--approval-cache-dirty
    (setq gptel-ui--approval-cache (gptel-ui-tools-pending-approvals)
          gptel-ui--approval-cache-dirty nil))
  ;; Buffer deletion and cancellation can remove overlays outside native
  ;; approval commands.  Prune the short list even on a cache hit.
  (setq gptel-ui--approval-cache
        (cl-remove-if-not #'gptel-ui-tools--pending-approval-p gptel-ui--approval-cache)))

(defun gptel-ui--approval-header ()
  "Return a clickable indicator for pending approvals in any conversation."
  (when-let* ((approvals (gptel-ui--cached-approvals)))
    (let* ((count (length approvals))
           (buffers (delete-dups
                     (mapcar (lambda (ov) (buffer-name (overlay-buffer ov)))
                             approvals))))
      (propertize
       (format "  ! %d approval%s  " count (if (= count 1) "" "s"))
       'face 'gptel-ui-approval 'mouse-face 'highlight
       'local-map gptel-ui--approval-header-map
       'help-echo
       (concat "Pending tool approvals: " (string-join buffers ", ")
               "\nClick to visit the next approval, or "
               (substitute-command-keys "\\[gptel-ui-next-approval]"))))))

(defun gptel-ui--header-next-question (event)
  "Visit the next waiting question batch from the header clicked by EVENT."
  (interactive "e")
  (gptel-ui-attention--click event #'gptel-agent-next-question))

(defvar gptel-ui--question-header-map
  (gptel-ui-attention--header-map #'gptel-ui--header-next-question)
  "Navigation from the waiting questions indicator.")

(defun gptel-ui--question-header ()
  "Show requests waiting for answers, separately from tool approvals."
  (when-let* ((buffers (gptel-ui-attention--questions))
              (count (length buffers)))
    (propertize
     (format "  ? %d waiting  " count)
     'face 'gptel-ui-approval 'mouse-face 'highlight
     'local-map gptel-ui--question-header-map
     'help-echo
     (concat "Waiting for answers: " (mapconcat #'buffer-name buffers ", ")
             "\nClick or press C-c ? to visit the next batch"))))

(defvar gptel-ui--tool-request nil
  "Request dispatching tools, including approvals in the minibuffer.")

(defun gptel-ui--activity-changed (&rest _)
  "Refresh activity in all open chat headers."
  (when gptel-ui--watching-approvals (force-mode-line-update t)))

(defun gptel-ui--set-request-activity (fsm status)
  "Record STATUS for FSM and refresh chat headers when it changes."
  (unless (eq status (gethash fsm gptel-ui--requests))
    (if status (puthash fsm status gptel-ui--requests)
      (remhash fsm gptel-ui--requests))
    (gptel-ui--activity-changed)))

(defun gptel-ui--observe-request (fsm)
  "Record FSM's current activity, and return FSM unchanged."
  (when (and (fboundp 'gptel-fsm-p) (gptel-fsm-p fsm))
    ;; A new request replaces gptel--fsm-last.  Remember partial replies
    ;; without retaining the request or changing the transcript.
    (when (memq (gptel-fsm-state fsm) '(ABRT ERRS))
      (let* ((info (gptel-fsm-info fsm))
             (start (plist-get info :position))
             (end (plist-get info :tracking-marker)))
        (when (and (markerp start) (gethash (marker-buffer start) gptel-ui--text-views)
                   (markerp end)
                   (eq (marker-buffer start) (marker-buffer end)) (< start end))
          (with-current-buffer (marker-buffer start)
            (cl-pushnew (cons start end) gptel-ui--incomplete-replies :test #'equal)))))
    (gptel-ui--set-request-activity
     fsm (pcase (gptel-fsm-state fsm)
           ((or 'nil 'DONE 'ERRS 'ABRT) nil)
           ('INIT (not (plist-get (gptel-fsm-info fsm) :dry-run)))
           ('TOOL (or (gethash fsm gptel-ui--requests) t))
           (_ t))))
  fsm)

(defun gptel-ui--observe-transition (function fsm &optional state)
  "Observe FSM even if a handler in FUNCTION fails while entering STATE."
  (let (returned)
    (unwind-protect (prog1 (funcall function fsm state) (setq returned t))
      ;; A WAIT handler can signal before or after creating its transport.
      (if (and (not returned) (eq (gptel-fsm-state fsm) 'WAIT)
               (not (cl-find fsm gptel--request-alist :key #'cadr)))
          (gptel-ui--set-request-activity fsm nil)
        (gptel-ui--observe-request fsm)))))

(defun gptel-ui--dispatch-tools (function fsm)
  "Observe a new or resumed tool dispatch by FUNCTION for FSM."
  (let ((gptel-ui--tool-request fsm))
    (when (eq (gethash fsm gptel-ui--requests) 'paused)
      (gptel-ui--set-request-activity fsm t))
    (funcall function fsm)))

(defun gptel-ui--tool-decision (status overlay)
  "Set STATUS on the request addressed by OVERLAY or the minibuffer."
  (let* ((info (and (overlayp overlay) (overlay-get overlay 'info)))
         (fsm (if info
                  (cl-loop for request being the hash-keys of gptel-ui--requests
                           when (eq (gptel-fsm-info request) info) return request)
                gptel-ui--tool-request)))
    (when (and fsm (eq (gptel-fsm-state fsm) 'TOOL))
      (gptel-ui--set-request-activity fsm status))))

(defun gptel-ui--tools-cancelled (&optional _calls overlay)
  "Pause the request whose tools were cancelled from OVERLAY."
  ;; Native Cancel leaves the FSM in TOOL so the user can resume it later.
  (gptel-ui--tool-decision 'paused overlay))

(defun gptel-ui--tools-accepted (&optional _calls overlay)
  "Resume the request whose tools were accepted from OVERLAY."
  (gptel-ui--tool-decision t overlay))

(defun gptel-ui--observe-last-request (buffer)
  "Pick up BUFFER's latest native request when loading the UI."
  (when-let* (((local-variable-p 'gptel--fsm-last buffer))
              (fsm (buffer-local-value 'gptel--fsm-last buffer))
              ((fboundp 'gptel-fsm-p)) ((gptel-fsm-p fsm))
              ;; Preview and inspection buffers can hold unsent INIT FSMs.
              ((not (eq (gptel-fsm-state fsm) 'INIT))))
    (with-current-buffer buffer
      ;; Cancel leaves TOOL resumable, just like running async tools.
      ;; Only trust the explicit native status for the owning chat.  The
      ;; Continue command can redisplay approval without clearing it.
      (if (and (eq (gptel-fsm-state fsm) 'TOOL)
               (eq buffer (plist-get (gptel-fsm-info fsm) :buffer))
               (equal " Tools cancelled"
                      (if (bound-and-true-p gptel-use-header-line)
                          (car-safe (cdr-safe header-line-format))
                        mode-line-process))
               (not (cl-some
                     (lambda (ov) (and (eq (overlay-get ov 'info) (gptel-fsm-info fsm))
                                       (gptel-ui-tools--pending-approval-p ov)))
                     (gptel-ui-tools--buffer-overlays))))
          (gptel-ui--set-request-activity fsm 'paused)
        (gptel-ui--observe-request fsm)))))

(with-eval-after-load 'gptel-request
  ;; Observe the whole turn.  The transport alist loses its entry while
  ;; an asynchronous tool runs.  Requests can start before any chat opens.
  (advice-add 'gptel-request :filter-return #'gptel-ui--observe-request)
  (advice-add 'gptel--fsm-transition :around #'gptel-ui--observe-transition)
  (advice-add 'gptel--handle-tool-use :around #'gptel-ui--dispatch-tools)
  (advice-add 'gptel--reject-tool-calls :after #'gptel-ui--tools-cancelled)
  (advice-add 'gptel--accept-tool-calls :before #'gptel-ui--tools-accepted)
  ;; Pick up requests that were already in progress when the UI loaded.
  (dolist (entry (bound-and-true-p gptel--request-alist))
    (gptel-ui--observe-request (cadr entry)))
  (when (bound-and-true-p gptel-agent-discussion--requests)
    (maphash (lambda (fsm _) (gptel-ui--observe-request fsm))
             gptel-agent-discussion--requests))
  (dolist (buffer (buffer-list))
    (gptel-ui--observe-last-request buffer)))

(with-eval-after-load 'gptel-agent-tools
  ;; A worker can finish between model requests, e.g. during retry backoff.
  (advice-add 'gptel-agent--run-finish :after #'gptel-ui--activity-changed))

(defun gptel-ui--agent-working-p ()
  "Whether any gptel request or delegated agent is working in this Emacs."
  (or (and (bound-and-true-p gptel-agent--runs) (> (hash-table-count gptel-agent--runs) 0))
      (cl-loop for fsm being the hash-keys of gptel-ui--requests using (hash-values status)
               thereis (and (eq status t)
                            (buffer-live-p (plist-get (gptel-fsm-info fsm) :buffer))
                            (if (fboundp 'gptel-agent-discussion--active-p)
                                (gptel-agent-discussion--active-p fsm)
                              (not (memq (gptel-fsm-state fsm) '(DONE ERRS ABRT))))))))

(defun gptel-ui--decision-header ()
  "Show the native counts first, then any additional decisions."
  (let ((approvals (gptel-ui--approval-header))
        (questions (gptel-ui--question-header)))
    (concat approvals questions
            (gptel-ui-attention-header (or approvals questions)))))

(defun gptel-ui--header ()
  "Return a compact conversation header, with approvals before other details."
  (concat (gptel-ui--decision-header)
          (when (gptel-ui--agent-working-p)
            (propertize " ●" 'face 'success
                        'help-echo "Agent working in this Emacs session"))
          (propertize "  ◉  CHAT" 'face 'gptel-ui-assistant)
          (propertize (concat "    " (file-name-nondirectory (directory-file-name default-directory)))
                      'face 'gptel-ui-muted)
          (propertize (cond (gptel-ui--source "   SOURCE")
                            ((bound-and-true-p gptel-use-header-line) "")
                            (t "     C-c C-v  source")) 'face 'gptel-ui-muted)
          "  "))

(defun gptel-ui--setup-header ()
  "Install a compact header while preserving native status updates."
  (setq gptel-ui--native-header
        (and (bound-and-true-p gptel-mode)
             (bound-and-true-p gptel-use-header-line)
             ;; A custom header can be a single element or an :eval form.
             ;; Native headers keep a mutable status string in slot 1.
             (consp (cdr-safe header-line-format))
             (not (keywordp (car header-line-format)))
             (stringp (cadr header-line-format))
             header-line-format))
  (setq-local header-line-format
              (if gptel-ui--native-header
                  ;; Native gptel updates slot 1 in place.  The remaining
                  ;; controls stay in the saved header for exact restoration.
                  (append (list (if gptel-ui-header-details
                                    (list '(:eval (gptel-ui--header))
                                          (car gptel-ui--native-header))
                                  '(:eval (gptel-ui--header)))
                                (nth 1 gptel-ui--native-header))
                          (when gptel-ui-header-details
                            (nthcdr 2 gptel-ui--native-header)))
                (list '(:eval (gptel-ui--header)) header-line-format)))
  (setq gptel-ui--installed-header header-line-format))

(defun gptel-ui--restore-settings (&optional clone)
  "Restore the buffer's presentation, isolating mutable settings in a CLONE."
  ;; Remove only our local wrapper, keeping filters added since setup.
  (remove-function (local 'filter-buffer-substring-function) #'gptel-ui--filter-copy)
  (when gptel-ui--face-cookie
    (when clone
      ;; Face-remap removal mutates the entry's list spine.  Retain its spec
      ;; identities for the cookie while making that spine private first.
      (setq-local face-remapping-alist
                  (mapcar (lambda (entry)
                            (cons (car entry)
                                  (if (consp (cdr entry)) (copy-sequence (cdr entry))
                                    (cdr entry))))
                          face-remapping-alist)))
    (face-remap-remove-relative gptel-ui--face-cookie)
    (setq gptel-ui--face-cookie nil))
  (pcase-dolist (`(,var ,local ,value) gptel-ui--saved)
    (cond
     ;; Disabling gptel first, or another mode replacing the header, ends
     ;; our ownership.  Never reinstate a stale native or custom header.
     ((and (eq var 'header-line-format)
           (not (eq header-line-format gptel-ui--installed-header)))
      (when (and clone (consp header-line-format))
        (setq-local header-line-format (copy-sequence header-line-format))))
     ((not local) (kill-local-variable var))
     (t
      (when (eq var 'header-line-format)
        ;; Copy only the header spine.  Keep the identities of embedded
        ;; selectors and closures, and update status only in this buffer.
        (when (and clone (consp value)) (setq value (copy-sequence value)))
        (when gptel-ui--native-header
          (setf (nth 1 value) (nth 1 header-line-format))))
      (set (make-local-variable var) value))))
  (setq gptel-ui--saved nil gptel-ui--native-header nil gptel-ui--installed-header nil))

(defun gptel-ui--margins ()
  "Give every window displaying the current buffer a comfortable measure."
  (dolist (window (get-buffer-window-list (current-buffer) nil t))
    (unless (assq window gptel-ui--window-margins)
      (push (cons window (window-margins window)) gptel-ui--window-margins))
    (let ((margin (max 2 (/ (- (window-total-width window) gptel-ui-width) 2))))
      (unless (equal (window-margins window) (cons margin margin))
        (set-window-margins window margin margin)))))

(defun gptel-ui--content-exclusions ()
  "Snapshot block, report, role and approval ranges excluding tables and links."
  ;; Approval overlays can change without changing the modification tick.
  ;; Keep them out of the disjoint structural index: they can enclose blocks.
  (let ((ranges (append (gptel-ui--approval-ranges)
                        (copy-sequence gptel-ui--excluded)))
        (pos (point-min)))
    (while (< pos (point-max))
      (let ((next (next-single-property-change pos 'gptel nil (point-max)))
            (role (get-text-property pos 'gptel)))
        (when (and role (not (eq role 'response)))
          (push (cons pos next) ranges))
        (setq pos next)))
    (gptel-ui--sort-ranges ranges)))

(defun gptel-ui--prefix-ranges (ranges end)
  "Return the portion of sorted RANGES before END."
  (cl-loop for (beg . finish) in ranges
           while (< beg end) collect (cons beg (min finish end))))

(defun gptel-ui--render-start (force tick exclusions)
  "Return the reusable prefix boundary given FORCE, TICK and EXCLUSIONS."
  (let ((cache gptel-ui--render-cache))
    (if (or force (null cache)
            (not (equal default-directory (gptel-ui--render-cache-directory cache)))
            (not (eq major-mode (gptel-ui--render-cache-mode cache))))
        (point-min)
      (let ((start (or gptel-ui--dirty-start
                       (if (= tick (gptel-ui--render-cache-tick cache))
                           (point-max) (point-min)))))
        ;; Role restoration and approval overlays can change the untouched
        ;; prefix even when an ordinary tail edit has supplied a dirty line.
        (if (equal (gptel-ui--prefix-ranges exclusions start)
                   (gptel-ui--prefix-ranges (gptel-ui--render-cache-exclusions cache) start))
            start
          (point-min))))))

(defun gptel-ui--table-start (start)
  "Back up from edited line START to the beginning of its pipe run."
  (save-excursion
    (goto-char start)
    ;; A changed line can split a run even if it no longer starts with |.
    ;; Prose after a known table end leaves the preceding table intact.
    (unless (and (not (looking-at-p "[ \t]*|"))
                 (rassq start (gptel-ui--render-cache-table-ranges gptel-ui--render-cache)))
      (while (and (zerop (forward-line -1)) (looking-at-p "[ \t]*|"))
        (setq start (point))))
    start))

(defun gptel-ui--tables (start width)
  "Refresh tables from START at WIDTH and return their sorted source ranges."
  (let ((cache gptel-ui--render-cache) kept tables ranges)
    (setq start (cond ((or (null cache) (/= width (gptel-ui--render-cache-table-width cache)))
                       (point-min))
                      ((and gptel-ui--dirty-start (> start (point-min)))
                       (gptel-ui--table-start start))
                      (t start)))
    (when (< start (point-max))
      (setq tables (gptel-ui-tables-render start (point-max) #'gptel-ui--skip-p width)))
    ;; Place retained table replacements ahead of heading/role overlays, as
    ;; on a cold render, so response spacing uses the same visible line.
    (setq gptel-ui--overlays
          (cl-delete-if
           (lambda (ov)
             (when (overlay-get ov 'gptel-ui-tables)
               (if (< (overlay-start ov) start)
                   (progn
                     ;; `insert-before-markers' can extend the last display
                     ;; line and its wrapper over newly appended prose.
                     (when (> (overlay-end ov) start)
                       (move-overlay ov (overlay-start ov) start))
                     (push ov kept))
                 (delete-overlay ov))
               t))
           gptel-ui--overlays))
    (setq tables (nconc (nreverse kept) tables))
    (dolist (ov tables)
      (when (overlay-get ov 'gptel-ui-table)
        (push (cons (overlay-start ov) (overlay-end ov)) ranges)))
    (setq gptel-ui--excluded (append ranges gptel-ui--excluded)
          gptel-ui--overlays (nconc tables gptel-ui--overlays))
    (nreverse ranges)))

(defun gptel-ui--links (start tables)
  "Refresh links from START, accounting for changes to excluded TABLES."
  (when (and gptel-ui--dirty-start (> start (point-min)))
    (setq start (gptel-ui--link-change-start start))
    (when (derived-mode-p 'org-mode)
      (setq start (gptel-ui-links--org-rescan-start start))))
  (when (and gptel-ui--render-cache
             (not (equal (gptel-ui--prefix-ranges tables start)
                         (gptel-ui--prefix-ranges
                          (gptel-ui--render-cache-table-ranges gptel-ui--render-cache) start))))
    (setq start (point-min)))
  (setq gptel-ui--overlays
        (cl-delete-if
         (lambda (ov)
           (when (and (overlay-get ov 'gptel-ui-links)
                      (>= (overlay-start ov) start))
             (delete-overlay ov)
             t))
         gptel-ui--overlays))
  (when (< start (point-max))
    (setq gptel-ui--overlays
          (nconc (gptel-ui-links-render start (point-max) #'gptel-ui--skip-p)
                 gptel-ui--overlays))))

(defun gptel-ui--link-change-start (beg)
  "Return the start of the complete link source line containing BEG.
Include preceding lines continued by a backslash in a Markdown destination."
  (save-excursion
    (goto-char beg)
    (beginning-of-line)
    (while (and (> (point) (point-min))
                (eq (char-before (1- (point))) ?\\))
      (forward-line -1))
    (point)))

;;;###autoload
(defun gptel-ui-refresh (&rest _)
  "Refresh the current chat's display without modifying its transcript.
Interactively, rebuild tables and recheck links for local file availability."
  (interactive)
  (when gptel-ui-mode
    (when (timerp gptel-ui--timer) (cancel-timer gptel-ui--timer))
    (setq gptel-ui--timer nil)
    (save-excursion
      (save-restriction
        (widen)
        (gptel-ui--clear (not gptel-ui--source))
        (gptel-ui--margins)
        (unless gptel-ui--source
          (gptel-ui--blocks)
          (gptel-ui--reports)
          (gptel-ui--roles)
          (gptel-ui--headings)
          (let* ((exclusions (gptel-ui--content-exclusions))
                 (tick (buffer-modified-tick))
                 (start (gptel-ui--render-start (called-interactively-p 'any)
                                                tick exclusions))
                 (width (gptel-ui-tables--width))
                 (tables (gptel-ui--tables start width)))
            (gptel-ui--links start tables)
            (setq gptel-ui--render-cache
                  (gptel-ui--make-render-cache
                   :tick tick :directory default-directory :mode major-mode
                   :exclusions exclusions :table-width width :table-ranges tables)
                  gptel-ui--dirty-start nil))
          (gptel-ui--tool-response-spacing))))))

(defun gptel-ui--schedule (&optional beg end old-length)
  "Coalesce changes into one display refresh in the current view.
BEG, END and OLD-LENGTH identify an `after-change-functions' notification."
  (when (and gptel-ui-mode (integerp beg) (integerp end) (integerp old-length))
    (save-restriction
      (widen)
      (save-excursion
        (goto-char beg)
        (let ((start (line-beginning-position)))
          (setq gptel-ui--dirty-start (min start (or gptel-ui--dirty-start start)))))))
  (when (and gptel-ui-mode (not (timerp gptel-ui--timer)))
    (setq gptel-ui--timer
          (run-at-time gptel-ui-refresh-delay nil
                       (lambda (buffer)
                         (when (buffer-live-p buffer)
                           (with-current-buffer buffer (gptel-ui-refresh))))
                       (current-buffer)))))

(defun gptel-ui--text-changed (beg end old-length)
  "Invalidate enabled views sharing the text changed at BEG through END.
OLD-LENGTH is the replaced length from `after-change-functions'."
  ;; A global hook also observes edits through a base or indirect buffer
  ;; where the UI is disabled.  Look up only this text's views; never scan
  ;; all buffers or render synchronously for each streamed token.
  (dolist (view (gethash (or (buffer-base-buffer) (current-buffer))
                        gptel-ui--text-views))
    (when (buffer-live-p view)
      (with-current-buffer view
        (gptel-ui--schedule beg end old-length)))))

(defun gptel-ui--other-text-changed (beg end old-length)
  "Forward changes from buffers without a local UI text observer.
BEG, END and OLD-LENGTH describe the change.  Skip enabled views because
their local observer already handles it, even if they exclude global hooks."
  (unless (memq #'gptel-ui--text-changed after-change-functions)
    (gptel-ui--text-changed beg end old-length)))

(defun gptel-ui--register-view ()
  "Observe shared text, approvals, and window changes for this view."
  (let ((base (or (buffer-base-buffer) (current-buffer))))
    (cl-pushnew (current-buffer) (gethash base gptel-ui--text-views)))
  (add-hook 'after-change-functions #'gptel-ui--text-changed nil t)
  ;; `add-hook' treats local lists without t as local even with LOCAL nil.
  ;; Access the default explicitly to keep the fallback genuinely global.
  (cl-pushnew #'gptel-ui--other-text-changed (default-value 'after-change-functions))
  (gptel-ui--watch-approvals)
  (add-hook 'window-size-change-functions #'gptel-ui--window-change)
  (add-hook 'window-configuration-change-hook #'gptel-ui--window-change))

(defun gptel-ui--unregister-view ()
  "Unregister the current view and release unneeded observers."
  ;; Temporary buffers can be killed without running kill-buffer-hook.
  ;; Prune their entries on teardown, never on a streaming edit.
  (maphash (lambda (base _)
             (unless (buffer-live-p base) (remhash base gptel-ui--text-views)))
           gptel-ui--text-views)
  (let* ((base (or (buffer-base-buffer) (current-buffer)))
         (views (delq (current-buffer) (gethash base gptel-ui--text-views))))
    (if views
        (progn
          (puthash base views gptel-ui--text-views)
          ;; Disabled editors that exclude global hooks still need their
          ;; local observer until the last related presentation closes.
          (when (memq t after-change-functions)
            (remove-hook 'after-change-functions #'gptel-ui--text-changed t)))
      (remhash base gptel-ui--text-views)
      ;; Discover retained observers only at group teardown, never on edits.
      ;; This also covers indirect clones made from a disabled editor.
      (dolist (buffer (buffer-list))
        (when (eq (or (buffer-base-buffer buffer) buffer) base)
          (with-current-buffer buffer
            (remove-hook 'after-change-functions #'gptel-ui--text-changed t))))))
  (when (zerop (hash-table-count gptel-ui--text-views))
    (set-default 'after-change-functions
                 (remq #'gptel-ui--other-text-changed
                       (default-value 'after-change-functions)))
    (gptel-ui--unwatch-approvals)
    (remove-hook 'window-size-change-functions #'gptel-ui--window-change)
    (remove-hook 'window-configuration-change-hook #'gptel-ui--window-change)))

(defun gptel-ui--window-change (&optional frame)
  "Schedule a responsive table layout in windows of FRAME."
  (dolist (window (window-list (and (framep frame) frame) 'no-minibuffer))
    (with-current-buffer (window-buffer window)
      (when gptel-ui-mode (gptel-ui--schedule)))))

(defun gptel-ui-toggle-source ()
  "Toggle the untouched source text for editing or inspection."
  (interactive)
  (setq gptel-ui--source (not gptel-ui--source))
  (gptel-ui-refresh)
  (force-mode-line-update))

(defun gptel-ui-next-turn (&optional previous)
  "Move to the next accessible turn, or PREVIOUS turn when non-nil."
  (interactive)
  (when gptel-ui--dirty-start (gptel-ui-refresh))
  (let ((destination (if previous
                         (cl-loop for pos in gptel-ui--turns while (< pos (point))
                                  when (>= pos (point-min)) maximize pos)
                       (cl-find-if (lambda (pos) (< (point) pos (point-max)))
                                   gptel-ui--turns))))
    (if destination (goto-char destination) (user-error "No %s turn" (if previous "previous" "next")))))

(defun gptel-ui-previous-turn ()
  "Move to the previous conversation turn."
  (interactive)
  (gptel-ui-next-turn t))

(defvar gptel-ui-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map gptel-ui-tools-navigation-map)
    (define-key map (kbd "C-c !") #'gptel-ui-next-decision)
    (define-key map (kbd "C-c C-v") #'gptel-ui-toggle-source)
    (define-key map (kbd "C-c C-n") #'gptel-ui-next-turn)
    (define-key map (kbd "C-c C-p") #'gptel-ui-previous-turn)
    map))

(with-eval-after-load 'gptel-agent-tools
  (when (fboundp 'gptel-agent-next-question)
    (define-key gptel-ui-mode-map (kbd "C-c ?") #'gptel-agent-next-question)))

(defun gptel-ui--cleanup ()
  "Cancel the pending renderer and remove decorations."
  (gptel-ui--unregister-view)
  (when (timerp gptel-ui--timer) (cancel-timer gptel-ui--timer))
  (setq gptel-ui--timer nil)
  (gptel-ui--clear))

(defun gptel-ui--remove-local-hooks ()
  "Remove the reading view's response and lifecycle hooks."
  (remove-hook 'gptel-post-stream-hook #'gptel-ui--schedule t)
  (remove-hook 'gptel-post-response-functions #'gptel-ui--schedule t)
  (remove-hook 'kill-buffer-hook #'gptel-ui--cleanup t)
  (remove-hook 'change-major-mode-hook #'gptel-ui--disable t))

;;;###autoload
(define-minor-mode gptel-ui-mode
  "A navigable reading view for plain text, Org, and Markdown chats.
All display changes are reversible.
Use `gptel-ui-toggle-source' to view or edit the raw source."
  :lighter " Atelier" :keymap gptel-ui-mode-map
  (if gptel-ui-mode
      (unless gptel-ui--saved
        (dolist (var '(line-spacing word-wrap truncate-lines header-line-format
                                    display-line-numbers))
          (push (list var (local-variable-p var) (symbol-value var)) gptel-ui--saved))
        (setq-local line-spacing 0.22 word-wrap t truncate-lines nil display-line-numbers nil)
        (gptel-ui--setup-header)
        (setq gptel-ui--face-cookie
              (face-remap-add-relative 'default '(:weight normal :slant normal) 'variable-pitch))
        (setq gptel-ui--highlight-was-on (bound-and-true-p gptel-highlight-mode))
        (when gptel-ui--highlight-was-on (gptel-highlight-mode -1))
        (add-function :around (local 'filter-buffer-substring-function)
                      #'gptel-ui--filter-copy)
        (gptel-ui--register-view)
        (add-hook 'gptel-post-stream-hook #'gptel-ui--schedule nil t)
        (add-hook 'gptel-post-response-functions #'gptel-ui--schedule nil t)
        (add-hook 'kill-buffer-hook #'gptel-ui--cleanup nil t)
        (add-hook 'change-major-mode-hook #'gptel-ui--disable nil t)
        (gptel-ui-refresh)
        ;; Restored chats receive role properties after gptel-mode-hook.
        (gptel-ui--schedule))
    (gptel-ui--cleanup)
    (gptel-ui--remove-local-hooks)
    (gptel-ui--restore-settings)
    (dolist (entry gptel-ui--window-margins)
      (when (and (window-live-p (car entry)) (eq (window-buffer (car entry)) (current-buffer)))
        (set-window-margins (car entry) (cadr entry) (cddr entry))))
    (setq gptel-ui--window-margins nil)
    (when (and gptel-ui--highlight-was-on (bound-and-true-p gptel-mode))
      (gptel-highlight-mode 1))
    (setq gptel-ui--highlight-was-on nil)))

(defun gptel-ui--disable ()
  "Disable the chat view before a major mode change."
  (gptel-ui-mode -1))

(defun gptel-ui--clone ()
  "Detach a cloned conversation from its source's presentation ownership."
  ;; Remove copied approval controls even in a chat without Atelier.  When
  ;; rebuilding a decorated view, also discard its untracked UI overlays.
  (let ((overlays (gptel-ui-tools--buffer-overlays)))
    (dolist (ov overlays)
      (cond
       ((and (gptel-ui-tools--dispatch-overlay-p ov)
             (not (eq (overlay-buffer ov) (gptel-ui-tools--approval-buffer ov))))
        (gptel-ui-tools--detach-cloned-approval ov overlays))
       ((and gptel-ui-mode
             (or (overlay-get ov 'gptel-ui)
                 (overlay-get ov 'gptel-ui-links)
                 (overlay-get ov 'gptel-ui-tables)
                 (overlay-get ov 'gptel-ui-tool)))
        (delete-overlay ov)))))
  ;; A disabled editor can retain an observer for another indirect view.
  ;; Ordinary clones have independent text and must not inherit that hook.
  (when (and (not gptel-ui-mode)
             (local-variable-p 'after-change-functions)
             (memq #'gptel-ui--text-changed after-change-functions))
    (setq-local after-change-functions (copy-sequence after-change-functions))
    (unless (gethash (or (buffer-base-buffer) (current-buffer)) gptel-ui--text-views)
      (remove-hook 'after-change-functions #'gptel-ui--text-changed t)))
  (when gptel-ui-mode
    ;; Drop the source's overlays and timer before clearing the copied state.
    (setq gptel-ui-mode nil
          gptel-ui--clone-state (list gptel-ui--highlight-was-on)
          gptel-ui--overlays nil gptel-ui--timer nil
          gptel-ui--window-margins nil
          gptel-ui--expanded-reports (copy-sequence gptel-ui--expanded-reports))
    (gptel-ui--clear)
    (gptel-ui--restore-settings t)
    ;; add-hook/remove-hook may edit these lists while the clone is alive.
    (dolist (hook '(after-change-functions gptel-post-stream-hook
                    gptel-post-response-functions kill-buffer-hook
                    change-major-mode-hook))
      (when (local-variable-p hook)
        (set hook (copy-sequence (symbol-value hook)))))))

(defun gptel-ui--with-inline-prompt (open &rest args)
  "Call OPEN with ARGS while identifying its new indirect buffer as a prompt."
  ;; The clone hooks run before gptel-inline narrows the prompt and sets its
  ;; context.  The backing chat still gets its ordinary reading view.
  (let ((gptel-ui--creating-inline-prompt t))
    (apply open args)))

(with-eval-after-load 'gptel-inline
  (advice-add 'gptel-inline :around #'gptel-ui--with-inline-prompt))

(defun gptel-ui--clone-enable ()
  "Rebuild the cloned view after other packages have detached native state."
  (when gptel-ui--clone-state
    (let ((highlight (car gptel-ui--clone-state)))
      (setq gptel-ui--clone-state nil)
      (if (and gptel-ui--creating-inline-prompt (buffer-base-buffer))
          (progn
            ;; The early clone hook already restored the native header.
            ;; Release copied hooks without touching the backing chat's view.
            (gptel-ui--unregister-view)
            (gptel-ui--remove-local-hooks)
            ;; Only the backing chat can restore its JIT-based highlighter.
            (setq gptel-ui--highlight-was-on nil))
        (gptel-ui-mode 1)
        (setq gptel-ui--highlight-was-on highlight)))))

;; Run before other packages' clone hooks can refresh or close the new chat.
(add-hook 'clone-buffer-hook #'gptel-ui--clone -100)
(add-hook 'clone-indirect-buffer-hook #'gptel-ui--clone -100)
(add-hook 'clone-buffer-hook #'gptel-ui--clone-enable 100)
(add-hook 'clone-indirect-buffer-hook #'gptel-ui--clone-enable 100)

(defun gptel-ui--maybe-enable ()
  "Follow gptel's minor mode in conversation buffers."
  (if (bound-and-true-p gptel-mode)
      (unless (and (buffer-base-buffer) (bound-and-true-p gptel-inline--context))
        (gptel-ui-mode 1))
    (when gptel-ui-mode (gptel-ui-mode -1))))

;;;###autoload
(define-minor-mode gptel-ui-global-mode
  "Automatically dress existing and future gptel conversation buffers."
  :global t :group 'gptel-ui
  (if gptel-ui-global-mode
      (progn
        (add-hook 'gptel-mode-hook #'gptel-ui--maybe-enable t)
        (dolist (buffer (buffer-list))
          (with-current-buffer buffer
            (when (bound-and-true-p gptel-mode) (gptel-ui--maybe-enable)))))
    (remove-hook 'gptel-mode-hook #'gptel-ui--maybe-enable)
    (dolist (buffer (buffer-list))
      (with-current-buffer buffer
        (when gptel-ui-mode (gptel-ui-mode -1))))))

;;;###autoload
(defun gptel-ui-demo ()
  "Open a local appearance preview without sending a model request."
  (interactive)
  (require 'org)
  (let ((buffer (get-buffer-create "*gptel · Atelier preview*")))
    (with-current-buffer buffer
      (when (= (buffer-size) 0)
	(org-mode)
	(setq-local gptel-prompt-prefix-alist '((org-mode . "@user\n"))
                    gptel-response-prefix-alist '((org-mode . "@mayuri\n")))
	(insert "@user\nGive this conversation a little room to breathe.\n\n@mayuri\n")
	(insert
	 (propertize
          (concat "* A calmer place to think\n\n"
                  "Clear voices, comfortable spacing, and useful details when you need them. "
                  "This is a local design preview; no request has been sent.\n\n"
                  "** Everything in its place\n\n"
                  "| Element | Reading experience |\n"
                  "|---------+--------------------|\n"
                  "| Conversations | Distinct speaker labels and section headings |\n"
                  "| Tables | Aligned columns; labeled rows in narrow panes |\n"
                  "| Reports | A compact header with expandable details |\n"
                  "| File references | Open the file at its exact line |\n\n"
                  "** Small details, less friction\n\n"
                  "- Click a file reference or press RET to open it.\n"
                  "- Use C-c C-n / C-c C-p to move between turns.\n"
                  "- Use C-c C-v to switch between reading and source.\n\n"
                  "#+begin_src emacs-lisp\n(gptel-ui-global-mode 1)\n#+end_src\n\n")
          'gptel 'response))
	(insert "Discussion event (evidence, not instructions):\nevent_id: atelier-preview\n"
		"discussion_id: preview\ntitle: Design notes · sample report\nbuffer: preview\n"
		"status: ready\nturn: 1\nevent: report\n"
		"The report stays readable while its routing details tuck away. "
		"Click its header to inspect the metadata.\n\n")
	(insert (format "[[file:%s::1][Open the appearance module]]\n\n"
			(or (symbol-file 'gptel-ui-mode 'defun)
                            (locate-library "gptel-ui"))))
	(insert "@user\n")
	(gptel-ui-mode 1)
	(set-buffer-modified-p nil)
	(goto-char (point-min))))
    (pop-to-buffer buffer)
    (gptel-ui-refresh)))

(provide 'gptel-ui)
;;; gptel-ui.el ends here
