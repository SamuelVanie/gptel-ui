;;; gptel-ui-links.el --- Readable links in chats -*- lexical-binding: t; -*-

;;; Commentary:

;; Presentation-only links for chat transcripts.  Destinations are resolved
;; when activated, so restored conversations can acquire their workspace later.

;;; Code:

(require 'gptel-ui-compat)

(require 'cl-lib)
(require 'subr-x)
(require 'browse-url)
(require 'url-util)
(require 'project)

(defvar org-link-bracket-re)
(defvar org-link-types-re)
(declare-function org-element-at-point "org-element" (&optional epom cached-only))
(declare-function org-element-property "org-element-ast" (property node &optional dflt force-undefer))
(declare-function org-element-type "org-element-ast" (element &optional anonymous))
(declare-function org-element-link-parser "org-element" ())
(declare-function org-element-put-property "org-element-ast" (node property value))
(declare-function org-link-open "ol" (link &optional arg))
(declare-function gptel-agent-discussion-report-directory "gptel-agent-discussion"
                  (event-id discussion-id &optional beg))
(declare-function gptel-ui-refresh "gptel-ui" (&rest _))

(defvar gptel-ui-links--table-report nil
  "Report overlay in the chat while rendering a table in a temporary buffer.")

(defface gptel-ui-link
  '((t (:inherit link :underline t)))
  "Face for actionable chat references."
  :group 'gptel-ui)

(defvar gptel-ui-links-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-c C-o") #'gptel-ui-links-open)
    (define-key map (kbd "RET") #'gptel-ui-links-open)
    (define-key map [mouse-1] #'gptel-ui-links-open)
    map)
  "Keymap on chat links.")

(defun gptel-ui-links--drive-path-p (path)
  "Whether PATH starts with a Windows drive letter and a single separator."
  (string-match-p "\\`[A-Za-z]:[/\\\\]\\(?:[^/\\\\]\\|\\'\\)" path))

(defun gptel-ui-links--destination (target)
  "Parse TARGET into a web or local file destination, or nil.
Only HTTP(S) URLs and local file references are supported."
  (let ((path (string-trim target)) line column)
    (cond
     ((string-match-p "\\`https?://[^[:space:]]+\\'" path)
      (list :type 'web :url path))
     (t
      (when (string-match
             "\\(?:#L\\|::?\\)\\([0-9]+\\)\\(?:[:.]\\([0-9]+\\)\\)?\\(?:-L?[0-9]+\\)?\\'"
             path)
        (setq line (string-to-number (match-string 1 path))
              column (and (match-string 2 path)
                          (string-to-number (match-string 2 path)))
              path (substring path 0 (match-beginning 0))))
      (when (string-prefix-p "file:" path)
        (setq path (substring path 5))
        (cond ((string-prefix-p "///" path) (setq path (substring path 2)))
              ((string-prefix-p "//localhost/" path)
               (setq path (substring path 11)))
              ((string-prefix-p "//" path) (setq path "")))
        ;; A local file URI can spell the drive root as file:///C:/.
        (when (and (string-prefix-p "/" path)
                   (gptel-ui-links--drive-path-p (substring path 1)))
          (setq path (substring path 1))))
      (setq path (decode-coding-string (url-unhex-string path) 'utf-8))
      (let ((drive (gptel-ui-links--drive-path-p path)))
        (unless (or (string-empty-p path)
                    (string-prefix-p "#" path)
                    (string-match-p "\\`[/\\\\][/\\\\]" path)
                    (string-match-p "[\n\r\0]" path)
                    (and (not drive)
                         (string-match-p "\\`[[:alpha:]][[:alnum:]+.-]*:" path))
                    (file-remote-p path))
          (list :type 'file :path (if drive (subst-char-in-string ?\\ ?/ path) path)
                :line line :column column)))))))

(defun gptel-ui-links--report-at (pos)
  "Return the report body overlay covering POS, including inside table cells."
  (or gptel-ui-links--table-report
      (cl-find-if (lambda (ov) (overlay-get ov 'gptel-ui-report-origin))
                  (overlays-at pos))))

(defun gptel-ui-links--report-call (function buffer event discussion beg)
  "Ask Agent FUNCTION to verify EVENT and DISCUSSION at BEG in BUFFER's chat."
  (when (and event discussion (buffer-live-p buffer) (fboundp function))
    (ignore-errors
      (save-match-data
        (with-current-buffer (or (buffer-base-buffer buffer) buffer)
          (save-excursion
            (save-restriction
              (widen)
              (funcall function event discussion beg))))))))

(defun gptel-ui-links--report-directory (report)
  "Revalidate REPORT with Agent in the parent chat and return its local root."
  (pcase (overlay-get report 'gptel-ui-report-origin)
    (`(,event ,discussion ,beg)
     (let ((dir (gptel-ui-links--report-call
                 #'gptel-agent-discussion-report-directory (overlay-buffer report)
                 event discussion beg)))
       (and (stringp dir) (file-name-absolute-p dir)
            (not (file-remote-p dir)) (file-directory-p dir) dir)))))

(defun gptel-ui-links--resolve (path &optional visit)
  "Resolve PATH at point, explaining unavailable worktrees on VISIT.
Reports never fall back to a same-named file in the parent chat."
  (if-let* (((not (file-name-absolute-p path)))
            ((not (gptel-ui-links--drive-path-p path)))
            (report (gptel-ui-links--report-at (point))))
      (if-let* ((dir (gptel-ui-links--report-directory report)))
          (let ((file (expand-file-name path dir)))
            (unless (file-remote-p file) file))
        (when visit
          (user-error "Original discussion worktree unavailable or report unverified")))
    (gptel-ui-links--resolve-in-chat path)))

(defun gptel-ui-links--resolve-in-chat (path)
  "Resolve local PATH against the current chat or its project root."
  ;; A restored Windows transcript may be read on another system.  Never
  ;; reinterpret its drive as a project-relative directory named "C:".
  (let ((expanded (unless (and (gptel-ui-links--drive-path-p path)
                               (not (file-name-absolute-p path)))
                    (expand-file-name path default-directory))))
    (when (and expanded (not (file-remote-p expanded)))
      (cond
       ((file-exists-p expanded) expanded)
       ((or (file-name-absolute-p path) (string-prefix-p "~" path)) expanded)
       (t
        (let* ((project (ignore-errors (project-current nil default-directory)))
               (root (and project (project-root project)))
               (candidate (and root (expand-file-name path root))))
          (if (and candidate (not (file-remote-p candidate))
                   (file-exists-p candidate))
              candidate
            expanded)))))))

(defun gptel-ui-links--visit (target)
  "Visit TARGET, opening a local reference in another window."
  (let ((destination (gptel-ui-links--destination target)))
    (pcase (plist-get destination :type)
      ('web (browse-url (plist-get destination :url)))
      ('file
       (let ((file (gptel-ui-links--resolve
                    (plist-get destination :path) t)))
         (unless (and file (file-exists-p file))
           (user-error "File not found: %s" (or file target)))
         (find-file-other-window file)
         (when-let* ((line (plist-get destination :line)))
           (widen)
           (goto-char (point-min))
           (forward-line (max 0 (1- line)))
           (when-let* ((column (plist-get destination :column)))
             (move-to-column (max 0 (1- column)))))
         (when (fboundp 'pulse-momentary-highlight-one-line)
           (pulse-momentary-highlight-one-line (point)))))
      (_ (user-error "Unsupported chat link: %s" target)))))

(defun gptel-ui-links--target-text (target)
  "Return the display text for a chat or native Org table link TARGET."
  (if (eq (car-safe target) 'org) (cdr target) target))

(defun gptel-ui-links--table-target ()
  "Select a destination from the rendered table at point, if any."
  (let (choices seen)
    (dolist (line (get-char-property (point) 'gptel-ui-table-lines))
      (let ((position 0))
        (while (< position (length line))
          (let* ((target (get-text-property position 'gptel-ui-link line))
                 (next (next-single-property-change
                        position 'gptel-ui-link line (length line))))
            (when (and target (not (member target seen)))
              (let ((label (string-trim
                            (replace-regexp-in-string
                             "[[:space:]\n]+" " "
                             (substring-no-properties line position next)))))
                (push target seen)
                (push (cons (format "%s  —  %s" label
                                    (gptel-ui-links--target-text target))
                            target)
                      choices)))
            (setq position next)))))
    (setq choices (nreverse choices))
    (cond ((null choices) nil)
          ((null (cdr choices)) (cdar choices))
          (t (cdr (assoc (completing-read "Open table link: " choices nil t)
                         choices))))))

(defun gptel-ui-links--open-org (target)
  "Open native Org table TARGET, verifying report files at activation."
  ;; Let Org separate the search option from the file name.  Resolve only
  ;; the path so Org still handles headings, custom IDs and fuzzy searches.
  (require 'org-element)
  (let ((link (with-temp-buffer
                (insert target)
                (goto-char (point-min))
                (org-element-link-parser))))
    (unless (and link (= (org-element-property :end link) (1+ (length target))))
      (user-error "Invalid Org table link"))
    (when (and (equal (org-element-property :type link) "file")
               (gptel-ui-links--report-at (point)))
      (org-element-put-property
       link :path (or (gptel-ui-links--resolve (org-element-property :path link) t)
                      (user-error "Unsupported report file"))))
    (org-link-open link current-prefix-arg)))

(defun gptel-ui-links-open (&optional event)
  "Open the chat reference at point or mouse EVENT.
From the keyboard, select among links when point is inside a rendered table."
  (interactive (list (when (mouse-event-p last-input-event) last-input-event)))
  (let* ((display (and event (posn-string (event-start event))))
         (display-target (and display
                              (get-text-property (cdr display)
                                                 'gptel-ui-link
                                                 (car display)))))
    (when event (mouse-set-point event))
    ;; Rebuild report boundaries after pending edits, including edits in a
    ;; different view of the same text, before trusting the link at point.
    (when (bound-and-true-p gptel-ui--dirty-start)
      (gptel-ui-refresh)
      ;; A mouse event keeps the old display string even after the table or
      ;; Markdown link has been replaced.  Check the same displayed cell.
      (when display-target
        (let ((current (get-char-property (point) 'display)))
          (unless (and (stringp current) (< (cdr display) (length current))
                       (equal display-target
                              (get-text-property (cdr display) 'gptel-ui-link current)))
            (user-error "Chat link changed.  Choose it again")))))
    (let ((target
         (or display-target
             (get-text-property (point) 'gptel-ui-link)
             (cl-loop for overlay in (overlays-at (point))
                      thereis (overlay-get overlay 'gptel-ui-link))
             (and (not event) (gptel-ui-links--table-target)))))
      (unless target (user-error "No chat link at point"))
      (if (eq (car-safe target) 'org)
          (gptel-ui-links--open-org (cdr target))
        (gptel-ui-links--visit target)))))

(defun gptel-ui-links-string (label target)
  "Return clickable LABEL for TARGET for use in display strings."
  (propertize label
              'gptel-ui-link target
              'face 'gptel-ui-link
              'mouse-face 'highlight
              'keymap gptel-ui-links-map
              'help-echo (concat (gptel-ui-links--target-text target)
                                 "\nRET or click to open")))

(defun gptel-ui-links--markdown-target (text)
  "Extract the destination from Markdown TEXT, ignoring an optional title."
  (setq text (string-trim text))
  (cond ((string-match "\\`<\\([^>]+\\)>\\(?:[ \t]+.*\\)?\\'" text)
         (setq text (match-string 1 text)))
        ((string-match "\\`\\(.+?\\)[ \t]+\\(?:\"[^\"]*\"\\|'[^']*'\\)\\'" text)
         (setq text (match-string 1 text))))
  (replace-regexp-in-string "\\\\\\([][()<>\\\\]\\)" "\\1" text))

(defun gptel-ui-links--closing-paren (limit)
  "Find a balanced closing parenthesis before LIMIT from point.
Point is initially just after the opening parenthesis."
  (let ((depth 1) done)
    (while (and (> depth 0) (< (point) limit) (not done))
      (pcase (char-after)
        (?\n (setq done t))
        (?\\ (forward-char) (when (< (point) limit) (forward-char)))
        (?\( (cl-incf depth) (forward-char))
        (?\) (cl-decf depth) (forward-char))
        (_ (forward-char))))
    (when (= depth 0) (point))))

(defun gptel-ui-links--trim-bare (target)
  "Trim sentence punctuation and unmatched delimiters from bare TARGET."
  (let ((end (length target)) parens brackets)
    ;; Count unmatched delimiters at most once per kind, even when a
    ;; streamed path is followed by a long string of closing brackets.
    (while (and (> end 0)
                (pcase (aref target (1- end))
                  ((or ?. ?, ?\; ?: ?! ??) t)
                  (?\)
                   (unless parens
                     (setq parens (- (cl-count ?\) target) (cl-count ?\( target))))
                   (>= (cl-decf parens) 0))
                  (?\]
                   (unless brackets
                     (setq brackets (- (cl-count ?\] target) (cl-count ?\[ target))))
                   (>= (cl-decf brackets) 0))))
      (cl-decf end))
    (if (= end (length target)) target (substring target 0 end))))

(defun gptel-ui-links--overlap-p (begin end ranges)
  "Whether BEGIN through END overlaps sorted disjoint RANGES.
RANGES is a vector of half-open (START . END) intervals."
  (let ((lo 0) (hi (length ranges)))
    (while (< lo hi)
      (let ((mid (/ (+ lo hi) 2)))
        (if (<= (cdr (aref ranges mid)) begin)
            (setq lo (1+ mid))
          (setq hi mid))))
    (and (< lo (length ranges)) (< (car (aref ranges lo)) end))))

(defun gptel-ui-links--org-chat-target-p (target destination)
  "Whether Org TARGET can be opened using chat link DESTINATION."
  (pcase (plist-get destination :type)
    ('web (not (string-search "\\" target)))
    ('file
     (let ((path (plist-get destination :path)))
       (and (not (string-search "\n" target))
            (or (not (string-search "\\" target))
                (and (gptel-ui-links--drive-path-p path)
                     (not (string-match-p "\\\\[][]" target))))
            (not (string-search "::" path))
            (or (string-prefix-p "file:" target)
                (gptel-ui-links--drive-path-p path)
                (file-name-absolute-p target)
                (string-match-p "\\`\\.\\.?/" target)
                ;; A numeric location on an existing workspace file is a chat
                ;; reference.  Let Org handle fuzzy names and its own schemes.
                (and (plist-get destination :line)
                     (not (string-prefix-p "*" target))
                     (not (string-match-p org-link-types-re target))
                     (or (gptel-ui-links--report-at (point))
                         (when-let* ((file (gptel-ui-links--resolve path)))
                           (file-regular-p file))))))))))

(defun gptel-ui-links--org-rescan-start (start)
  "Return START or the line of an earlier possible Org bracket link opener."
  (save-excursion
    (goto-char start)
    (let (opening)
      ;; A label can contain a literal [[.  Look back to the last completed
      ;; link or blank line once per refresh and retain the earliest opener.
      (while (and (re-search-backward "\\[\\[\\|\\]\\]\\|^[ \t]*\n" nil t)
                  (cond ((looking-at-p "\\[\\[") (setq opening (point)))
                        ((eq (char-before) ?\\) t))))
      (if opening (progn (goto-char opening) (line-beginning-position)) start))))

(defun gptel-ui-links--org-contents-end (opening)
  "Return the end of Org contents allowing multiline links at OPENING."
  (save-match-data
    (save-excursion
      (goto-char opening)
      (let ((element (org-element-at-point)))
        (if (and (memq (org-element-type element) '(paragraph verse-block))
                 (<= (org-element-property :contents-begin element) opening))
            (org-element-property :contents-end element)
          opening)))))

(defun gptel-ui-links--org-brackets (end visit)
  "Call VISIT with the match data for each Org bracket link up to END.
Limit the native grammar to each run of nonblank lines.  Ask Org about
multiline matches since descriptions cannot span element boundaries."
  (while (search-forward "[[" end t)
    (let* ((begin (- (point) 2))
           (paragraph-end (if (re-search-forward "^[ \t]*\n" end t) (point) end))
           (contents-end begin)
           ;; A streamed paragraph may contain many incomplete openers.
           (limit (save-excursion
                    (goto-char paragraph-end)
                    (when (search-backward "]]" begin t) (+ (point) 2)))))
      (when limit
        (goto-char begin)
        (while (re-search-forward org-link-bracket-re limit t)
          (let ((opening (match-beginning 0)))
            (if (or (>= opening (line-beginning-position))
                    (progn
                      (when (<= contents-end opening)
                        (setq contents-end (gptel-ui-links--org-contents-end opening)))
                      (<= (match-end 0) contents-end)))
                (funcall visit)
              ;; A malformed opener can precede another, valid bracket link.
              (goto-char (+ opening 2))))))
      (goto-char paragraph-end))))

(defun gptel-ui-links-render (start end &optional skip-p org-table-cell)
  "Return link overlays in source order for START through END.
Leave source text unchanged.
SKIP-P, when non-nil, receives candidate start and end positions; a
non-nil result excludes the link.  ORG-TABLE-CELL means rendering an Org
cell in a temporary buffer, where native links need display actions.
The caller owns the returned overlays."
  (save-excursion
    (let ((org-links (or org-table-cell (derived-mode-p 'org-mode)))
          overlays ranges pending (index []))
      (cl-labels
          ;; Each grammar pass visits nonoverlapping candidates in source
          ;; order.  Only earlier, higher-precedence passes need indexing.
          ;; Merge once per pass, rather than walking every accepted overlay
          ;; for every candidate (quadratic even for ordinary bare URLs).
          ((next-pass ()
             (setq ranges (cl-merge 'list ranges (nreverse pending)
                                    #'< :key #'car)
                   pending nil
                   index (vconcat ranges)))
           (covered (begin finish)
             (or (and skip-p (funcall skip-p begin finish))
                 (gptel-ui-links--overlap-p begin finish index)))
           (decorate (begin finish target label)
             (let ((ov (make-overlay begin finish nil nil nil)))
               (overlay-put ov 'gptel-ui-links t)
               (overlay-put ov 'gptel-ui-link target)
               (overlay-put ov 'face 'gptel-ui-link)
               (overlay-put ov 'mouse-face 'highlight)
               (overlay-put ov 'keymap gptel-ui-links-map)
               (overlay-put ov 'help-echo (concat (gptel-ui-links--target-text target)
                                                  "\nRET or click to open"))
               (overlay-put ov 'priority 30)
               (overlay-put ov 'evaporate t)
               (when label (overlay-put ov 'display (gptel-ui-links-string label target)))
               (push (cons begin finish) pending)
               (push ov overlays)))
           (add-link (begin finish target &optional label existing-only org-bracket)
             (unless (covered begin finish)
               (save-excursion
                 (goto-char begin)
                 (let* ((destination (gptel-ui-links--destination target))
                        (report (gptel-ui-links--report-at begin))
                        ;; Keep locations actionable even after a worktree
                        ;; disappears, so activation can explain the failure.
                        (existing-only (and existing-only
                                            (not (and (plist-get destination :line) report))))
                        (file (and existing-only
                                   (eq (plist-get destination :type) 'file)
                                   (gptel-ui-links--resolve
                                    (plist-get destination :path)))))
                   (cond
                    ;; A draft appended to an event cannot complete its link.
                    ((and report (not gptel-ui-links--table-report)
                          (> finish (overlay-end report))) nil)
                    ((and org-links org-bracket
                          (not (gptel-ui-links--org-chat-target-p target destination)))
                     ;; Keep unsupported protocols and remote references out
                     ;; of the table chooser.  A custom ID starts with "#"
                     ;; and intentionally has no chat destination.
                     (if (and org-table-cell
                              (or destination (string-prefix-p "#" target)))
                         (decorate begin finish (cons 'org (concat "[[" target "]]")) label)
                       ;; Keep Org's bindings and don't linkify its description.
                       (push (cons begin finish) pending)))
                    ((and destination
                          (or (not existing-only) (and file (file-exists-p file))))
                     (decorate begin finish target label))))))))
        ;; Org links first so their nested brackets cannot become Markdown links.
        (goto-char start)
        (let ((visit (lambda ()
                       (add-link (match-beginning 0) (match-end 0)
                                 (match-string-no-properties 1)
                                 (or (match-string-no-properties 2)
                                     (match-string-no-properties 1)) nil t))))
          (if org-links
              (gptel-ui-links--org-brackets end visit)
            (while (re-search-forward
                    "\\[\\[\\([^]\n]+\\)\\]\\(?:\\[\\([^]\n]*\\)\\]\\)?\\]" end t)
              (funcall visit))))
        (next-pass)
        (goto-char start)
        (while (re-search-forward "\\[\\([^]\n]+\\)\\](" end t)
          (let ((begin (match-beginning 0))
                (label (match-string-no-properties 1))
                (destination-start (point)))
            (when-let* ((finish (gptel-ui-links--closing-paren end)))
              (unless (eq (char-before begin) ?!)
                (add-link begin finish
                          (gptel-ui-links--markdown-target
                           (buffer-substring-no-properties
                            destination-start (1- finish)))
                          (string-trim label "`+" "`+"))))))
        ;; Markdown and Org code-quoted paths, including slashless names.
        (dolist (pattern '("`\\([^`\n]+\\)`" "=\\([^=\n]+\\)="
                           "~\\([^~\n]+\\)~"))
          (next-pass)
          (goto-char start)
          (while (re-search-forward pattern end t)
            (let ((begin (match-beginning 0)) (finish (match-end 0))
                  (target (match-string-no-properties 1)))
              (add-link begin finish target target t))))
        (next-pass)
        (goto-char start)
        (while (re-search-forward "https?://[^[:space:]<>\"'`]+" end t)
          (let* ((begin (match-beginning 0))
                 (target (gptel-ui-links--trim-bare
                          (match-string-no-properties 0))))
            (add-link begin (+ begin (length target)) target)))
        (next-pass)
        (goto-char start)
        (while (re-search-forward
                "\\(?:^\\|[[:space:](]\\)\\(\\(?:/\\|~/\\|[A-Za-z]:[/\\\\]\\)[^[:space:]<>\"'`]+\\)" end t)
          (let* ((begin (match-beginning 1))
                 (target (gptel-ui-links--trim-bare
                          (match-string-no-properties 1))))
            (add-link begin (+ begin (length target)) target nil t)))
        ;; Reviewers commonly give a bare relative location like Makefile:2.
        (next-pass)
        (goto-char start)
        (while (re-search-forward
                (rx (or bol space "(")
                    (group (any alpha "_.") (* (any alnum "_./+-"))
                           ":" (+ digit) (? ":" (+ digit)) word-end)) end t)
          (when (gptel-ui-links--report-at (match-beginning 1))
            (add-link (match-beginning 1) (match-end 1)
                      (match-string-no-properties 1) nil t))))
      (sort overlays (lambda (a b) (< (overlay-start a) (overlay-start b)))))))

(provide 'gptel-ui-links)
;;; gptel-ui-links.el ends here
