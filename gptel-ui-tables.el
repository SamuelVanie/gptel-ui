;;; gptel-ui-tables.el --- Readable chat tables -*- lexical-binding: t; -*-

;; Package-Requires: ((emacs "29.1"))

;;; Commentary:

;; Render Markdown and Org pipe tables without rewriting their source.  Wide
;; tables become a stack of labeled records in narrow conversation windows.
;; The caller owns the returned overlays and refreshes them after edits/resizes.

;;; Code:

(require 'gptel-ui-compat)

(require 'cl-lib)
(require 'subr-x)

(declare-function gptel-ui-links-open "gptel-ui-links" (&optional event))
(declare-function gptel-ui-links-render "gptel-ui-links"
                  (start end &optional skip-p org-table-cell))
(declare-function gptel-ui-links-string "gptel-ui-links"
                  (label target))
(declare-function gptel-ui-links--report-at "gptel-ui-links" (pos))
(defvar gptel-ui-links--table-report)

(autoload 'gptel-ui-edit-table "gptel-ui-table-edit" nil t)

(defvar gptel-ui-tables-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "RET") #'gptel-ui-edit-table)
    (define-key map [mouse-1] #'gptel-ui-edit-table)
    map)
  "Keymap for selecting and editing a displayed table.")

(defvar gptel-ui-tables-link-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map gptel-ui-tables-map)
    (define-key map (kbd "C-c C-o") #'gptel-ui-links-open)
    map)
  "Keymap on rendered tables with link actions.")

(defgroup gptel-ui-tables nil
  "Readable tables in gptel conversations."
  :group 'applications)

(defcustom gptel-ui-table-width nil
  "Maximum displayed table width, or nil to fit the conversation window.
This is a display-column limit, measured using the fixed-pitch table font."
  :type '(choice (const :tag "Fit window" nil) (integer :tag "Columns"))
  :group 'gptel-ui-tables)

(defvar-local gptel-ui-tables--window-width nil
  "Last measured width available for tables when this buffer was visible.")

(defface gptel-ui-table
  '((t (:inherit fixed-pitch :height 1.0 :weight normal :slant normal)))
  "Face for table cells and their padding."
  :group 'gptel-ui-tables)

(defface gptel-ui-table-header
  '((t (:inherit (gptel-ui-table font-lock-keyword-face) :weight bold)))
  "Face for table headings and record labels."
  :group 'gptel-ui-tables)

(defface gptel-ui-table-border
  '((t (:inherit (gptel-ui-table shadow))))
  "Face for the quiet rules around tables."
  :group 'gptel-ui-tables)

(defun gptel-ui-tables--cells (line)
  "Split pipe table LINE, respecting escapes and inline code spans."
  (let ((index (if (string-match "\\`[ \t]*|" line) (match-end 0) 0))
        (limit (length line)) (code-run 0) cells chars last-delimiter)
    (while (< index limit)
      (let ((char (aref line index)))
        (cond
         ((and (= char ?\\) (< (1+ index) limit))
          (unless (= (aref line (1+ index)) ?|) (push char chars))
          (push (aref line (1+ index)) chars)
          (setq index (+ index 2) last-delimiter nil))
         ((= char ?`)
          (let ((run 1))
            (while (and (< (+ index run) limit)
                        (= (aref line (+ index run)) ?`))
              (cl-incf run))
            (cond ((zerop code-run) (setq code-run run))
                  ((= run code-run) (setq code-run 0)))
            (dotimes (_ run) (push ?` chars))
            (cl-incf index run)
            (setq last-delimiter nil)))
         ((and (= char ?|) (zerop code-run))
          (push (string-trim (apply #'string (nreverse chars))) cells)
          (setq chars nil last-delimiter t)
          (cl-incf index))
         (t (push char chars) (cl-incf index)
            (unless (memq char '(?\s ?\t)) (setq last-delimiter nil))))))
    (unless (and last-delimiter
                 (string-empty-p (string-trim (apply #'string (reverse chars)))))
      (push (string-trim (apply #'string (nreverse chars))) cells))
    (nreverse cells)))

(defun gptel-ui-tables--separator (line)
  "Return alignment symbols if LINE is a table rule; otherwise nil."
  (let ((cells (gptel-ui-tables--cells
                (replace-regexp-in-string "+" "|" line t t))))
    (when (and cells (cl-every (lambda (cell)
                                (string-match-p "\\`:?-+:?\\'" cell))
                              cells))
      (mapcar (lambda (cell)
                (cond ((and (string-prefix-p ":" cell)
                            (string-suffix-p ":" cell)) 'center)
                      ((string-suffix-p ":" cell) 'right)
                      (t 'left)))
              cells))))

(defun gptel-ui-tables--width ()
  "Return the width available for a table in this buffer."
  (let ((windows (get-buffer-window-list (current-buffer) nil t)))
    (when windows
      (setq gptel-ui-tables--window-width
            (- (cl-loop for window in windows minimize
                        (/ (window-body-width window t)
                           (max 1 (window-font-width window 'gptel-ui-table))))
               4)))
    ;; A chat can keep streaming while its table editor occupies the window.
    ;; Its cached tables still fit when it returns to the same window.
    (max 1 (if gptel-ui-tables--window-width
               (min gptel-ui-tables--window-width
                    (or gptel-ui-table-width gptel-ui-tables--window-width))
             (or gptel-ui-table-width (- (window-body-width) 4))))))

(defun gptel-ui-tables--cell (text)
  "Return display TEXT with unobtrusive inline markup."
  (let ((org-table-cell (derived-mode-p 'org-mode))
        (text (replace-regexp-in-string "<br[ \t]*/?>" " " text t t)))
    (when (fboundp 'gptel-ui-links-render)
      (setq text
            (with-temp-buffer
              (insert text)
              (let ((position (point-min)) pieces)
                (dolist (overlay (gptel-ui-links-render
                                  (point-min) (point-max) nil org-table-cell))
                  (push (buffer-substring-no-properties position (overlay-start overlay)) pieces)
                  (push (or (overlay-get overlay 'display)
                            (gptel-ui-links-string
                             (buffer-substring-no-properties (overlay-start overlay)
                                                             (overlay-end overlay))
                             (overlay-get overlay 'gptel-ui-link))) pieces)
                  (setq position (overlay-end overlay)))
                (push (buffer-substring-no-properties position (point-max)) pieces)
                (apply #'concat (nreverse pieces))))))
    (setq text (replace-regexp-in-string "`\\([^`\n]+\\)`" "\\1" text))
    (setq text (replace-regexp-in-string "\\*\\*\\([^*\n]+\\)\\*\\*" "\\1" text))
    text))

(defun gptel-ui-tables--face (text face)
  "Return TEXT with FACE, preserving any more specific face properties."
  (setq text (copy-sequence text))
  (add-face-text-property 0 (length text) face t text)
  text)

(defun gptel-ui-tables--pad (text width alignment face)
  "Pad TEXT to WIDTH according to ALIGNMENT, applying FACE."
  (let* ((space (max 0 (- width (string-width text))))
         (left (pcase alignment ('right space) ('center (/ space 2)) (_ 0))))
    (gptel-ui-tables--face
     (concat (make-string left ?\s) text (make-string (- space left) ?\s)) face)))

(defun gptel-ui-tables--rule (widths left middle right)
  "Make a table rule for WIDTHS with LEFT, MIDDLE and RIGHT characters."
  (gptel-ui-tables--face
   (concat left (mapconcat (lambda (width) (make-string (+ width 2) ?─))
                          widths middle) right)
   'gptel-ui-table-border))

(defun gptel-ui-tables--row (cells widths alignments face)
  "Render CELLS using WIDTHS, ALIGNMENTS and FACE."
  (let ((border (gptel-ui-tables--face "│" 'gptel-ui-table-border)))
    (concat border
            (mapconcat
             #'identity
             (cl-loop for width in widths for column from 0
                      collect (concat
                               (gptel-ui-tables--face " " face)
                               (gptel-ui-tables--pad
                                (or (nth column cells) "") width
                                (nth column alignments) face)
                               (gptel-ui-tables--face " " face)))
             border)
            border)))

(defun gptel-ui-tables--wrap (text width)
  "Wrap TEXT to display WIDTH, breaking long words without losing content."
  (if (<= (string-width text) width)
      (list text)
    ;; Keep a cursor into the original string.  Measuring and copying the
    ;; entire remaining suffix on each line is quadratic for long cells.
    (let ((start 0) (limit (length text)) lines)
      (while (< start limit)
        (let ((end start) (columns 0))
          ;; Include combining marks after the last column.  Always consume
          ;; at least one character, even in a pane narrower than a glyph.
          (while (and (< end limit)
                      (or (<= (cl-incf columns (char-width (aref text end))) width)
                          (= end start)))
            (cl-incf end))
          (let ((line (substring text start end)))
            (when (and (< end limit)
                       (string-match "[ \t]+[^ \t]*\\'" line)
                       (> (match-beginning 0) (/ width 3)))
              (setq line (substring line 0 (match-beginning 0))))
            (push line lines)
            (setq start (or (string-match "[^ \t\n\r]" text (+ start (length line)))
                            limit)))))
      (nreverse lines))))

(defun gptel-ui-tables--card (headers row count width number)
  "Render ROW as record NUMBER with COUNT labeled fields from HEADERS at WIDTH."
  (let* ((title (format "─ %02d " number))
         (lines (list (gptel-ui-tables--face
                       (concat title (make-string (max 0 (- width (length title))) ?─))
                       'gptel-ui-table-border))))
    (dotimes (column count)
      (let ((label (or (nth column headers) (format "Column %d" (1+ column))))
            (value (or (nth column row) "—")))
        (dolist (line (gptel-ui-tables--wrap label (- width 2)))
          (push (gptel-ui-tables--face (concat "  " line) 'gptel-ui-table-header) lines))
        (dolist (line (gptel-ui-tables--wrap value (- width 4)))
          (push (gptel-ui-tables--face (concat "    " line) 'gptel-ui-table) lines))))
    (nreverse lines)))

(defun gptel-ui-tables--layout (rows alignments width end)
  "Lay out ROWS with ALIGNMENTS within WIDTH, ending at END.
Each row starts with its source position, followed by its formatted cells.
Return groups of display lines, each preceded by its source position."
  (let* ((headers (cdar rows))
         (count (cl-loop for row in rows maximize (length (cdr row))))
         (widths (cl-loop for column below count
                          collect (max 1 (cl-loop for (_ . cells) in rows maximize
                                                  (string-width (or (nth column cells) ""))))))
         (grid (<= (+ 1 (* 3 count) (apply #'+ widths)) width))
         groups)
    (cond
     (grid
      (push (list (caar rows)
                  (gptel-ui-tables--rule widths "╭" "┬" "╮")
                  (gptel-ui-tables--row headers widths nil 'gptel-ui-table-header)
                  (gptel-ui-tables--rule widths "├" "┼" "┤")) groups)
      (dolist (row (cdr rows))
        (push (list (car row)
                    (gptel-ui-tables--row (cdr row) widths alignments 'gptel-ui-table))
              groups))
      (nconc (car groups) (list (gptel-ui-tables--rule widths "╰" "┴" "╯"))))
     ((>= width 12)
      (cl-loop for (pos . cells) in (or (cdr rows) rows) for number from 1 do
               (push (cons (if (= number 1) (caar rows) pos)
                           (gptel-ui-tables--card headers cells count width number))
                     groups))))
    (setq groups (nreverse groups))
    (if (or (null groups)
            (cl-loop for (group next) on groups
                     thereis (> (length (cdr group)) (- (or (car next) end) (car group)))))
        ;; A tiny pane has no room for card indentation, and sparse rows
        ;; can have more label lines than source characters.  In either
        ;; case show the headings once and wrap only the actual cells.
        (cl-loop for row in rows
                 for face = (if (eq row (car rows)) 'gptel-ui-table-header 'gptel-ui-table)
                 for text = (string-join (cdr row) (if (< width 6) "│" " │ "))
                 collect (cons (car row)
                               (gptel-ui-tables--wrap (gptel-ui-tables--face text face) width)))
      groups)))

(defun gptel-ui-tables--overlays (beg end groups)
  "Display GROUPS between BEG and END with one scroll stop per visible line."
  (let ((table (make-overlay beg end)) lines overlays)
    (overlay-put table 'gptel-ui-table t)
    (overlay-put table 'gptel-ui-tables t)
    (overlay-put table 'priority 30)
    ;; Don't inherit Org Modern's inverse video from a source pipe.
    (overlay-put table 'face '(:inherit default :inverse-video nil :underline nil
                               :overline nil :strike-through nil :box nil :extend nil))
    (overlay-put table 'help-echo "Click or RET to select, copy, or edit this table")
    ;; A multi-line display string is atomic to Emacs motion.  Divide each
    ;; source row among its display lines so even the middle of a wrapped
    ;; cell can become window-start.  Keep the newline on the preceding line.
    (cl-loop for (group next) on groups
             for pos = (car group)
             for limit = (or (car next) end) do
             (cl-loop for line in (cdr group) for remaining downfrom (length (cdr group))
                      for stop = (+ pos (/ (- limit pos) remaining))
                      for ov = (make-overlay pos stop)
                      for display = (if (and (= stop end) (not (eq (char-before end) ?\n)))
                                        line
                                      (concat line "\n")) do
                      (overlay-put ov 'gptel-ui-tables t)
                      (overlay-put ov 'priority 30)
                      (overlay-put ov 'display display)
                      (push display lines)
                      (push ov overlays)
                      (setq pos stop)))
    (overlay-put table 'gptel-ui-table-lines (nreverse lines))
    (overlay-put table 'keymap
                 (if (cl-some (lambda (line)
                                (text-property-not-all 0 (length line) 'gptel-ui-link nil line))
                              (overlay-get table 'gptel-ui-table-lines))
                     gptel-ui-tables-link-map
                   gptel-ui-tables-map))
    (cons table (nreverse overlays))))

(defun gptel-ui-tables-render (start end &optional skip-p width)
  "Return overlays rendering pipe tables between START and END.
SKIP-P, when non-nil, receives a table's start and end and excludes it on a
non-nil return.  WIDTH defaults to the available display columns.
At least a header and a separator are required.  The caller
owns these overlays; source text and its text properties remain untouched."
  (save-excursion
    (save-match-data
      (goto-char start)
      (let ((width (or width (gptel-ui-tables--width))) overlays)
        (while (re-search-forward "^[ \t]*|" end t)
          (let ((beg (line-beginning-position)) lines finish)
            (goto-char beg)
            (while (and (< (point) end) (looking-at "[ \t]*|"))
              (push (cons (point) (buffer-substring-no-properties
                                   (point) (min end (line-end-position)))) lines)
              (forward-line 1))
            (setq finish (min end (point)) lines (nreverse lines))
            (let* ((leading-rule (gptel-ui-tables--separator (cdar lines)))
                   (data (if leading-rule (cdr lines) lines))
                   (alignment (and (cdr data)
                                   (gptel-ui-tables--separator (cdadr data))))
                   (gptel-ui-links--table-report
                    (and alignment (fboundp 'gptel-ui-links--report-at)
                         (gptel-ui-links--report-at beg))))
              ;; One table chooser must never mix links from two workspaces.
              (when (and alignment (not (and skip-p (funcall skip-p beg finish)))
                         (or (not gptel-ui-links--table-report)
                             (<= (if (eq (char-before finish) ?\n) (1- finish) finish)
                                 (overlay-end gptel-ui-links--table-report))))
                (let* ((entries (cons (cons beg (cdar data))
                                      (cl-remove-if (lambda (row)
                                                      (gptel-ui-tables--separator (cdr row)))
                                                    (cddr data))))
                       (rows (cl-loop for (pos . line) in entries
                                      collect (cons pos (mapcar #'gptel-ui-tables--cell
                                                                (gptel-ui-tables--cells line)))))
                       (groups (gptel-ui-tables--layout rows alignment width finish)))
                  (push (gptel-ui-tables--overlays beg finish groups) overlays))))))
        (apply #'append (nreverse overlays))))))

(provide 'gptel-ui-tables)
;;; gptel-ui-tables.el ends here
