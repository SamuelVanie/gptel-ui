;;; gptel-ui-tables-test.el --- Chat table tests -*- lexical-binding: t; -*-

(require 'ert)
(require 'gptel-ui-tables)

(defun gptel-ui-tables-test--display ()
  "Collect the text displayed by table replacements in the current buffer."
  (let ((pos (point-min)) parts)
    (while (< pos (point-max))
      (let ((next (next-single-char-property-change pos 'display nil (point-max))))
        (push (or (get-char-property pos 'display)
                  (buffer-substring-no-properties pos next))
              parts)
        (setq pos next)))
    (apply #'concat (nreverse parts))))

(defun gptel-ui-tables-test--check-scroll-stops (labels)
  "Check that each of LABELS has a distinct display position in source order."
  (let ((pos (point-min)))
    (dolist (label labels)
      (while (and (< pos (point-max))
                  (not (string-search label (or (get-char-property pos 'display) ""))))
        (setq pos (next-single-char-property-change pos 'display nil (point-max))))
      (ert-info ((format "Looking for a scroll stop for %s" label))
        (should (< pos (point-max))))
      (setq pos (next-single-char-property-change pos 'display nil (point-max))))))

(ert-deftest gptel-ui-tables-preserve-source-and-properties ()
  (with-temp-buffer
    (insert "| Name | Result |\n| --- | --- |\n| One | Done |\n")
    (put-text-property (point-min) (point-max) 'gptel 'response)
    (set-buffer-modified-p nil)
    (let* ((before (buffer-string))
           (undo buffer-undo-list)
           (gptel-ui-table-width 80)
           (overlays (gptel-ui-tables-render (point-min) (point-max))))
      (should (= 1 (cl-count-if (lambda (ov) (overlay-get ov 'gptel-ui-table))
                                overlays)))
      (should (equal-including-properties (buffer-string) before))
      (should (eq undo buffer-undo-list))
      (should-not (buffer-modified-p))
      (let ((display (gptel-ui-tables-test--display)))
        (should (string-match-p "╭" display))
        (should (string-match-p "Done" display))
        (let ((widths (mapcar #'string-width (split-string display "\n" t))))
          (should (apply #'= widths)))))))

(ert-deftest gptel-ui-tables-narrow-records-never-clip ()
  (with-temp-buffer
    (insert "| Component | Result |\n| --- | --- |\n| gptel-ui-tables.el | A long explanation with wide 漢字 glyphs and a/path/without/breaks/to/verify |\n")
    (let ((gptel-ui-table-width 28))
      (gptel-ui-tables-render (point-min) (point-max))
      (let ((display (gptel-ui-tables-test--display)))
        (should (string-prefix-p "─ 01" display))
        (should (string-match-p "Component" display))
        (dolist (line (split-string display "\n" t))
          (should (<= (string-width line) 28)))))))

(ert-deftest gptel-ui-tables-can-scroll-within-a-single-tall-record ()
  (with-temp-buffer
    (let* ((gptel-ui-table-width 12)
           (words (cl-loop for i below 40 collect (format "part%04d" i))))
      (insert "| Body |\n| --- |\n| " (string-join words " ") " |\nAfter\n")
      (gptel-ui-tables-render (point-min) (point-max))
      ;; Every wrapped value line needs its own buffer position so the window
      ;; can start there, including in the middle of this one source row.
      (gptel-ui-tables-test--check-scroll-stops words)
      (let ((display (gptel-ui-tables-test--display)))
        (should (string-search (mapconcat (lambda (word) (concat "    " word))
                                          words "\n")
                               display))
        (should (string-suffix-p "part0039\nAfter\n" display))))))

(ert-deftest gptel-ui-tables-wrap-keeps-link-properties-and-combining-marks ()
  (let* ((value (propertize (concat (make-string 4096 ?x) "e\u0301漢")
                            'gptel-ui-link "example.el"))
         (lines (gptel-ui-tables--wrap value 17)))
    (should (equal-including-properties (apply #'concat lines) value))
    (dolist (line lines)
      (should (<= (string-width line) 17))
      (should-not (string-prefix-p "\u0301" line))))
  (should (equal (gptel-ui-tables--wrap "ae\u0301b" 2) '("ae\u0301" "b")))
  (should (equal (gptel-ui-tables--wrap "漢" 1) '("漢")))
  (should (equal (gptel-ui-tables--wrap "" 4) '(""))))

(ert-deftest gptel-ui-tables-scroll-through-short-ragged-rows ()
  (with-temp-buffer
    (let ((gptel-ui-table-width 16)
          (headers (cl-loop for i below 12 collect (format "H%02d" i)))
          (values (cl-loop for i below 30 collect (format "v%02d" i))))
      (insert "|" (string-join headers "|") "|\n|"
              (mapconcat (lambda (_) "---") headers "|") "|\n")
      (dolist (value values) (insert "|" value "|\n"))
      (gptel-ui-tables-render (point-min) (point-max))
      (gptel-ui-tables-test--check-scroll-stops values)
      (let ((display (gptel-ui-tables-test--display)))
        (dolist (header headers) (should (string-search header display)))
        (dolist (line (split-string display "\n"))
          (should (<= (string-width line) gptel-ui-table-width)))))))

(ert-deftest gptel-ui-tables-width-limit-fits-the-displaying-window ()
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (let* ((window (selected-window))
             (width (/ (window-body-width window t)
                       (max 1 (window-font-width window 'gptel-ui-table))))
             (gptel-ui-table-width (* 4 width)))
        (insert "| Body |\n| --- |\n| " (make-string (* 2 width) ?x) " |\n")
        (gptel-ui-tables-render (point-min) (point-max))
        (let ((display (gptel-ui-tables-test--display)))
          (should (= (* 2 width) (cl-count ?x display)))
          (dolist (line (split-string display "\n"))
            (should (<= (string-width line) width))))))))

(ert-deftest gptel-ui-tables-handle-org-rules-and-unbalanced-rows ()
  (with-temp-buffer
    (insert "| Name | Result |\n|------+--------|\n| 漢字 | yes | extra |\n| Short |\n|------+--------|\n")
    (let ((gptel-ui-table-width 80))
      (gptel-ui-tables-render (point-min) (point-max))
      (let ((display (gptel-ui-tables-test--display)))
        (should (string-match-p "extra" display))
        (should (apply #'= (mapcar #'string-width (split-string display "\n" t))))))))

(ert-deftest gptel-ui-tables-parse-escaped-and-code-pipes ()
  (should (equal (gptel-ui-tables--cells "| a\\|b | `a|b` | ``x`|y`` |")
                 '("a|b" "`a|b`" "``x`|y``")))
  (should (equal (gptel-ui-tables--cells " | first | second |  ")
                 '("first" "second")))
  (should (equal (gptel-ui-tables--cells "| first | second")
                 '("first" "second"))))

(ert-deftest gptel-ui-tables-ignore-nontables-and-skipped-ranges ()
  (with-temp-buffer
    (insert "| A shell pipeline | a value |\n| Another line | not a table |\n\n| A | B |\n| --- | --- |\n| 1 | 2 |\n")
    (should (= 1 (cl-count-if (lambda (ov) (overlay-get ov 'gptel-ui-table))
                              (gptel-ui-tables-render (point-min) (point-max)))))
    (should-not (gptel-ui-tables-render (point-min) (point-max)
                                                (lambda (_beg _end) t)))))

(ert-deftest gptel-ui-tables-streaming-and-terminal-newline ()
  (with-temp-buffer
    (insert "| A | B |\n| --- | --- |\n| 1 | par")
    (let ((gptel-ui-table-width 80))
      (gptel-ui-tables-render (point-min) (point-max))
      (let ((display (gptel-ui-tables-test--display)))
        (should (string-match-p "par" display))
        (should-not (string-suffix-p "\n" display))))))

(ert-deftest gptel-ui-tables-display-links-remain-clickable ()
  (require 'gptel-ui-links)
  (with-temp-buffer
    (insert "| File | Description |\n| --- | --- |\n| [Source](gptel-runner.el:12) | Read it |\n")
    (let ((gptel-ui-table-width 80))
      (gptel-ui-tables-render (point-min) (point-max))
      (let* ((display (gptel-ui-tables-test--display))
             (position (string-match "Source" display)))
        (should position)
        (should (equal (get-text-property position 'gptel-ui-link display)
                       "gptel-runner.el:12"))
        (should (get-text-property position 'keymap display))))))

(provide 'gptel-ui-tables-test)
;;; gptel-ui-tables-test.el ends here
