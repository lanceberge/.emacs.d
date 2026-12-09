;;; ghostel-llm-copy-as-format.el --- Copy tables from LLM terminals -*- lexical-binding: t -*-

(require 'cl-lib)
(require 'ghostel-llm)
(require 'org-table)
(require 'seq)
(require 'subr-x)

;;;###autoload
(defun +ghostel-llm-copy-as-format-markdown ()
  "Copy the selected Ghostel LLM table as Markdown."
  (interactive)
  (+ghostel-llm-copy-as-format--dispatch
   #'+ghostel-llm-copy-as-format-markdown--codex
   #'+ghostel-llm-copy-as-format-markdown--claude))

;;;###autoload
(defun +ghostel-llm-copy-as-format-org ()
  "Copy the selected Ghostel LLM table as an Org table."
  (interactive)
  (+ghostel-llm-copy-as-format--dispatch
   #'+ghostel-llm-copy-as-format-org--codex
   #'+ghostel-llm-copy-as-format-org--claude))

;;;###autoload
(defun +ghostel-llm-copy-as-format-markdown--codex ()
  "Copy the selected Codex table as Markdown."
  (interactive)
  (+ghostel-llm-copy-as-format--copy 'codex 'markdown))

;;;###autoload
(defun +ghostel-llm-copy-as-format-org--codex ()
  "Copy the selected Codex table as an Org table."
  (interactive)
  (+ghostel-llm-copy-as-format--copy 'codex 'org))

;;;###autoload
(defun +ghostel-llm-copy-as-format-markdown--claude ()
  "Copy the selected Claude Code table as Markdown."
  (interactive)
  (+ghostel-llm-copy-as-format--copy 'claude 'markdown))

;;;###autoload
(defun +ghostel-llm-copy-as-format-org--claude ()
  "Copy the selected Claude Code table as an Org table."
  (interactive)
  (+ghostel-llm-copy-as-format--copy 'claude 'org))

;;;###autoload
(defun +ghostel-llm-copy-as-format--dispatch (codex claude)
  "Call CODEX or CLAUDE according to the current Ghostel command."
  (let ((program (file-name-nondirectory
                  (or (car (split-string-shell-command +ghostel-llm-command)) ""))))
    (cond ((string-prefix-p "codex" program) (funcall codex))
          ((string-prefix-p "claude" program) (funcall claude))
          (t (user-error "Unknown Ghostel LLM command: %s" +ghostel-llm-command)))))

;;;###autoload
(defun +ghostel-llm-copy-as-format--copy (provider format)
  "Copy the active region from PROVIDER in table FORMAT."
  (unless (use-region-p)
    (user-error "Select a table first"))
  (let* ((beg (region-beginning))
         ;; A selection starting at the first letter still has screen columns.
         (indent (save-excursion (goto-char beg) (current-column)))
         (text (concat (make-string indent ?\s)
                       (substring-no-properties (filter-buffer-substring beg (region-end)))))
         (lines (split-string (string-trim text "\\(?:[ \t]*\n\\)+" "[ \t\n\r]+") "\n"))
         (first (car lines)))
    ;; The first line of a response can share a column with the TUI bullet.
    (setcar lines (replace-regexp-in-string "^\\([ \t]*\\)[•●⏺] " "\\1  " first))
    (let* ((header-rule (rx bos (* blank) (+ "━") (* (+ blank) (+ "━")) (* blank) eos))
           (rule (and (eq provider 'codex)
                      (seq-find (lambda (s) (string-match-p header-rule s)) lines)))
           (boxed (string-match-p (rx bos (* blank) (any "┌╭│")) (car lines)))
           (rows (cond (rule (+ghostel-llm-copy-as-format--codex-grid lines rule))
                       (boxed (+ghostel-llm-copy-as-format--box-grid lines))
                       (t (+ghostel-llm-copy-as-format--pipe-table lines)))))
      (kill-new
       (if (and (eq format 'markdown) (not (or rule boxed)))
           ;; Preserve the source's Markdown escapes and alignment markers.
           (mapconcat #'string-trim lines "\n")
         (+ghostel-llm-copy-as-format--render rows format))))))

;;;###autoload
(defun +ghostel-llm-copy-as-format--render (rows format)
  "Render ROWS with a header divider and literal cell pipes for FORMAT."
  (let* ((orgp (eq format 'org))
         (pipe (if orgp "\\vert{}" "\\|"))
         (lines (mapcar (lambda (row)
                          (concat "| " (mapconcat (lambda (cell) (string-replace "|" pipe cell))
                                                  row " | ") " |"))
                        rows))
         (divider (if orgp "|-"
                    (concat "| " (string-join (make-list (length (car rows)) "---") " | ") " |")))
         (text (string-join (cons (car lines) (cons divider (cdr lines))) "\n")))
    (if orgp
        (with-temp-buffer
          (insert text)
          (goto-char (point-min))
          (org-table-align)
          (string-trim-right (buffer-substring-no-properties (point-min) (point-max))))
      text)))

;;;###autoload
(defun +ghostel-llm-copy-as-format--codex-grid (lines rule)
  "Read fixed-width LINES using the display columns marked by the header RULE."
  (let ((start 0) spans)
    (while (string-match "━+" rule start)
      (push (cons (match-beginning 0) (match-end 0)) spans)
      (setq start (match-end 0)))
    (setq spans (nreverse spans))
    (let ((rules (list rule (string-replace "━" "─" rule))))
      (+ghostel-llm-copy-as-format--grid-rows
       (mapcar (lambda (line)
                 (if (member line rules)
                     'hline
                   (let ((cells (mapcar (lambda (span)
                                          (string-trim (truncate-string-to-width
                                                        line (cdr span) (car span))))
                                        spans)))
                     ;; Reject text outside the grid instead of silently clipping it.
                     (unless (equal (string-replace " " "" line)
                                    (string-replace " " "" (string-join cells)))
                       (user-error "Selection extends outside the Codex table columns"))
                     cells)))
               lines)))))

;;;###autoload
(defun +ghostel-llm-copy-as-format--box-grid (lines)
  "Read the rows between the Unicode box borders in LINES."
  (let (parts)
    (dolist (line lines)
      (let ((s (string-trim line)))
        (cond ((string-match-p (rx bos (any "┌╭└╰") (+ (any "─┬┴")) (any "┐╮┘╯") eos) s))
              ((string-match-p (rx bos "├" (+ (any "─┼")) "┤" eos) s)
               (push 'hline parts))
              ((and (string-prefix-p "│" s) (string-suffix-p "│" s) (> (length s) 1))
               (push (mapcar #'string-trim (split-string (substring s 1 -1) "│")) parts))
              (t (user-error "Select a single box-drawn table")))))
    (setq parts (nreverse parts))
    ;; Older box layouts have a header rule but no rules between body rows.
    (+ghostel-llm-copy-as-format--grid-rows
     parts (not (memq 'hline (cdr (memq 'hline parts)))))))

;;;###autoload
(defun +ghostel-llm-copy-as-format--grid-rows (parts &optional body-line-per-row)
  "Join physical cell lines in PARTS, using hline to mark logical rows.
With BODY-LINE-PER-ROW, each physical line after the header is one row."
  (let ((width (and (consp (car parts)) (length (car parts)))) rows pending in-body)
    (unless (and width (memq 'hline parts))
      (user-error "Select the table header, divider, and rows"))
    (dolist (part (append parts '(hline)))
      (cond ((eq part 'hline)
             (when pending
               (push (apply #'cl-mapcar
                            (lambda (&rest fragments)
                              (string-join (delete "" fragments) " "))
                            (nreverse pending))
                     rows)
               (setq pending nil))
             (setq in-body t))
            ((/= width (length part))
             (user-error "Table rows have different column counts"))
            ((and in-body body-line-per-row) (push part rows))
            (t (push part pending))))
    (nreverse rows)))

;;;###autoload
(defun +ghostel-llm-copy-as-format--pipe-table (lines)
  "Read a Markdown pipe table, including escaped pipes and empty cells."
  (let* ((divider (cadr lines))
         (cells (mapcar #'+ghostel-llm-copy-as-format--pipe-row lines))
         (width (length (car cells))))
    (unless (and divider (string-search "|" divider)
                 (seq-every-p (lambda (s) (string-match-p (rx bos (? ":") (+ "-") (? ":") eos) s))
                              (cadr cells))
                 (seq-every-p (lambda (row) (= (length row) width)) cells))
      (user-error "Select one table, including its header divider"))
    (cons (car cells) (cddr cells))))

;;;###autoload
(defun +ghostel-llm-copy-as-format--pipe-row (line)
  "Split a Markdown LINE at unescaped pipes, retaining empty cells."
  (let* ((s (string-remove-prefix "|" (string-trim line)))
         (start 0) cells)
    (while (string-match (rx (group (* (or (seq "\\" nonl) (not (any "\\|"))))) "|") s start)
      (setq start (match-end 0))
      (push (match-string 1 s) cells))
    (when (or (< start (length s)) (null cells))
      (push (substring s start) cells))
    (mapcar (lambda (cell) (string-replace "\\|" "|" (string-trim cell)))
            (nreverse cells))))

(provide 'ghostel-llm-copy-as-format)
;;; ghostel-llm-copy-as-format.el ends here
