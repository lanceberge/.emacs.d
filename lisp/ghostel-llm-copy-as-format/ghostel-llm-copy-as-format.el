;;; ghostel-llm-copy-as-format.el --- Copy and yank tables from LLM terminals -*- lexical-binding: t -*-

(require 'cl-lib)
(require 'ghostel-llm)
(require 'org-table)
(require 'seq)
(require 'subr-x)

;;;###autoload
(defun +ghostel-llm-copy-as-format-markdown ()
  "Copy the Ghostel LLM selection, converting tables to Markdown."
  (interactive)
  (+ghostel-llm-copy-as-format--dispatch
   #'+ghostel-llm-copy-as-format-markdown--codex
   #'+ghostel-llm-copy-as-format-markdown--claude))

;;;###autoload
(defun +ghostel-llm-copy-as-format-org ()
  "Copy the Ghostel LLM selection, converting tables to Org."
  (interactive)
  (+ghostel-llm-copy-as-format--dispatch
   #'+ghostel-llm-copy-as-format-org--codex
   #'+ghostel-llm-copy-as-format-org--claude))

;;;###autoload
(defun +ghostel-llm-copy-as-format-markdown--codex ()
  "Copy the Codex selection, converting tables to Markdown."
  (interactive)
  (+ghostel-llm-copy-as-format--copy 'codex 'markdown))

;;;###autoload
(defun +ghostel-llm-copy-as-format-org--codex ()
  "Copy the Codex selection, converting tables to Org."
  (interactive)
  (+ghostel-llm-copy-as-format--copy 'codex 'org))

;;;###autoload
(defun +ghostel-llm-copy-as-format-markdown--claude ()
  "Copy the Claude Code selection, converting tables to Markdown."
  (interactive)
  (+ghostel-llm-copy-as-format--copy 'claude 'markdown))

;;;###autoload
(defun +ghostel-llm-copy-as-format-org--claude ()
  "Copy the Claude Code selection, converting tables to Org."
  (interactive)
  (+ghostel-llm-copy-as-format--copy 'claude 'org))

;;;###autoload
(defun +ghostel-llm-copy-as-format--dispatch (codex claude)
  "Call CODEX or CLAUDE according to the current Ghostel command."
  (pcase (+ghostel-llm-copy-as-format--provider)
    ('codex (funcall codex))
    ('claude (funcall claude))
    (_ (user-error "Unknown Ghostel LLM command: %s" +ghostel-llm-command))))

(defun +ghostel-llm-copy-as-format--provider ()
  "Return the current Ghostel LLM provider, or nil for other commands."
  (let ((program (file-name-nondirectory
                  (or (car (split-string-shell-command +ghostel-llm-command)) ""))))
    (cond ((string-prefix-p "codex" program) 'codex)
          ((string-prefix-p "claude" program) 'claude))))

(defun +ghostel-llm-copy-as-format--setup ()
  "Track copy origins while the Ghostel LLM mode is active."
  (cond ((and +ghostel-llm-mode
              (eq filter-buffer-substring-function #'ghostel--filter-buffer-substring))
         (setq-local filter-buffer-substring-function #'+ghostel-llm-copy-as-format--filter))
        ((and (not +ghostel-llm-mode)
              (eq filter-buffer-substring-function #'+ghostel-llm-copy-as-format--filter))
         (setq-local filter-buffer-substring-function #'ghostel--filter-buffer-substring))))

(defun +ghostel-llm-copy-as-format--filter (beg end delete)
  "Record the origin of text Ghostel copies from BEG to END with DELETE."
  (let ((column (save-excursion (goto-char (min beg end)) (current-column)))
        (text (ghostel--filter-buffer-substring beg end delete)))
    (when-let* ((provider (+ghostel-llm-copy-as-format--provider)))
      (put-text-property 0 (length text) '+ghostel-llm-origin (cons provider column) text))
    text))

(add-hook '+ghostel-llm-mode-hook #'+ghostel-llm-copy-as-format--setup)
;; Keep the origin in the kill ring, out of pasted text.
(unless (eq yank-excluded-properties t)
  (add-to-list 'yank-excluded-properties '+ghostel-llm-origin))

;;;###autoload
(defun +ghostel-llm-copy-as-format--copy (provider format)
  "Copy the active region, converting PROVIDER tables to FORMAT."
  (unless (use-region-p)
    (user-error "Select a table first"))
  (let* ((beg (region-beginning))
         (indent (save-excursion (goto-char beg) (current-column)))
         ;; Ghostel’s default copy filter also strips trailing spaces from prose.
         (text (substring-no-properties
                (ghostel--filter-soft-wraps (buffer-substring beg (region-end))))))
    (kill-new (or (+ghostel-llm-copy-as-format--convert text provider indent format)
                  (user-error "Select a table including its header divider")))))

(defun +ghostel-llm-copy-as-format--convert (text provider indent format)
  "Convert PROVIDER tables in TEXT starting at column INDENT to FORMAT.
Return nil when no tables were found."
  (let ((lines (split-string text "\n")) output found)
    (while lines
      ;; Restore screen columns and remove response bullets only for parsing.
      (let* ((first (concat (make-string indent ?\s) (car lines)))
             (header (replace-regexp-in-string "^\\([ \t]*\\)[•●⏺] " "\\1  " first))
             (table (+ghostel-llm-copy-as-format--table-at
                     (cons header (cdr lines)) provider format)))
        (setq indent 0)
        (if table
            (progn
              (push (car table) output)
              (setq lines (nthcdr (cdr table) lines)
                    found t))
          (push (pop lines) output))))
    (when found (string-join (nreverse output) "\n"))))

(defun +ghostel-llm-copy-as-format--table-at (lines provider format)
  "Return (TEXT . LINE-COUNT) for a PROVIDER table starting at LINES in FORMAT."
  (let ((first (car lines))
        (divider (or (cadr lines) ""))
        table rows pipes)
    (cond
     ((and (eq provider 'codex)
           (not (string-blank-p first))
           (string-match-p (rx bos (* blank) (+ "━") (* (+ blank) (+ "━")) (* blank) eos)
                           divider))
      ;; Codex pads cells one space inside the rule.  Prose can start
      ;; flush with the rule immediately after the last row.
      (let* ((margin (substring divider 0 (string-search "━" divider)))
             (padded (concat margin " "))
             (prefix (if (string-prefix-p padded first) padded margin))
             (separator (string-replace "━" "─" divider))
             (body (seq-take-while
                    (lambda (line)
                      (or (equal line separator)
                          (and (string-prefix-p prefix line)
                               (not (string-blank-p line)))))
                    (cddr lines))))
        (setq table (cons first (cons divider body))
              rows (+ghostel-llm-copy-as-format--codex-grid table divider))))
     ((string-match-p (rx bos (* blank) (any "┌╭│")) first)
      (setq table (seq-take-while
                   (lambda (line) (string-match-p (rx bos (* blank) (any "┌╭│├└╰")) line))
                   lines))
      (when (seq-some (lambda (line) (string-search "├" line)) table)
        (setq rows (+ghostel-llm-copy-as-format--box-grid table))))
     ((and (string-search "|" first)
           (string-search "|" divider)
           (string-match-p (rx bos (+ (any blank ":|-")) eos) divider))
      (setq table (seq-take-while (lambda (line) (string-search "|" line)) lines)
            rows (+ghostel-llm-copy-as-format--pipe-table table)
            pipes t)))
    (when rows
      (cons (if (and pipes (eq format 'markdown))
                ;; Preserve Markdown escapes and alignment markers.
                (mapconcat #'string-trim table "\n")
              (+ghostel-llm-copy-as-format--render rows format))
            (length table)))))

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
