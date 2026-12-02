;;; markdown-extras.el --- Markdown heading and list editing -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'markdown-ts-mode)
(require 'seq)

(declare-function +insert-mode "modal")

(defvar +markdown-ts--heading-query
  (treesit-query-compile
   'markdown '([(atx_h1_marker) (atx_h2_marker) (atx_h3_marker)
                (atx_h4_marker) (atx_h5_marker) (atx_h6_marker) (setext_heading)] @heading))
  "Document heading candidates, including ATX markers at an unterminated EOF.")

;;;###autoload
(defun +markdown-ts-insert-heading-below ()
  "Insert a sibling heading after the containing section, ready to edit."
  (interactive)
  (+markdown-ts--insert-heading nil))

;;;###autoload
(defun +markdown-ts-insert-heading-above ()
  "Insert a sibling heading before the containing section, ready to edit."
  (interactive)
  (+markdown-ts--insert-heading t))

;;;###autoload
(defun +markdown-ts-move-subtree-up ()
  "Move the section or list item up, keeping ordered siblings numbered."
  (interactive)
  (+markdown-ts--move-subtree t))

;;;###autoload
(defun +markdown-ts-move-subtree-down ()
  "Move the section or list item down, keeping ordered siblings numbered."
  (interactive)
  (+markdown-ts--move-subtree nil))

;;;###autoload
(defun +markdown-ts-insert-list-item ()
  (interactive)
  (markdown-ts-insert-list-item)
  (markdown-ts-renumber-list))

(defun +markdown-ts-setup-images ()
  "Enable clipboard image pastes and configured previews in Markdown."
  (yank-media-handler "image/.*" #'+markdown-ts--yank-image)
  (when markdown-ts-inline-images
    (treesit-font-lock-recompute-features '(image-preview))))

(defun +markdown-ts--yank-image (mime-type data)
  "Save clipboard image DATA of MIME-TYPE and insert a relative image link."
  (let* ((link (format "images/clipboard-%s.%s"
                       (format-time-string "%Y%m%dT%H%M%S.%6N")
                       (mailcap-mime-type-to-extension mime-type)))
         (file (expand-file-name link (and buffer-file-name
                                           (file-name-directory buffer-file-name))))
         (coding-system-for-write 'no-conversion))
    (atomic-change-group
      (insert (format "![](%s)" link))
      (make-directory (file-name-directory file) t)
      (write-region data nil file nil 'silent nil 'excl))))

(defun +markdown-ts--move-subtree (up)
  (let ((item (markdown-ts--list-item-at-point)))
    (if (not (markdown-ts--list-ordered-item-p item))
        (if up (markdown-ts-move-subtree-up) (markdown-ts-move-subtree-down))
      (let ((neighbor (if up (treesit-node-prev-sibling item t)
                        (treesit-node-next-sibling item t))))
        (when (equal (treesit-node-type neighbor) "list_item")
          (+markdown-ts--swap-items (if up neighbor item) (if up item neighbor) up))))))

(defun +markdown-ts--swap-items (first second up)
  "Swap adjacent ordered items FIRST and SECOND, following the item moving UP."
  (let* ((beg1 (markdown-ts--list-node-bol first))
         (end1 (+markdown-ts--item-end first))
         (beg2 (markdown-ts--list-node-bol second))
         (end2 (+markdown-ts--item-end second))
         (moving-start (copy-marker (if up beg2 beg1)))
         (offset (- (min (point) (if up end2 end1)) moving-start))
         ;; Keep the actual digit positions through the swap.  Reparsing before
         ;; renumbering can lose a list that interrupts a paragraph with "1.".
         (numbers
          (cl-loop for node in (treesit-node-children (treesit-node-parent first) t)
                   when (equal (treesit-node-type node) "list_item")
                   collect (save-excursion
                             (goto-char (treesit-node-start (treesit-node-child node 0)))
                             (skip-chars-forward " \t")
                             (cons (point-marker) (- (+markdown-ts--item-end node) (point))))))
         (base (save-excursion (goto-char (caar numbers)) (number-at-point))))
    (atomic-change-group
      (transpose-regions beg1 end1 beg2 end2)
      (goto-char (+ moving-start offset))
      (save-excursion
        (cl-loop for (pos . length) in (sort numbers :key #'car :lessp #'<)
                 for ordinal from base
                 do (+markdown-ts--renumber-item pos length ordinal))))))

(defun +markdown-ts--item-end (item)
  "End of ITEM's last content line, excluding blank lines between siblings."
  (save-excursion
    (goto-char (treesit-node-end item))
    ;; A node can include the quote prefix or indentation of the next line.
    (while (and (> (pos-bol) (treesit-node-start item))
                (string-match-p "\\`[> \t]*\\'"
                                (buffer-substring-no-properties (pos-bol) (point))))
      (goto-char (1- (pos-bol))))
    (pos-eol)))

(defun +markdown-ts--renumber-item (pos length ordinal)
  "Give the item starting at digit POS the number ORDINAL, within LENGTH chars."
  (goto-char pos)
  (let ((new (number-to-string ordinal)))
    (when (and (looking-at "[0-9]+") (not (equal (match-string 0) new)))
      (let ((delta (- (length new) (- (match-end 0) (point))))
            (quotes (cl-count ?> (buffer-substring-no-properties (pos-bol) (point)))))
        (replace-match new t t)
        (unless (zerop delta)
          (+markdown-ts--adjust-continuations (+ pos length delta) quotes delta))))))

(defun +markdown-ts--adjust-continuations (end quotes delta)
  "Adjust continuation indentation by DELTA inside QUOTES block quote markers."
  (let ((limit (copy-marker end))
        (prefix (format "\\(?:[ \t]*>[ \t]?\\)\\{%d\\}" quotes)))
    (while (and (zerop (forward-line 1)) (< (point) limit))
      (when (looking-at prefix)
        (goto-char (match-end 0))
        (when (looking-at "\\([ \t]+\\)\\S-")
          (goto-char (match-end 1))
          (if (> delta 0) (insert (make-string delta ?\s))
            (delete-region (max (match-beginning 1) (+ (point) delta)) (point))))))))

(defun +markdown-ts--insert-heading (above)
  (let* ((headings (+markdown-ts--headings))
         (remaining headings)
         current visible)
    (while (and remaining (<= (caar remaining) (pos-eol)))
      (setq current (pop remaining))
      (unless (outline-invisible-p (car current)) (setq visible current)))
    (let* ((level (or (cdr current) 1))
           (target (cond ((null current) (caar remaining))
                         (above (car current))
                         (t (car (seq-find (lambda (heading)
                                             (<= (cdr heading) (or (cdr visible) level)))
                                           remaining)))))
           (blank (+markdown-ts--blank-between-headings-p
                   (or (car current) (caar remaining)) headings)))
      (goto-char (or target (point-max)))
      (unless (bolp) (insert "\n"))
      (if blank
          (unless (+markdown-ts--previous-line-blank-p) (insert "\n"))
        (while (+markdown-ts--previous-line-blank-p)
          (delete-region (line-beginning-position 0) (point))))
      (insert (make-string level ?#) " ")
      (save-excursion
        (insert "\n")
        (when (and target blank) (insert "\n"))
        (when (and target (null current)) (insert "\n")))
      (when (outline-invisible-p (1- (point)))
        (outline-flag-region (max (point-min) (1- (pos-bol))) (point) nil))
      (+insert-mode 1))))

(defun +markdown-ts--blank-between-headings-p (heading headings)
  "Infer sibling spacing from HEADING, as Org does for its `auto' setting."
  (when heading
    (save-excursion
      (goto-char heading)
      (when (bobp)
        (goto-char (or (car (cadr headings)) (point-max)))
        (skip-chars-backward " \t"))
      (and (bolp) (+markdown-ts--previous-line-blank-p)))))

(defun +markdown-ts--previous-line-blank-p ()
  (and (not (bobp))
       (save-excursion (forward-line -1) (looking-at-p "[ \t]*$"))))

(defun +markdown-ts--headings ()
  "Return document headings as (LINE-START . LEVEL), in source order."
  (cl-loop for node in (treesit-query-capture 'markdown +markdown-ts--heading-query
                                             (point-min) (point-max) t)
           unless (treesit-parent-until node "\\`\\(?:block_quote\\|list_item\\)\\'")
           collect (cons (save-excursion (goto-char (treesit-node-start node)) (pos-bol))
                         (if (equal (treesit-node-type node) "setext_heading")
                             (if (equal (treesit-node-type (treesit-node-child node -1 t))
                                        "setext_h1_underline")
                                 1 2)
                           (length (string-trim (treesit-node-text node t)))))))

(provide 'markdown-extras)
