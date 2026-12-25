;;; rich-yank.el --- Paste media and formatted text in Org and Markdown -*- lexical-binding: t; -*-
;; Version: 0.1
;; Package-Requires: ((emacs "29.1") (org-rich-yank "0.3.2"))

;;; Commentary:
;; Transform Ghostel tables on ordinary yanks.
;; Dispatch clipboard media through yank-media and format text for the
;; destination buffer using org-rich-yank's source metadata.

;;; Code:

(require 'cl-lib)
(require 'delsel)
(require 'mailcap)
(require 'org-rich-yank)
(require 'seq)
(require 'subr-x)
(require 'url-util)
(require 'yank-media)
(require 'markdown-ts-mode)

(defgroup +rich-yank nil
  "Paste media and formatted text in Org and Markdown."
  :group 'convenience)

(defcustom +rich-yank-markdown-image-directory "images"
  "Directory for pasted images, relative to the Markdown file."
  :type 'directory
  :group '+rich-yank)

(declare-function +ghostel-llm-copy-as-format--convert "ghostel-llm-copy-as-format")

;;;###autoload
(defun +org-yank (&optional arg)
  "Yank with ARG, replacing any active region.
Convert Ghostel LLM tables to Org."
  (interactive "*P")
  (atomic-change-group
    (when (use-region-p)
      (delete-selection-helper 'yank))
    (+rich-yank--tables 'org arg)))

;;;###autoload
(defun +markdown-yank (&optional arg)
  "Yank like `yank' with ARG, converting Ghostel LLM tables to Markdown."
  (interactive "*P")
  (+rich-yank--tables 'markdown arg))

;;;###autoload
(defun +rich-yank-org (&optional choose-media)
  "Paste supported clipboard media or format text with `org-rich-yank'.
With a prefix argument CHOOSE-MEDIA, prompt for the media type if available."
  (interactive "P")
  (unless (+rich-yank--media-if-available choose-media)
    (org-rich-yank)))

;;;###autoload
(defun +rich-yank-markdown (&optional choose-media)
  "Paste clipboard media, fenced code, or a Markdown block quote.
With a prefix argument CHOOSE-MEDIA, prompt for the media type if available."
  (interactive "P")
  (unless (+rich-yank--media-if-available choose-media)
    (let* ((contents (org-rich-yank--trim-nl (+rich-yank--current-kill)))
           (tracked (eq (car kill-ring-yank-pointer) (car kill-ring)))
           (language (and tracked org-rich-yank--lang))
           (source (and tracked org-rich-yank--buffer)))
      (unless (bolp) (insert "\n"))
      (if language
          (let ((fence (+rich-yank--code-fence contents)))
            (insert fence (string-remove-suffix "-ts" language) "\n"
                    contents "\n" fence "\n"))
        (insert (replace-regexp-in-string "^" "> " contents) "\n"))
      (when-let* (((buffer-live-p source))
                  (file (buffer-local-value 'buffer-file-name source)))
        (insert "\n[Source](<"
                (url-hexify-string (file-relative-name file) url-path-allowed-chars)
                ">)\n")))))

;;;###autoload
(defalias '+org-rich-yank #'+rich-yank-org)

;;;###autoload
(defalias '+markdown-ts-yank #'+rich-yank-markdown)

;;;###autoload
(defun +rich-yank-setup-markdown-media ()
  "Register the Markdown clipboard image handler in the current buffer."
  (yank-media-handler "image/.*" #'+rich-yank--markdown-image))

(defun +rich-yank--tables (format arg)
  "Yank with ARG, formatting recognized Ghostel tables for FORMAT."
  (let* ((transform
          (lambda (text)
            (if-let* ((origin (get-text-property 0 '+ghostel-llm-origin text)))
                ;; Partial or malformed tables should still paste normally.
                (or (ignore-error user-error
                      ;; Org aligns cells before yank removes Ghostel's
                      ;; read-only properties, so format a plain copy.
                      (+ghostel-llm-copy-as-format--convert
                       (substring-no-properties text) (car origin) (cdr origin) format))
                    text)
              text)))
         (yank-transform-functions (cons transform yank-transform-functions)))
    (yank arg)))

;;;###autoload
(defun +rich-yank--media-if-available (&optional choose-media)
  "Yank supported clipboard media and return non-nil if available.
With CHOOSE-MEDIA non-nil, let the user choose the media type."
  (when (seq-some (lambda (handler)
                    (yank-media--find-matching-media (car handler)))
                  yank-media--registered-handlers)
    (let* ((autoselect yank-media-autoselect-function)
           (yank-media-autoselect-function
            (lambda (types)
              (or (funcall autoselect types) (list (car types))))))
      (yank-media choose-media))
    t))

;;;###autoload
(defun +rich-yank--current-kill ()
  "Read the latest yank and clear source metadata for external clipboard text."
  (let* ((paste-function interprogram-paste-function)
         (external nil)
         (interprogram-paste-function
          (when paste-function
            (lambda ()
              (when-let* ((text (funcall paste-function)))
                (setq external t)
                text))))
         (contents (current-kill 0)))
    ;; Importing clipboard text calls `kill-new' from the destination buffer.
    (when external
      (setq org-rich-yank--buffer nil
            org-rich-yank--lang nil))
    contents))

;;;###autoload
(defun +rich-yank--code-fence (contents)
  "Return a backtick fence long enough to enclose CONTENTS."
  (cl-loop with length = 3
           for start = 0 then (match-end 0)
           while (string-match "`\\{3,\\}" contents start)
           do (setq length (max length (1+ (- (match-end 0) (match-beginning 0)))))
           finally return (make-string length ?`)))

;;;###autoload
(defun +rich-yank--markdown-image (mime-type data)
  "Save clipboard image DATA of MIME-TYPE and insert a relative image link."
  (let* ((name (format "clipboard-%s.%s"
                       (format-time-string "%Y%m%dT%H%M%S.%6N")
                       (mailcap-mime-type-to-extension mime-type)))
         (link (file-name-concat +rich-yank-markdown-image-directory name))
         (file (expand-file-name link (and buffer-file-name
                                           (file-name-directory buffer-file-name))))
         (coding-system-for-write 'no-conversion))
    (atomic-change-group
      (insert (format "![](%s)" (url-hexify-string link (cons ?/ url-unreserved-chars))))
      (make-directory (file-name-directory file) t)
      (write-region data nil file nil 'silent nil 'excl))))

(provide 'rich-yank)
;;; rich-yank.el ends here
