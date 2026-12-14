;;; project-mark.el --- Navigate project and global mark rings -*- lexical-binding: t -*-

(require 'project)
(require 'seq)

(defvar +project-mark--rings (make-hash-table :test #'equal)
  "Lists of markers keyed by project root, each capped at `global-mark-ring-max'.")

;;;###autoload
(define-minor-mode +project-mark-mode
  "Record marks in a separate ring for each project."
  :global t
  :group 'project
  ;; Activation hooks miss silent pushes, and the global ring omits
  ;; consecutive pushes in the same buffer.
  (if +project-mark-mode
      (advice-add 'push-mark :after #'+project-mark--record)
    (advice-remove 'push-mark #'+project-mark--record)))

;;;###autoload
(defun +project-mark-pop ()
  "Jump back in this project's marks, or global marks outside a project."
  (interactive)
  (+project-mark--move (+project-mark--root) nil))

;;;###autoload
(defun +project-mark-unpop ()
  "Jump forward in this project's marks, or global marks outside a project."
  (interactive)
  (+project-mark--move (+project-mark--root) t))

;;;###autoload
(defun +project-mark-pop-global ()
  "Jump back in the global mark ring."
  (interactive)
  (+project-mark--move nil nil))

;;;###autoload
(defun +project-mark-unpop-global ()
  "Jump forward in the global mark ring."
  (interactive)
  (+project-mark--move nil t))

;;;###autoload
(defun +project-mark--move (root forward)
  "Move through ROOT's ring, or the global ring when ROOT is nil.
When FORWARD is non-nil, traverse the ring in reverse order."
  (let* ((ring (if root (gethash root +project-mark--rings) global-mark-ring))
         (live (seq-filter #'marker-buffer ring))
         (next (+project-mark--jump (if forward (nreverse live) live) root)))
    (when forward (setq next (nreverse next)))
    (if root
        (puthash root next +project-mark--rings)
      (setq global-mark-ring next))))

;;;###autoload
(defun +project-mark--jump (ring root)
  "Jump to the next distinct location in RING and return the rotated list.
Skip buffers that have left ROOT since their mark was recorded."
  (let ((here (point-marker)))
    (while (and ring
                (or (equal here (car ring))
                    (and root (with-current-buffer (marker-buffer (car ring))
                                (not (equal root (+project-mark--root)))))))
      (pop ring))
    (unless ring
      (user-error "No other %s mark" (if root "project" "global")))
    ;; Keep the departure point adjacent so reversing direction returns here.
    (unless (equal here (car (last ring)))
      (setq ring (append (seq-take ring (max 1 (1- global-mark-ring-max)))
                         (list here))))
    ;; Let Emacs handle narrowing and Org visibility on a private ring.
    (let ((global-mark-ring ring))
      (pop-global-mark)
      (seq-take global-mark-ring global-mark-ring-max))))

;;;###autoload
(defun +project-mark--record (&rest _)
  "Save the newly pushed mark independently of Emacs's other rings."
  (when-let* (((not (minibufferp)))
              (root (+project-mark--root)))
    (let ((ring (gethash root +project-mark--rings)))
      (unless (equal (mark-marker) (car ring))
        (puthash root (cons (copy-marker (mark-marker))
                            (seq-take ring (1- global-mark-ring-max)))
                 +project-mark--rings)))))

;;;###autoload
(defun +project-mark--root ()
  "Return the current buffer's project root, if any."
  (when-let* ((project (project-current nil default-directory)))
    (expand-file-name (project-root project))))

(provide 'project-mark)
;;; project-mark.el ends here
