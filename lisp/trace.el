;;; trace.el --- Walk through source locations -*- lexical-binding: t -*-

;; Elpaca puts this file ahead of Emacs's own trace.el on load-path.
(require 'trace "emacs-lisp/trace")
(require 'map)

(defvar +trace--locations nil "Vector of locations in the latest trace.")
(defvar +trace--index 0 "Zero-based index of the current trace location.")
(defvar +trace--source-buffer nil "Buffer of the current trace stop, if active.")
(defconst +trace--buffer-name "*Trace*" "Name of the trace prompt buffer.")
(defvar-local +trace--source-window nil "Window displaying the traced source.")

(defvar-keymap +trace-mode-map
  "n" #'+trace-next
  "p" #'+trace-previous
  "<remap> <quit-window>" #'+trace-quit)

(define-derived-mode +trace-mode special-mode "Trace"
  "Navigate source locations from a separate prompt window."
  :interactive nil
  (setq-local truncate-lines nil
              word-wrap t
              cursor-type nil))

;;;###autoload
(defun +trace-start (locations)
  "Visit the first of LOCATIONS and enable trace navigation.
Each plist or alist has a :file, a one-based :line (default 1),
an optional inclusive end line :mark, and a :description.
In the bottom window, use n and p to move and q to quit.
Use `+trace-resume' to reopen the prompt."
  (interactive "xTrace locations: ")
  (unless (and locations (proper-list-p locations))
    (user-error "Trace locations must be a nonempty list"))
  (+trace--visit (vconcat (mapcar #'+trace--location locations)) 0))

;;;###autoload
(defun +trace-resume ()
  "Revisit the latest trace location and restore its marked region."
  (interactive)
  (+trace--visit +trace--locations +trace--index))

;;;###autoload
(defun +trace-next ()
  "Visit the next trace location."
  (interactive)
  (+trace--visit +trace--locations (1+ +trace--index)))

;;;###autoload
(defun +trace-previous ()
  "Visit the previous trace location."
  (interactive)
  (+trace--visit +trace--locations (1- +trace--index)))

;;;###autoload
(defun +trace-quit ()
  "Leave trace navigation, keeping the current location for `+trace-resume'."
  (interactive)
  (when-let* ((prompt (get-buffer-window +trace--buffer-name)))
    (+trace--deactivate-mark)
    (quit-window nil prompt)
    (message "Trace paused.  M-x +trace-resume to continue")))

;;;###autoload
(defun +trace--visit (locations index)
  "Visit LOCATIONS at INDEX and enable the trace keys."
  (cond
   ((null locations) (user-error "No trace to resume"))
   ((< index 0) (message "Already at the first trace location"))
   ((>= index (length locations)) (message "Already at the last trace location"))
   (t
    (pcase-let* ((`(,file ,line ,end ,description) (aref locations index))
                 (source (+trace--show-source file line end)))
      (setq +trace--locations locations
            +trace--index index
            +trace--source-buffer (window-buffer source))
      (+trace--prompt source description)))))

;;;###autoload
(defun +trace--show-source (file line end)
  "Show FILE at LINE through optional END and return its window."
  (unless (file-readable-p file)
    (user-error "Trace file is not readable: %s" file))
  (with-selected-window
      (or (and (window-live-p +trace--source-window)
               (eq (window-frame +trace--source-window) (selected-frame))
               (not (window-dedicated-p +trace--source-window))
               +trace--source-window)
          (get-mru-window)
          (user-error "No window available for trace source"))
    (+trace--deactivate-mark)
    (find-file file)
    (deactivate-mark)
    (goto-char (point-min))
    (when end
      (push-mark (pos-bol (1+ end)) t t)
      (activate-mark))
    (goto-char (pos-bol line))
    (recenter)
    (selected-window)))

;;;###autoload
(defun +trace--deactivate-mark ()
  "Clear the previous stop's region even if its window now shows another buffer."
  (when (buffer-live-p +trace--source-buffer)
    (with-current-buffer +trace--source-buffer
      (deactivate-mark)))
  (setq +trace--source-buffer nil))

;;;###autoload
(defun +trace--prompt (source description)
  "Show DESCRIPTION below SOURCE and select the trace prompt."
  (unless (equal (buffer-name) +trace--buffer-name)
    (pop-to-buffer +trace--buffer-name
                   '(display-buffer-in-side-window (side . bottom))))
  (unless (derived-mode-p '+trace-mode)
    (+trace-mode))
  (setq +trace--source-window source)
  (let ((inhibit-read-only t))
    (erase-buffer)
    (insert (propertize (format "[%d/%d] " (1+ +trace--index) (length +trace--locations))
                        'face 'bold)
            description "\n"
            (propertize "n next   p previous   q quit" 'face 'help-key-binding))
    (goto-char (point-min))
    (set-buffer-modified-p nil))
  (fit-window-to-buffer))

;;;###autoload
(defun +trace--location (entry)
  "Resolve ENTRY relative to the directory where the trace starts."
  (let ((file (map-elt entry :file))
        (line (or (map-elt entry :line) 1))
        (end (map-elt entry :mark)))
    (unless (and (stringp file) (not (equal file "")))
      (user-error "Missing trace file in %S" entry))
    (unless (and (integerp line) (> line 0)
                 (or (null end) (and (integerp end) (>= end line))))
      (user-error "Invalid trace line range in %S" entry))
    (list (expand-file-name file) line end
          (or (map-elt entry :description) "Trace location"))))

(provide 'trace)
