;;; -*- lexical-binding: t -*-
(require 'ghostel)
(require 'ghostel-compile)
(require 'agent-lisp)
(require 'modal)
(require 'consult)
(require 'key-chord)
(require 'ghostel-project)

(defvar-local +ghostel-completion-handoff-p nil
  "Non-nil while Bash owns input for completion in semi-char mode.")

(defvar-local +ghostel-command-running nil)

(defvar-local +ghostel-prompt-timer nil
  "Timer for entering line mode once the shell finishes echoing typeahead.")

;;;###autoload
(defun +ghostel-project (&optional arg)
  "Run `ghostel-project', entering insert mode if its buffer already exists.
ARG is passed through to `ghostel-project'.  Return its buffer."
  (interactive "P")
  (let* ((buffers (buffer-list))
         (buffer (ghostel-project arg)))
    (when (memq buffer buffers)
      (with-current-buffer buffer
        (+insert-mode 1)))
    buffer))

;;;###autoload
(defun +ghostel-compile (command)
  "Run COMMAND in a fresh Ghostel compilation buffer.
Interactively, use the current Ghostel shell input if available,
or read a shell command from the minibuffer."
  (interactive
   (list (let ((input (+ghostel--compile-input)))
           (if (and input (not (string-blank-p input)))
               input
             (read-shell-command "Ghostel compile: " nil 'compile-history)))))
  (let ((ghostel-compile-buffer-name (+ghostel--name-buffer command)))
    (ghostel-compile command)))

(defun +ghostel--compile-input ()
  "Return the current Ghostel shell input when its bounds are known."
  (when (and (derived-mode-p 'ghostel-mode)
             (not (or ghostel--command-running +ghostel-command-running)))
    (pcase ghostel--input-mode
      ('line (ghostel--line-mode-input-text))
      ('semi-char
       (when-let* ((start (ghostel--cursor-row-input-start))
                   (cursor ghostel--cursor-char-pos)
                   ((<= start cursor)))
         (let ((end (ghostel--line-mode-input-end-pos start)))
           ;; A suffix after the cursor can be an unaccepted shell suggestion.
           (when (<= end cursor)
             (buffer-substring-no-properties start cursor))))))))

(defun +ghostel--name-buffer (prompt)
  "Return an unused compilation buffer name for PROMPT.
Use the project name, or current directory name outside a project,
and up to two words from PROMPT."
  (let* ((project (project-current nil))
         (project-label (if project
                            (project-name project)
                          (file-name-nondirectory
                           (directory-file-name default-directory))))
         (command-label (string-join (seq-take (split-string prompt) 2) " "))
         (base (format "compilation: ghostel-compile %s %s" project-label command-label))
         (name (format "*%s*" base))
         (number 2))
    (while (get-buffer name)
      (setq name (format "*%s %d*" base number))
      (cl-incf number))
    name))

;;;###autoload
(defun +ghostel-auto-semi-char-mode (buffer)
  "Enter semi-char mode in BUFFER when a shell command starts."
  (run-at-time 0 nil #'+ghostel-cmd-start buffer))

;;;###autoload
(defun +ghostel-auto-line-mode (buffer _status)
  "Enter line mode in BUFFER when a shell command finishes."
  (run-at-time 0 nil #'+ghostel-cmd-end buffer))

;;;###autoload
(defun +ghostel-semi-char-tab ()
  "Hand line-mode input to Bash and request tab completion."
  (interactive)
  (setq +ghostel-completion-handoff-p t)
  (ghostel-semi-char-mode)
  (+insert-mode 1)
  (ghostel-send-key "tab"))

;;;###autoload
(defun +ghostel-semi-char-return ()
  "Submit Bash-completed input through Ghostel line mode."
  (interactive)
  (if (not +ghostel-completion-handoff-p)
      (ghostel-send-key "return")
    (ghostel-line-mode)
    (setq +ghostel-completion-handoff-p nil)
    (ghostel-line-mode-send)))

;;;###autoload
(defun +ghostel-use-modal-cursor (&rest _)
  "Set the Ghostel cursor shape from the active modal state."
  (setq-local cursor-type (if +insert-mode '(bar . 2) 'box)))

(defun +ghostel-keep-normal-mode-point (window force)
  "Keep WINDOW's point in scrollback during an unforced terminal redraw."
  (and +normal-mode
       (not force)
       (memq ghostel--input-mode '(semi-char char))
       (ghostel-cursor-point)
       (not (ghostel--pos-on-cursor-p (window-point window)))))

;;;###autoload
(defun +ghostel-consult-history ()
  "Select a Ghostel line-mode history entry with `consult-history'."
  (interactive)
  (unless (eq ghostel--input-mode 'line)
    (ghostel-line-mode))
  (unless (eq ghostel--input-mode 'line)
    ;; TODO send C-r
    (user-error "Ghostel line mode is not active"))
  (consult-history ghostel--line-mode-history
                   'ghostel--line-mode-history-index
                   #'ghostel-beginning-of-input-or-line))

;;;###autoload
(defun +ghostel-copy-mode-normal ()
  (interactive)
  (unless (eq ghostel--input-mode 'copy)
    (ghostel-copy-mode))
  (unless +normal-mode
    (+normal-mode 1)))

;;;###autoload
(defun +ghostel-line-mode-normal ()
  "Enter Ghostel line mode and normal mode at point."
  (interactive)
  (save-excursion
    (ghostel-line-mode 1))
  (+normal-mode 1))

;;;###autoload
(defun +ghostel-tramp-initial-input-mode ()
  "Force semi-char as the initial input mode on TRAMP hosts.
Meant for `ghostel-mode-hook'; runs before
`ghostel--apply-initial-input-mode' so the buffer-local override
takes effect for the freshly created terminal."
  (when (file-remote-p default-directory)
    (setq-local ghostel-initial-input-mode 'semi-char)))

;;;###autoload
(defun +ghostel-override-insert-mode-key-chords ()
  "Override insert-mode key chords in the current Ghostel buffer."
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map +insert-mode-map)
    (keymap-set map "<escape>" #'ghostel--send-event)
    (key-chord-define map "jk" #'+ghostel-line-mode-normal)
    (setq-local minor-mode-overriding-map-alist
                (cons (cons '+insert-mode map)
                      (assq-delete-all '+insert-mode
                                       minor-mode-overriding-map-alist)))))

;;;###autoload
(defun +ghostel-reset-point ()
  (interactive)
  (ghostel-semi-char-mode)
  (ghostel-line-mode)
  (+insert-mode 1))

;;;###autoload
(defun +ghostel-cmd-start (buffer)
  "Enter semi-char mode in live Ghostel BUFFER."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (+ghostel-stop-waiting-for-prompt)
      (setq-local +ghostel-command-running t)
      (ghostel-semi-char-mode))))

;;;###autoload
(defun +ghostel-cmd-end (buffer)
  "Enter line mode in live Ghostel BUFFER."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (setq-local +ghostel-command-running nil)
      (if (not (eq ghostel--input-mode 'semi-char))
          (ghostel-line-mode)
        (add-hook 'ghostel-inhibit-redraw-functions #'+ghostel-prompt-redraw nil t)
        (ghostel--invalidate)))))

(defun +ghostel-prompt-redraw (buffer)
  "Give the shell time to echo typeahead after each redraw of BUFFER."
  (when +ghostel-prompt-timer (cancel-timer +ghostel-prompt-timer))
  (setq +ghostel-prompt-timer
        (run-at-time ghostel-timer-delay nil #'+ghostel-enter-at-prompt buffer))
  nil)

(defun +ghostel-enter-at-prompt (buffer)
  "Adopt the shell input up to its cursor when BUFFER's prompt is ready."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (cond
       ((or ghostel--command-running (not (eq ghostel--input-mode 'semi-char)))
        (+ghostel-stop-waiting-for-prompt))
       ((not (or ghostel--redraw-timer ghostel--pending-redraw))
        (when-let* ((input-start (ghostel--cursor-row-input-start))
                    ((<= input-start ghostel--cursor-char-pos)))
          (+ghostel-stop-waiting-for-prompt)
          ;; Zsh can paint a suggestion as input beyond the cursor.  Drop
          ;; that suffix so line mode can adopt the input and trim blank rows.
          (let ((input-end (ghostel--line-mode-input-end-pos input-start)))
            (when (< ghostel--cursor-char-pos input-end)
              (let ((inhibit-read-only t)
                    (inhibit-modification-hooks t))
                (delete-region ghostel--cursor-char-pos input-end))))
          (ghostel-line-mode)
          ;; Clear the shell's copy so later redraws show the input only once.
          (ghostel--line-mode-clear-shell-readline)))))))

(defun +ghostel-stop-waiting-for-prompt ()
  (remove-hook 'ghostel-inhibit-redraw-functions #'+ghostel-prompt-redraw t)
  (when +ghostel-prompt-timer
    (cancel-timer +ghostel-prompt-timer)
    (setq +ghostel-prompt-timer nil)))

;;;###autoload
(defun +ghostel-insert-mode-reevaluate ()
  "Leave `eat-line-mode' for semi-char mode if a shell command is running.
Intended for `+insert-mode-hook', so that entering insert mode in
line mode drops into semi-char mode when the shell is busy."
  (when (and +insert-mode
             (or (eq ghostel--input-mode 'copy)
                 (eq ghostel--input-mode 'line))
             +ghostel-command-running)
    (ghostel-semi-char-mode)))

;;;###autoload
(defun +ghostel-goto-last-line ()
  "In insert mode, go to the last line when the terminal is idle."
  (interactive)
  (when (and +insert-mode
             (not +ghostel-command-running)
             (/= (pos-eol) (point-max)))
    (goto-char (point-max))))

;;;###autoload
(defun +ghostel-new ()
  (interactive)
  (ghostel '(4)))

;;;###autoload
(defun +ghostel-new-split ()
  (interactive)
  (other-window-prefix)
  (+ghostel-new))

(provide 'ghostel-extras)
