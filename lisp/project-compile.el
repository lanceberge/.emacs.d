;;; project-compile.el --- Save compile histories local to the current project -*- lexical-binding: t -*-

(require 'compile)
(require 'project)
(require 'savehist)
(require 'subr-x)

(defvar +project-compile-histories nil
  "Compile command histories keyed by project root.")

(defvar +project-compile-history nil
  "Dynamically bound compile command history for the current project.")

;;;###autoload
(defun +project-compile (&optional prefix)
  "Run `compile' in the project root with project-local command history."
  (interactive (list current-prefix-arg))
  (let* ((root (expand-file-name (project-root (project-current t))))
         (default-directory root)
         (compilation-buffer-name-function
          (or project-compilation-buffer-name-function
              compilation-buffer-name-function))
         (history (alist-get root +project-compile-histories nil nil #'equal))
         (+project-compile-history (copy-sequence history))
         (command (if (or compilation-read-command prefix)
                      (read-shell-command "Compile command: " nil
                                          '+project-compile-history)
                    (or (car history)
                        (eval (if (derived-mode-p 'vc-compilation-mode)
                                  (default-value 'compile-command)
                                compile-command))))))
    (when (or (null command) (string-blank-p command))
      (user-error "No compile command"))
    (setf (alist-get root +project-compile-histories nil nil #'equal)
          (cons command (remove command history)))
    (let ((compile-command command))
      (compile command (consp prefix)))))

(define-minor-mode +project-compile-save-hist-mode
  "Persist project compile command histories with Savehist."
  :global t
  (if +project-compile-save-hist-mode
      (progn
        (add-to-list 'savehist-additional-variables '+project-compile-histories)
        (add-to-list 'savehist-ignored-variables '+project-compile-history))
    (setq savehist-additional-variables
          (delq '+project-compile-histories savehist-additional-variables))
    (setq savehist-ignored-variables
          (delq '+project-compile-history savehist-ignored-variables))))

(provide 'project-compile)
;;; project-compile.el ends here
