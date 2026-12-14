;;; -*- lexical-binding: t -*-

;;;###autoload
(defun +project-try-subproject (dir)
  "Return a project rooted at the nearest .subproject above DIR."
  (when-let* ((root (locate-dominating-file dir ".subproject")))
    (cons 'transient root)))

(use-package project
  :demand t
  :commands
  (project-switch-project project-prompter project-root)
  :custom
  (project-switch-use-entire-map t)
  (project-mode-line t)
  (project-vc-ignores '("*.zip"))
  :bind
  (:map project-prefix-map
        ("C-g" . #'keyboard-quit)
        ("v" . nil)
        ("$" . #'project-eshell)
        ("o" . #'keyboard-quit))
  (:map search-map
        ("f" . #'project-find-file)
        ("d" . #'project-find-dir)
        ("M-f" . #'project-root-find-file))
  :config
  (add-hook 'project-find-functions #'+project-try-subproject)
  (bind-key "s" search-map project-prefix-map))

(use-package project-mark
  :ensure (:type file :main "~/.emacs.d/lisp/project-mark.el" :files ("project-mark.el"))
  :demand t
  :bind
  (:map +normal-mode-map
        ("M-{" . #'+project-mark-pop)
        ("M-}" . #'+project-mark-unpop))
  :config
  (+project-mark-mode 1))

;; save project-local compile histories
(use-package project-compile
  :ensure (:type file :main "~/.emacs.d/lisp/project-compile.el" :files ("project-compile.el"))
  :demand t
  :bind
  (:map project-prefix-map
        ("c" . #'+project-compile))
  :config
  (+project-compile-save-hist-mode 1)
  (advice-add 'project-compile :override #'+project-compile))

(use-package project-extras
  :after project
  :demand t
  :ensure (:type file :main "~/.emacs.d/lisp/project-extras.el" :files ("project-extras.el")))
