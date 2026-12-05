;;; -*- lexical-binding: t -*-

(use-package jj-extras
  :ensure (:type file :main "~/.emacs.d/lisp/jj-extras.el" :files ("jj-extras.el"))
  :init
  (setq majutsu-workspace-add-command #'+jj-workspace-after-add
        majutsu-workspace-add-dir #'+jj-workspace-add-dir
        majutsu-workspace-forget-command #'+majutsu-forget-command)
  :bind
  (:map +normal-mode-map
        ("ji" . #'+jj-init)
        ("jc" . #'+jj-git-clone)
        ("jm" . #'+jj-describe)
        ("js" . #'+jj-squash)))

(use-package jj-pr
  :disabled t
  :ensure (:type file :main "~/.emacs.d/lisp/jj-pr.el" :files ("jj-pr.el"))
  :bind
  (:map +normal-mode-map
        ("jP" . #'+jj-pr-create)
        ("jE" . #'+jj-pr-edit-description)))

(use-package consult-gh-jj-pr
  :ensure (:type file :main "~/.emacs.d/lisp/consult-gh-jj-pr.el" :files ("consult-gh-jj-pr.el"))
  :bind
  (:map +leader-map
        ("gpc" . #'+consult-gh-jj-pr-create)
        ("gpe" . #'+consult-gh-jj-pr-edit)
        ("gpk" . #'+consult-gh-jj-pr-close)))

;;;###autoload
(defun +majutsu-forget-command (directory)
  (let ((project-root (file-name-as-directory
                       (expand-file-name directory))))
    (when-let* (((and (fboundp 'project-current)
                      (fboundp 'project-kill-buffers)))
                (project (project-current nil project-root)))
      (project-kill-buffers t project))
    (when (fboundp 'project-forget-project)
      (project-forget-project project-root))
    (when (file-directory-p project-root)
      (delete-directory project-root t))))

;; in development. This config unloads and reloads the whole package when evaluated
(use-package consult-jj
  :after consult
  :load-path ("~/jj-workspaces/consult-jj/revision-selection/"
              "~/jj-workspaces/consult-jj/revision-selection/extensions/")
  :ensure `(,@(when IS-WORK
                '(:host github
                        :repo "lanceberge/consult-jj"
                        :files (:defaults "extensions/*.el"))))
  :demand t
  :preface
  (unless IS-WORK
    (dolist (feature '(consult-jj
                       consult-jj-jj
                       consult-jj-diff
                       consult-jj-hunk
                       consult-jj-marginalia
                       consult-jj-log
                       consult-jj-embark
                       consult-jj-rebase
                       consult-jj-git-remote
                       consult-jj-diff-hl
                       consult-jj-tag
                       consult-jj-workspace
                       consult-jj-commit))
      (when (featurep feature)
        (unload-feature feature t))))
  :custom
  (consult-jj-commit-abandon-confirm nil)
  :bind
  (:map +normal-mode-map
        ("jl" . #'consult-jj-log)
        ("jt" . #'consult-jj-tag)
        ("jo" . #'consult-jj-op-log)
        ("ju" . #'consult-jj-undo)
        ("jn" . #'consult-jj-new-dwim)
        ("jd" . #'consult-jj-modified-files)
        ("jff" . #'consult-jj-git-fetch)
        ("jro" . #'consult-jj-rebase-onto)
        ("jbs" . #'consult-jj-bookmark-set)
        ("jft" . #'consult-jj-timemachine)
        ("jrl" . #'consult-jj-revision)
        ("jbc" . #'consult-jj-bookmark-create)
        ("jbl" . #'consult-jj-bookmark)
        ("jrr" . #'consult-jj-git-remote)
        ("jwl" . #'consult-jj-workspace-list)
        ("jwa" . #'consult-jj-workspace-add)
        ("jwf" . #'consult-jj-workspace-forget)
        ("jwu" . #'consult-jj-workspace-update-stale)
        ("jba" . #'consult-jj-bookmark-advance)
        ("jrb" . #'consult-jj-rebase-before)
        ("jra" . #'consult-jj-rebase-after)
        ("jp" . #'consult-jj-git-push))
  (:map ctl-x-map
        ("v=" . #'consult-jj-modified-hunks)
        ("vf" . #'consult-jj-modified-files)
        ("vl" . #'consult-jj-log))
  (:map consult-jj-commit-map
        ("a" . #'consult-jj-commit-squash)
        ("m" . #'consult-jj-commit-describe)
        ("A" . #'consult-jj-commit-abandon))
  (:map consult-jj-modified-hunk-map
        ("a" . #'consult-jj-squash)
        ("c" . #'consult-jj-split))
  (:map consult-jj-modified-file-map
        ("c" . #'consult-jj-split)
        ("a" . #'consult-jj-squash))
  (:map project-prefix-map
        ("vl" . #'consult-jj-log)
        ("vo" . #'consult-jj-op-log)
        ("vf" . #'consult-jj-modified-files))
  :config
  (require 'consult-jj-embark)
  (consult-jj-embark-mode 1)
  (require 'consult-jj-diff-hl)
  (consult-jj-diff-hl-mode 1)
  (require 'consult-jj-marginalia)
  (consult-jj-marginalia-mode 1)
  (consult-jj-commit-two-line-mode 1))

(use-package vc-jj
  :after project
  :demand t
  :config
  (require 'project-jj))
