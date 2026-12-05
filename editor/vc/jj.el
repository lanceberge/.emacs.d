;;; -*- lexical-binding: t -*-
(use-package consult-gh-jj-pr
  :ensure (:type file :main "~/.emacs.d/lisp/consult-gh-jj-pr.el" :files ("consult-gh-jj-pr.el"))
  :bind
  (:map +leader-map
        ("gpc" . #'+consult-gh-jj-pr-create)
        ("gpe" . #'+consult-gh-jj-pr-edit)
        ("gpk" . #'+consult-gh-jj-pr-close)))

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
                       consult-jj-git
                       consult-jj-git-remote
                       consult-jj-diff-hl
                       consult-jj-tag
                       consult-jj-workspace
                       consult-jj-commit))
      (when (featurep feature)
        (unload-feature feature t))))
  :custom
  (consult-jj-commit-abandon-confirm nil)
  (consult-jj-commit-squash-description-style 'use-destination-description)
  :bind
  (:map +normal-mode-map
        ("jl" . #'consult-jj-log)
        ("jt" . #'consult-jj-tag)
        ("jo" . #'consult-jj-op-log)
        ("jd" . #'consult-jj-modified-files)
        ("jrl" . #'consult-jj-revision)
        ("jbl" . #'consult-jj-bookmark)

        ("ju" . #'consult-jj-undo)
        ("jn" . #'consult-jj-new-dwim)
        ("jro" . #'consult-jj-rebase-onto)
        ("jft" . #'consult-jj-timemachine)

        ("jbc" . #'consult-jj-bookmark-create)
        ("jbs" . #'consult-jj-bookmark-set)
        ("jbd" . #'consult-jj-bookmark-delete)
        ("jba" . #'consult-jj-bookmark-advance)

        ("jwl" . #'consult-jj-workspace-list)
        ("jwa" . #'consult-jj-workspace-add)
        ("jwf" . #'consult-jj-workspace-forget)
        ("jwu" . #'consult-jj-workspace-update-stale)

        ("jrb" . #'consult-jj-rebase-before)
        ("jra" . #'consult-jj-rebase-after)

        ("jff" . #'consult-jj-git-fetch)
        ("jgr" . #'consult-jj-git-remote)
        ("jp" . #'consult-jj-git-push)
        ("jgi" . #'consult-jj-git-init))
  (:map ctl-x-map
        ("v=" . #'consult-jj-modified-hunks)
        ("vf" . #'consult-jj-modified-files)
        ("vl" . #'consult-jj-log)
        ("vg" . #'consult-jj-show-file-in-revision))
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
  (:map goto-map
        ("v" . #'consult-jj-log))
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
