;;; -*- lexical-binding: t -*-
;; in development. This config unloads and reloads the whole package when evaluated
(use-package consult-jj
  :after consult
  :ensure `(,@(when IS-WORK
                '(:host github
                        :repo "lanceberge/consult-jj"
                        :files (:defaults "extensions/*.el"))))
  :demand t
  :preface
  (unless IS-WORK
    (add-to-list 'load-path "~/code/consult-jj/")
    (add-to-list 'load-path "~/code/consult-jj/extensions/")
    (dolist (feature '(consult-jj-gh-pr
                       consult-jj
                       consult-jj-jj
                       consult-jj-diff
                       consult-jj-bookmark
                       consult-jj-hunk
                       consult-jj-marginalia
                       consult-jj-capfs
                       consult-jj-log
                       consult-jj-embark
                       consult-jj-rebase
                       consult-jj-git
                       consult-jj-ediff
                       consult-jj-diff
                       consult-jj-diff-display
                       consult-jj-git-remote
                       consult-jj-diff-hl
                       consult-jj-tag
                       consult-jj-workspace
                       consult-jj-commit
                       consult-jj-conflict
                       consult-jj-op-log))
      (when (featurep feature)
        (unload-feature feature t))))
  :custom
  (consult-jj-commit-abandon-confirm nil)
  (consult-jj-commit-squash-description-style 'use-destination-description)
  (consult-jj-git-clone-dir "~/code")
  :bind
  (:map +normal-mode-map
        ("jl" . #'consult-jj-log)
        ("jt" . #'consult-jj-timemachine)
        ("jo" . #'consult-jj-op-log)
        ("je" . #'consult-jj-evolog)
        ("jf" . #'consult-jj-modified-files)
        ("jh" . #'consult-jj-modified-hunks)
        ("jrl" . #'consult-jj-revision)
        ("jbl" . #'consult-jj-bookmark)
        ("jrr" . #'consult-jj-revset)

        ("ja" . #'consult-jj-squash)
        ("ju" . #'consult-jj-undo)
        ("jn" . #'consult-jj-new-dwim)

        ("jm" . #'consult-jj-commit-describe)

        ("jwl" . #'consult-jj-workspace-list)
        ("jwa" . #'consult-jj-workspace-add)
        ("jwf" . #'consult-jj-workspace-forget)
        ("jwu" . #'consult-jj-workspace-update-stale)

        ("jrb" . #'consult-jj-rebase-before)
        ("jra" . #'consult-jj-rebase-after)
        ("jro" . #'consult-jj-rebase-onto)

        ("jgr" . #'consult-jj-git-remote)
        ("jgf" . #'consult-jj-git-fetch)
        ("jgi" . #'consult-jj-git-init)
        ("jp" . #'consult-jj-git-push)
        ("jgc" . #'consult-jj-git-clone)

        ("jcf" . #'consult-jj-conflicted-files)
        ("jch" . #'consult-jj-conflicted-hunks))
  (:map goto-map
        ("r" . consult-jj-show-file-in-revision))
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
  (when (require 'consult-jj-capfs nil t)
    (consult-jj-capfs-mode 1))
  (require 'consult-jj-gh-pr)
  (consult-jj-commit-two-line-mode 1))

(use-package consult-jj-gh-pr
  :ensure nil
  :after consult-jj
  :custom
  (consult-jj-gh-pr-title-function #'consult-jj-gh-title-function-use-commit-message)
  (consult-jj-pr-create-destination-branch-function #'consult-jj-pr-create-destination-branch-use-trunk)
  :bind
  (:map +leader-map
        ("gpc" . #'consult-jj-gh-pr-create)
        ("gpe" . #'consult-jj-gh-pr-edit)
        ("gpo" . #'consult-jj-gh-pr-open-externally)
        ("gpk" . #'consult-jj-gh-pr-close)
        ("gpr" . #'consult-jj-gh-pr-reopen)
        ("gpd" . #'consult-jj-gh-pr-mark-draft)
        ("gpt" . #'consult-jj-gh-pr-toggle-draft)))

(use-package vc-jj
  :after project
  :demand t
  :config
  (require 'project-jj))
