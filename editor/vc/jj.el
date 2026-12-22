;;; -*- lexical-binding: t -*-
;; in development. This config unloads and reloads the whole package when evaluated
(use-package consult-jj
  :after consult
  :ensure `(,@(when IS-WORK
                '(:host github
                        :repo "lanceberge/consult-jj"
                        :files (:defaults "extensions/*.el" "integrations/*.el"))))
  :demand t
  :preface
  (unless IS-WORK
    (let* ((root (expand-file-name "~/code/consult-jj/"))
           (dirs (list root
                       (expand-file-name "extensions/" root)
                       (expand-file-name "integrations/" root))))
      (dolist (dir dirs)
        (add-to-list 'load-path dir))
      ;; Use the loaded files so we also unload modules removed since the last reload.
      (dolist (feature (copy-sequence features))
        (when-let* (((or (eq feature 'consult-jj)
                         (string-prefix-p "consult-jj-" (symbol-name feature))))
                    (file (symbol-file feature 'provide))
                    ((member (file-name-directory file) dirs)))
          (unload-feature feature t)))))
  :custom
  (consult-jj-commit-abandon-confirm nil)
  (consult-jj-commit-squash-description-style 'use-destination-description)
  (consult-jj-git-clone-dir "~/code")
  (consult-jj-file-untrack-ignore 'always)
  :bind
  (:map +normal-mode-map
        ("jl" . #'consult-jj-log)
        ("jtt" . #'consult-jj-timemachine)
        ("jo" . #'consult-jj-op-log)
        ("je" . #'consult-jj-evolog)
        ("jf" . #'consult-jj-modified-files)
        ("jh" . #'consult-jj-modified-hunks)
        ("jtl" . #'consult-jj-tag)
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
  (:map consult-jj-embark-commit-map
        ("a" . #'consult-jj-commit-squash)
        ("m" . #'consult-jj-commit-describe)
        ("A" . #'consult-jj-commit-abandon))
  (:map consult-jj-embark-modified-hunk-map
        ("a" . #'consult-jj-squash)
        ("c" . #'consult-jj-split))
  (:map consult-jj-embark-modified-file-map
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
  ;; (require 'consult-jj-marginalia)
  ;; (consult-jj-marginalia-mode 1)
  (when (require 'consult-jj-capfs nil t)
    (consult-jj-capfs-mode 1))
  (require 'consult-jj-gh-pr)
  (consult-jj-commit-two-line-mode 1))

(use-package consult-jj-gh-pr
  :ensure nil
  :after consult-jj
  :custom
  (consult-jj-gh-pr-title-function #'consult-jj-gh-pr-title-function-use-commit-message)
  (consult-jj-gh-pr-create-destination-branch-function #'consult-jj-gh-pr-create-destination-branch-use-trunk)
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
