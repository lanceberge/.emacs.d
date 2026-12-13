;;; -*- lexical-binding: t -*-
(use-package elixir-ts-mode
  :ensure nil)

(use-package elixir-web
  :after modal
  :ensure (:type file :main "~/.emacs.d/lisp/elixir-web.el" :files ("elixir-web.el"))
  :init
  (+modal-define-intersection-mode elixir-web-mode +insert-mode)
  :hook
  ((elixir-ts-mode elixir-mode) . +elixir-web-maybe-enable)
  ((elixir-ts-mode elixir-mode) . +elixir--maybe-setup-new-file)
  :bind
  (:map +modal-elixir-web-insert-mode-map
        (">" . #'+elixir-web-maybe-close-tag)
        ([remap newline] . #'+elixir-web-newline)
        ([remap +comment-dwim] . #'+elixir-web-comment)))

(use-package elixir-utils
  :ensure (:type file :main "~/.emacs.d/lisp/elixir-utils.el" :files ("elixir-utils.el"))
  :hook
  (elixir-ts-mode . +elixir-ts-use-syntax-sexp)
  (compilation-start . +compilation-setup-mix-error-regexp))

(use-package typescript-mode
  :mode
  ("\\.ts\\'" . typescript-mode)
  ("\\.tsx\\'" . tsx-ts-mode)
  :custom
  (typescript-indent-level 2)
  (typescript-auto-indent-flag t))

(use-package csv-mode
  :ensure nil)

(use-package json-mode
  :ensure nil)

(use-package go-mode
  :disabled t
  :hook
  (go-mode . (lambda () (setq-local use-tabs-mode t))))

(use-package go-ts-mode
  :ensure nil
  :custom
  (go-ts-mode-indent-offset 4))

(use-package js2-mode
  :mode ("\\.js\\'" . js2-mode)
  :custom (js2-basic-offset 2)
  :hook
  (js-mode . (lambda () (setq-local tab-width 2))))

(use-package markdown-mode
  :if IS-WORK2
  :custom
  (markdown-fontify-code-blocks-natively t)
  :bind
  (:map markdown-mode-map
        ("M-n" . nil)
        ("M-p" . nil)))

(use-package markdown-ts-mode
  :unless IS-WORK2
  :after selected
  :ensure nil
  :mode ("\\.md\\'" . markdown-ts-mode)
  :init
  (add-to-list 'major-mode-remap-alist '(markdown-mode . markdown-ts-mode))
  (+modal-define-intersection-mode markdown-ts-mode selected-region-active-mode)
  :custom
  (markdown-ts-inline-images t)
  :bind
  (:map markdown-ts-mode-map
        ([remap consult-imenu] . #'consult-outline)
        ([remap newline] . #'markdown-ts-newline)
        ([remap +puni-kill-line-dwim] . #'kill-visual-line)
        ("C-c TAB" . #'outline-toggle-children)
        ("C-c m" . #'outline-hide-sublevels)
        ("C-c r" . #'outline-show-all)
        ("<backtab>" . #'outline-cycle-buffer)
        ("C-c C-j" . #'consult-outline)
        ("C-c C-o" . #'push-button)
        ("C-c n" . #'outline-next-heading)
        ("C-c p" . #'outline-previous-heading)
        ("M-h" . #'markdown-ts-promote)
        ("M-l" . #'markdown-ts-demote)
        ("C-c ," . #'markdown-ts-insert-structure)
        ("C-c C-x C-b" . #'markdown-ts-toggle-checkbox)
        ("C-c C-v C-n" . #'markdown-ts-move-to-next-code-block)
        ("C-c C-v C-p" . #'markdown-ts-move-to-previous-code-block)
        ("M-RET" . #'+modal-markdown-ts-insert-list-item-insert))
  (:map markdown-ts-in-table-mode-map
        ([remap +drag-stuff-up] . #'markdown-ts-table-move-row-up)
        ([remap +drag-stuff-down] . #'markdown-ts-table-move-row-down)
        ("M-h" . #'markdown-ts-table-delete-column)
        ("M-l" . #'markdown-ts-table-insert-column-left))
  (:map +modal-markdown-ts-selected-region-active-mode-map
        ("`" . #'markdown-ts-emphasize))
  :config
  (+modal-create-insert-function markdown-ts-insert-list-item)
  (require 'markdown-ts-mode-x))

(use-package markdown-extras
  :ensure (:type file :main "~/.emacs.d/lisp/markdown-extras.el" :files ("markdown-extras.el"))
  :after markdown-ts-mode
  :demand t
  :init
  (+modal-define-intersection-mode markdown-ts-mode +insert-mode)
  (+modal-define-intersection-mode markdown-ts-mode +normal-mode)
  :hook (markdown-ts-mode . +markdown-ts-setup-images)
  :bind
  (:map +modal-markdown-ts-insert-mode-map
        ("C-y" . #'+markdown-yank))
  (:map +modal-markdown-ts-normal-mode-map
        ("y" . #'+markdown-yank))
  (:map markdown-ts-mode-map
        ("C-<return>" . #'+markdown-ts-insert-heading-below)
        ("C-S-<return>" . #'+markdown-ts-insert-heading-above)
        ("C-j" . #'+markdown-ts-insert-heading-below)
        ("C-S-j" . #'+markdown-ts-insert-heading-above)
        ([remap +drag-stuff-up] . #'+markdown-ts-move-subtree-up)
        ([remap +drag-stuff-down] . #'+markdown-ts-move-subtree-down)))

(use-package rich-yank
  :ensure (:type file :main "~/.emacs.d/lisp/rich-yank.el" :files ("rich-yank.el"))
  :demand t
  :hook (markdown-ts-mode . +rich-yank-setup-markdown-media)
  :bind
  (:map org-mode-map
        ("C-c y" . #'+rich-yank-org))
  (:map markdown-ts-mode-map
        ("C-c y" . #'+rich-yank-markdown)))

(use-package text-mode
  :ensure nil
  :custom
  (text-mode-ispell-word-completion nil))

(use-package yaml-mode)

;;;###autoload
(define-derived-mode yaml-gotmpl-mode yaml-mode "GoTmpl"
  :syntax-table yaml-mode-syntax-table)

(add-to-list 'auto-mode-alist '("\\.yaml.gotmpl\\'" . yaml-gotmpl-mode))

(use-package yaml-imenu
  :if (executable-find "ruby")
  :init
  (yaml-imenu-enable)
  (remove-hook 'yaml-ts-mode-hook 'yaml-set-imenu-generic-expression)
  (add-hook 'yaml-ts-mode-hook 'yaml-imenu-activate t)
  (add-hook 'yaml-gotmpl-mode-hook 'yaml-imenu-activate t))

(use-package dockerfile-mode)

(use-package terraform-mode)

(use-package sh-mode
  :ensure nil)

(add-hook 'after-save-hook #'executable-make-buffer-file-executable-if-script-p)

(use-package nxml-mode
  :ensure nil
  :custom
  (nxml-auto-insert-xml-declaration-flag nil)
  (nxml-validate-on-save nil)
  :bind
  (:map nxml-mode-map
        (">" . #'+nxml-close-tag)))

;;;###autoload
(defun +nxml-close-tag ()
  (interactive)
  (insert ">")
  (condition-case nil
      (progn
        (nxml-finish-element))
    (error nil)))

(use-package rust-mode)

(use-package nix-mode)

;;;###autoload
(defun +java-maven-test-at-point ()
  "Run the Maven test method containing point in a compilation buffer."
  (interactive)
  (unless (treesit-language-available-p 'java)
    (user-error "The Java tree-sitter grammar is not available"))
  (unless buffer-file-name
    (user-error "The current buffer is not visiting a file"))
  (let* ((method-node
          (treesit-parent-until
           (treesit-node-at (point) (treesit-parser-create 'java))
           "method_declaration"
           t))
         (method-name-node
          (treesit-node-child-by-field-name method-node "name"))
         (project-directory
          (locate-dominating-file buffer-file-name "pom.xml")))
    (unless method-name-node
      (user-error "Point is not inside a Java method"))
    (unless project-directory
      (user-error "Could not find a pom.xml"))
    (let ((default-directory project-directory)
          (selector
           (format "%s#%s"
                   (file-name-base buffer-file-name)
                   (treesit-node-text method-name-node t))))
      (compile
       (format "mvn %s test"
               (shell-quote-argument (concat "-Dtest=" selector)))))))

(use-package java-mode
  :ensure nil
  :hook
  (java-mode . (lambda ()
                 (setq-local indent-tabs-mode nil)))
  :config
  (setenv "JAVA_HOME" "/usr/lib/jvm/java-17-openjdk-amd64"))

(use-package typst-ts-mode
  :unless IS-WORK
  :ensure (:host codeberg :repo "meow_king/typst-ts-mode")
  :config
  (add-to-list 'treesit-language-source-alist
               '(typst "https://github.com/Ziqi-Yang/tree-sitter-typst")))

(use-package python-mode
  :ensure nil
  :mode ("\\.py\\'" . python-mode)
  :interpreter
  ("python" . python-mode))

(use-package protobuf-mode)
