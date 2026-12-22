;;; -*- lexical-binding: t -*-
(use-package apheleia ;; format on save
  :config
  (setf (alist-get 'go-ts-mode apheleia-mode-alist) 'goimports)
  :hook
  ((emacs-lisp-mode bash-ts-mode elixir-ts-mode go-ts-mode) . apheleia-mode))

(use-package embark
  :custom
  (prefix-help-command 'embark-prefix-help-command)
  (embark-confirm-act-all nil)
  (embark-quit-after-action
   '(
     (embark-insert . t)
     ;; (+window-find-file-new . nil)
     ;; (+window-find-file-new-largest . nil)
     ;; (+window-find-file-new-largest-action . nil)
     ;; (+window-switch-to-buffer-new . nil)
     ;; (+window-switch-to-buffer-new-action . nil)
     (embark-export . t)
     (embark-collect . t)
     (embark-dired-jump . t)
     (consult-ripgrep . t)
     (embark-copy-as-kill . t)
     (tabspaces-switch-buffer-and-tab . t)
     (consult-jj-ediff-file . t)
     (consult-jj-ediff . t)
     (consult-jj-gh-pr-create . t)
     (consult-jj-git-push . t)
     (+ghostel-new . t)
     (find-file . t)
     (+vertico-exit . t)
     (t . nil)))
  :init
  (defvar-keymap +embark-priority-map
    :doc "Embark bindings that take precedence over target-specific maps."
    "g" #'consult-ripgrep)
  :bind
  ("C-." . #'embark-act)
  ("M-'" . #'embark-dwim)
  (:map minibuffer-mode-map
        ("M-," . #'+embark-select)
        ("M-a" . #'embark-act-all)
        ("M-m" . #'embark-become)
        ("M-e" . #'embark-export)
        ("C-c C-c" . #'embark-collect))
  (:map embark-symbol-map
        ("h" . #'helpful-symbol))
  (:map embark-become-file+buffer-map
        ("p" . #'+project-tab-switch-project-command)
        ("f" . #'project-find-file)
        ("d" . #'project-find-dir)
        ("g" . #'consult-ripgrep)
        ("b" . #'consult-buffer))
  (:map embark-become-help-map
        ("v" . #'helpful-variable)
        ("f" . #'helpful-function)
        ("k" . #'helpful-key))
  (:map embark-buffer-map
        ("e" . #'eshell)
        ("o" . #'+window-ace-switch-to-buffer)
        ("N" . #'+window-switch-to-buffer-new-action)
        ("k" . #'+tabspace-kill-or-remove-buffer)
        ("t" . #'+ghostel-new))
  (:map embark-file-map
        ("e" . #'eshell)
        ("o" . #'+window-ace-find-file)
        ("N" . #'+window-find-file-new-largest-action)
        ("t" . #'+ghostel-new))
  (:map embark-collect-mode-map
        ("F" . #'consult-focus-lines))
  (:map embark-identifier-map
        ("R" . #'eglot-rename)
        ("SPC" . #'eglot-code-actions))
  (:map help-map
        ("b" . #'embark-bindings))
  :config
  (setf (alist-get 'buffer embark-default-action-overrides)
        #'tabspaces-switch-buffer-and-tab)
  (add-to-list 'embark-around-action-hooks
               '(pipe-region embark--mark-target))
  (add-to-list 'embark-around-action-hooks
               '(eat embark--cd))
  (add-to-list 'embark-around-action-hooks
               '(eat-project embark--cd))
  (add-to-list 'embark-around-action-hooks
               '(+ghostel-new embark--cd))
  (add-to-list 'embark-target-injection-hooks
               '(pipe-region embark--ignore-target))

  ;; Noconform embark actions
  (setq embark-pre-action-hooks
        (cl-remove-if (lambda (hook)
                        (eq (car (cdr hook)) 'embark--confirm))
                      embark-pre-action-hooks))

  ;; support showing embark actions in the keycast modeline
  ;; https://github.com/oantolin/embark/wiki/Additional-Configuration#showing-embark-actions-keys-in-keycast-mode
  (advice-add 'embark-keymap-prompter :filter-return #'store-action-key+cmd)

  ;; version of keycast--update that accepts (and ignores) parameters

  (with-eval-after-load 'keycast
    (advice-add 'embark-act :before #'force-keycast-update))

  (keymap-set embark-buffer-map "p" project-prefix-map)
  (keymap-set embark-file-map "p" project-prefix-map)
  (keymap-set embark-become-file+buffer-map "a" +llm-map)
  (keymap-set embark-become-file+buffer-map "s" search-map)
  (keymap-set +embark-priority-map "s" search-map)

  (advice-remove #'embark--action-keymap #'+embark-apply-priority-map)
  (advice-add #'embark--action-keymap :filter-return #'+embark-apply-priority-map))
;;;###autoload
(defun force-keycast-update (&rest _) (keycast--update))

;;;###autoload
(defun store-action-key+cmd (cmd)
  (force-mode-line-update t)
  (setq this-command cmd
        keycast--this-command-keys (this-single-command-keys)
        keycast--this-command-desc cmd))


;;;###autoload
(defun +embark-apply-priority-map (keymap)
  "Compose `+embark-priority-map' before the Embark action KEYMAP."
  (make-composed-keymap +embark-priority-map keymap))

(use-package this-buffer
  :ensure (:type file :main "~/.emacs.d/lisp/this-buffer.el" :files ("this-buffer.el"))
  :bind
  (:map ctl-x-map
        ("rb" . #'+bookmark-file))
  (:map +leader-map
        (".!" . #'shell-command)
        (".$" . #'ispell)
        (".&" . #'async-shell-command)
        (".=" . #'apheleia-format-buffer)
        (". C-=" . #'ediff-buffers)
        (".N" . #'+this-buffer-open-in-new-window)
        (". RET" . #'eval-buffer)
        (".W" . #'write-file)
        (".b" . #'+bookmark-file)
        (".c" . #'copy-file)
        (".d" . #'delete-file)
        (".e" . #'eval-buffer)
        (".f" . #'consult-focus-lines)
        (".g" . #'+window-revert-buffer)
        (".h" . #'mark-whole-buffer)
        (".k" . #'consult-keep-lines)
        (".l" . #'load-file)
        (".n" . #'+this-buffer-diff-with-file)
        (".o" . #'+this-buffer-move-to-window)
        (".p" . #'pwd)
        (".q" . #'quit-window)
        (".r" . #'rename-buffer)
        (".R" . #'rename-file)
        (".v d" . #'vc-delete-file)
        (".v r" . #'vc-rename-file)
        (".w" . #'+file-name-kill-ring-save)
        (".x" . #'+this-buffer-open-externally)
        (".z" . #'bury-buffer)
        (".|" . #'+this-buffer-shell-command-on-buffer)))

;;;###autoload
(defun +embark-select ()
  "Select a minibuffer candidate and go to the next one."
  (interactive)
  (let ((vertico-cycle nil))
    (embark-select)
    (vertico-next)))

(use-package helpful ; better help menu
  :bind
  (:map help-map
        ("x" . helpful-command)
        ("C-h")
        ("k" . #'helpful-key)
        ("v" . #'helpful-variable)
        ("f" . #'helpful-function)
        ("s" . #'helpful-symbol)))
(when (version< emacs-version "29.1")
  (use-package exec-path-from-shell ; Use system $PATH variable for eshell, commands, etc.
    :custom
    (exec-path-from-shell-arguments '("-l"))
    (sh-shell-file "/usr/bin/zsh")
    (shell-file-name "zsh")
    :config
    (add-hook 'after-init-hook
              (lambda ()
                (setq exec-path-from-shell-arguments '("-l"))
                (exec-path-from-shell-copy-env "PYTHONPATH")
                (exec-path-from-shell-initialize)
                (setq exec-path (append exec-path '("/home/labergeron/miniconda3/bin" "~/go/bin")))))))

(use-package jinx
  :unless IS-WORK
  :hook ((prog-mode text-mode) . jinx-mode)
  :bind
  (:map jinx-mode-map
        ("M-=" . #'jinx-correct))
  (:map jinx-correct-map
        ("M-n" . nil)
        ("M-p" . nil))
  (:map jinx-overlay-map
        ("M-n" . nil)
        ("M-p" . nil)))

(use-package toggle-case
  :ensure (:type file :main "~/.emacs.d/lisp/toggle-case.el" :files ("toggle-case.el"))
  :bind
  (:map +normal-mode-map
        ("~" . #'+toggle-region-case-dwim))
  :config
  (put 'upcase-region 'disabled nil))

(use-package text-extras
  :ensure (:type file :main "~/.emacs.d/lisp/text-extras.el" :files ("text-extras.el"))
  :bind
  (:map embark-region-map
        ("|" . #'pipe-region)))

(use-package newcomment
  :ensure nil
  :bind
  (:map text-mode-map
        ("M-;" . #'+comment-dwim))
  (:map prog-mode-map
        ("M-;" . #'+comment-dwim)))

;;;###autoload
(defun +comment-dwim ()
  (interactive)
  (if (region-active-p)
      (call-interactively #'comment-dwim)
    (call-interactively #'comment-line)))

(use-package easy-kill
  :custom
  (easy-kill-alist
   `((?f word " ")
     (?s sexp "\n")
     (?d defun "\n\n")
     (?D defun-name " ")
     (?m line "\n")
     (?> +to-buffer-end)
     (?< +to-buffer-beginning)))
  :config
  (put '+to-buffer-end 'bounds-of-thing-at-point
       (lambda () (cons (point) (point-max))))
  (put '+to-buffer-beginning 'bounds-of-thing-at-point
       (lambda () (cons (point-min) (point))))
  :bind
  (:map easy-kill-base-map
        ("SPC" . nil)
        ("," . #'easy-kill-mark-region)
        ("w" . #'easy-kill-region)
        ("g" . #'keyboard-quit)
        ([remap +modal-kill-region-insert] . #'+easy-kill-region-insert))
  (:map +normal-mode-map
        ;; ("m" . #'easy-kill)
        ;; ("," . #'easy-mark)
        ([remap kill-ring-save] . #'easy-kill)))

;;;###autoload
(defun +easy-kill-region-insert ()
  (interactive)
  (call-interactively #'easy-kill-region)
  (+insert-mode))

(use-package narrow-extras
  :ensure (:type file :main "~/.emacs.d/lisp/narrow-extras.el" :files ("narrow-extras.el"))
  :bind
  (:map ctl-x-map
        ("n" . #'narrow-or-widen-dwim)))

(defvar +puni-mode-map (make-sparse-keymap)
  "Keymap for `+puni-mode'.")

;;;###autoload
(define-minor-mode +puni-mode
  "Use puni commands for editing operations."
  :lighter " Puni"
  :keymap +puni-mode-map
  (setq-local +puni-extras-default-kill-region-command #'+puni-soft-kill-region))

(use-package puni
  :hook ((prog-mode nxml-mode yaml-gotmpl-mode) . +puni-mode)
  :init
  (+modal-create-insert-function puni-kill-line)
  (+modal-create-insert-function puni-forward-delete-char)
  (+modal-create-insert-function puni-kill-region)
  (+modal-create-insert-function puni-forward-kill-word)
  (+modal-create-insert-function puni-backward-kill-word)
  (+modal-create-insert-function puni-backward-kill-line)
  :bind
  (:map +normal-mode-map
        ("\\f" . #'puni-forward-sexp)
        ("\\b" . #'puni-backward-sexp)
        ("\\T" . #'puni-convolute)
        ("\\r" . #'puni-raise)
        ("S" . #'puni-squeeze)
        ("K" . #'puni-backward-kill-line)
        ("C-S-k" . #'+modal-puni-backward-kill-line-insert))
  (:map +puni-mode-map
        ([remap mark-sexp] . #'puni-mark-sexp-at-point)
        ([remap +modal-kill-line-insert] . #'+modal-puni-kill-line-insert)
        ([remap +modal-delete-char-insert] . #'+modal-puni-forward-delete-char-insert)
        ([remap +modal-kill-word-insert] . #'+modal-puni-forward-kill-word-insert)
        ([remap +modal-backward-kill-word-insert] . #'+modal-puni-backward-kill-word-insert)
        ([remap kill-line] . #'puni-kill-line)
        ([remap delete-char] . #'puni-forward-delete-char)
        ([remap kill-region] . #'puni-kill-region)
        ([remap kill-word] . #'puni-forward-kill-word)
        ([remap backward-kill-word] . #'puni-backward-kill-word)
        ([remap backward-delete-char-untabify] . #'puni-backward-delete-char)))

(use-package puni-repeat
  :ensure nil
  :bind
  (:repeat-map +puni-repeat-map
               ("." . #'repeat))
  (:map +normal-mode-map
        ("\\l" . #'puni-slurp-forward)
        ("\\h" . #'puni-slurp-backward)
        ("\\H" . #'puni-barf-forward)
        ("\\L" . #'puni-barf-backward))
  :config
  (require 'puni))

(use-package puni-extras
  :ensure (:type file :main "~/.emacs.d/lisp/puni-extras.el" :files ("puni-extras.el"))
  :init
  (+modal-create-insert-function +puni-kill-region-or-inner-sexp)
  (+modal-create-insert-function +puni-kill-region-or-outer-sexp)
  (+modal-create-insert-function +puni-soft-kill-region)
  :bind
  (:map +normal-mode-map
        ("C-w" . #'+modal-puni-kill-region-or-inner-sexp-insert)
        ("C-W" . #'+modal-puni-kill-region-or-outer-sexp-insert)
        ("w" . #'+puni-kill-region-or-inner-sexp)
        ("W" . #'+puni-kill-region-or-outer-sexp))
  (:map +puni-mode-map
        ([remap +kill-line-dwim] . #'+puni-kill-line-dwim)
        ([remap +kill-line-dwim] . #'+puni-kill-line-dwim)))

(use-package visiting-buffer
  :ensure (:type file :main "~/.emacs.d/lisp/visiting-buffer.el" :files ("visiting-buffer.el"))
  :demand t)

(use-package find-char
  :ensure (:type file :main "~/.emacs.d/lisp/find-char.el" :files ("find-char.el"))
  :init
  (put '+find-char-goto 'repeat-map '+find-char-repeat-map)
  (put '+find-char-find 'repeat-map '+find-char-repeat-map)
  :bind
  (:repeat-map +find-char-repeat-map
               ("," . #'+find-char-repeat-opposite)
               (";" . #'+find-char-avy)
               ("." . #'+find-char-repeat))
  (:map +normal-mode-map
        ("t" . #'+find-char-find)))

(use-package mark-forward-backward
  :ensure (:type file :main "~/.emacs.d/lisp/mark-forward-backward.el" :files ("mark-forward-backward.el"))
  :init
  (dolist (function '(+mark-forward-char
                      +mark-backward-char
                      +mark-backward-line
                      +mark-forward-line
                      +mark-forward-word
                      +mark-backward-word))
    (eval `(+modal-create-insert-function ,function)))
  :bind
  (:map +insert-mode-map
        ("M-F" . #'+mark-forward-word)
        ("M-B" . #'+mark-backward-word)
        ("C-S-p" . #'+mark-backward-line)
        ("C-S-f" . #'+mark-forward-char)
        ("C-S-b" . #'+mark-backward-char)
        ("C-S-n" . #'+mark-forward-line))
  (:map +normal-mode-map
        ("C-S-f" . #'+modal-mark-forward-char-insert)
        ("C-S-b" . #'+modal-mark-backward-char-insert)
        ("C-S-n" . #'+modal-mark-forward-line-insert)
        ("C-S-p" . #'+modal-mark-backward-line-insert)
        ("M-F" . #'+modal-mark-forward-word-insert)
        ("M-B" . #'+modal-mark-backward-word-insert)
        ("F" . #'+mark-forward-word)
        ("B" . #'+mark-backward-word)
        ("N" . #'+mark-forward-line)
        ("P" . #'+mark-backward-line)))

(use-package editor-lisp
  :ensure (:type file :main "~/.emacs.d/lisp/editor-lisp.el" :files ("editor-lisp.el"))
  :demand t)

;;;###autoload
(defun +kill-whitespace-ignore (orig-fn string &rest args)
  "https://stackoverflow.com/questions/12102554/emacs-skip-whitespace-kills"
  (if (called-interactively-p 'any)
      (let* (
             (string-raw (substring-no-properties string))
             (space-p (not (string-match-p "[^ \t\n\r]" string-raw))))

        (cond
         ((not space-p)
          (apply orig-fn string args))
         (t
          (message "skipped whitespace kill"))))
    (apply orig-fn string args)))

;;;###autoload
(defun +operate-on-number (&optional arg)
  "Operate on the number at point or the next number on the line.
With prefix ARG, add its numeric value.  Otherwise, prompt for an operation."
  (interactive "*P")
  (unless (save-excursion (ignore-errors (find-number-at-point)))
    (unless (re-search-forward "-?[0-9]+" (line-end-position) t)
      (user-error "No number found"))
    (goto-char (match-beginning 0)))
  (if arg
      (apply-to-number-at-point #'+ (list (prefix-numeric-value arg)))
    (operate-on-number-at-point)))

(use-package operate-on-number
  :bind
  (:map +leader-map
        ("un" . #'+operate-on-number)))

(use-package free-keys ;; display unbound keys
  :commands free-keys)

(use-package selected ;; provide keymap for when a region is active
  :after modal
  :demand t
  :init
  (+modal-define-intersection-mode selected-region-active-mode +normal-mode)
  :hook (emacs-startup . selected-global-mode)
  :bind
  (:map selected-keymap
        ("S" . #'sort-lines)
        ("M-y" . #'+consult-yank-replace-region)
        ("g" . #'keyboard-quit)))

(use-package pcre2el
  :hook
  (emacs-startup . pcre-mode)
  :bind
  (:prefix-map
   pcre2el-map
   :prefix "C-c /"
   ;; a"Do-what-I-mean" commands:
   ("/" . rxt-explain)
   ("c" . rxt-convert-syntax)
   ("x" . rxt-convert-to-rx)
   (")" . rxt-convert-to-strings)
   ("%" . pcre-query-replace-regexp)
   ("t" . rxt-toggle-elisp-rx)

   ;; Commands that work on a PCRE regexp:
   :prefix-map
   pcre2el-pcre-map
   :prefix "C-c / p"
   ("e" . rxt-pcre-to-elisp)
   ("x" . rxt-pcre-to-rx)
   (")" . rxt-pcre-to-strings)
   ("/" . rxt-explain-pcre)

   ;; Commands that work on an Emacs regexp:
   :prefix-map
   pcre2el-elisp-map
   :prefix "C-c / e"
   ("/" . rxt-explain-elisp)
   ("p" . rxt-elisp-to-pcre)
   ("x" . rxt-elisp-to-rx)
   (")" . rxt-elisp-to-strings)
   ("t" . rxt-toggle-elisp-rx)))

(advice-add 'kill-new :around #'+kill-whitespace-ignore)

(use-package copy-as-format ;; copy regions to things like markdown/org code blocks
  :bind
  (:map selected-keymap
        ("Wm" . #'copy-as-format-markdown)
        ("Ws" . #'copy-as-format-slack)
        ("Wg" . #'copy-as-format-github)
        ("Wo" . #'copy-as-format-org-mode))
  :config
;;;###autoload
  (defun copy-as-format--org-mode (text _multiline)
    (format "#+begin_src %s\n%s\n#+end_src\n"
            (replace-regexp-in-string "-mode\\'" "" (symbol-name major-mode))
            text)))
