;;; -*- lexical-binding: t -*-

(require 'consult)
(require 'bookmark)
(require 'cl-lib)
(require 'project)
(require 'isearch-extras)
(require 'grep-extras)

(declare-function embark-export "embark")
(declare-function embark-export-dired "embark")
(defvar embark-exporters-alist)

;;;###autoload
(defun +consult-bookmark ()
  "Select a bookmark, with project bookmarks available under narrowing key p."
  (interactive)
  (+consult--bookmark
   (when-let* ((project (project-current nil)))
     (project-root project))))

;;;###autoload
(defun +consult-project-bookmark ()
  "Select a bookmark in a project, initially narrowed to that project."
  (interactive)
  (+consult--bookmark (project-root (project-current t)) ?p))

;;;###autoload
(defun +consult--bookmark (project-root &optional initial-narrow)
  "Select a bookmark, classifying bookmarks under PROJECT-ROOT as project-local.

When INITIAL-NARROW is non-nil, initially narrow to that bookmark type."
  (let* ((types (+consult--bookmark-narrow-types))
         (name
          (consult--read
           (+consult--bookmark-candidates project-root types)
           :prompt "Bookmark: "
           :state (consult--bookmark-preview)
           :category 'bookmark
           :history 'bookmark-history
           :add-history
           (ignore-errors
             (bookmark-prop-get (bookmark-make-record) 'defaults))
           :group (consult--type-group
                   (cl-loop for (key name . _) in types
                            collect (cons key name)))
           :narrow (consult--type-narrow
                    (cl-loop for (key name . _) in types
                             collect (cons key name)))
           :initial-narrow initial-narrow)))
    (if (assoc name bookmark-alist)
        (bookmark-jump name)
      (bookmark-set name))))

;;;###autoload
(defun +consult--bookmark-candidates (project-root types)
  "Return bookmark candidates, using type p for bookmarks under PROJECT-ROOT.

TYPES is the bookmark narrowing configuration."
  (bookmark-maybe-load-default-file)
  (let ((handler-types
         (cl-loop for (key _ . handlers) in types
                  nconc (cl-loop for handler in handlers
                                 collect (cons handler key))))
        (root (and project-root
                   (file-name-as-directory
                    (expand-file-name project-root)))))
    (cl-loop
     for bookmark in bookmark-alist
     for file = (ignore-errors (bookmark-get-filename bookmark))
     for project-local = (and root file
                              (ignore-errors
                                (file-in-directory-p file root)))
     for handler = (or (bookmark-get-handler bookmark)
                       #'bookmark-default-handler)
     collect
     (propertize
      (car bookmark)
      'consult--type
      (if project-local
          ?p
        (alist-get handler handler-types))))))

;;;###autoload
(defun +consult--bookmark-narrow-types ()
  "Return bookmark narrowing types with p for Project and P for Picture."
  (cons '(?p "Project")
        (cl-loop for type in consult-bookmark-narrow
                 collect
                 (if (eq (car type) ?p)
                     (cons ?P (cdr type))
                   type))))

;;;###autoload
(defun +consult-compilation-buffer ()
  "Switch buffers with Consult, initially searching for compilation buffers."
  (interactive)
  (+consult-buffer-with-initial "*compilation" '(consult-source-buffer)))

;;;###autoload
(defun +consult-buffer-with-initial (initial &optional sources)
  "Like `consult-buffer', but start with INITIAL as the search query.
SOURCES defaults to `consult-buffer-sources'."
  (interactive "sInitial query: ")
  (let ((selected (consult--multi (or sources consult-buffer-sources)
                                  :require-match
                                  (confirm-nonexistent-file-or-buffer)
                                  :prompt "Switch to: "
                                  :initial initial
                                  :history 'consult--buffer-history
                                  :sort nil)))
    ;; For non-matching candidates, fall back to buffer creation.
    (unless (plist-get (cdr selected) :match)
      (consult--buffer-action (car selected)))))

;;;###autoload
(defun +consult-project-file-here ()
  "Find a project file under `default-directory'."
  (interactive)
  (+consult--project-file-at-dir default-directory))

;;;###autoload
(defun +consult-project-file-source (dir &optional name)
  "Return a Consult project file source restricted to DIR."
  (let ((dir (file-name-as-directory (expand-file-name dir)))
        (name (or name "Project File Here")))
    `( :name     ,name
       :narrow   ?f
       :category file
       :face     consult-file
       :history  file-name-history
       :state    ,#'consult--file-state
       :new
       ,(lambda (file)
          (consult--file-action file))
       :enabled
       ,(lambda ()
          (project-current nil dir))
       :items
       ,(lambda ()
          (when-let* ((project (project-current nil dir))
                      (root (project-root project)))
            (let (items)
              (dolist (file (project-files project) (nreverse items))
                (let ((abs (expand-file-name file root)))
                  (when (file-in-directory-p abs dir)
                    (push
                     (cons (file-relative-name abs dir) abs)
                     items))))))))))

;;;###autoload
(defun +consult--project-file-at-dir (dir &optional name)
  "Find a project file under DIR."
  (let ((default-directory (file-name-as-directory (expand-file-name dir))))
    (consult--with-project
      (consult-buffer
       (list (+consult-project-file-source default-directory name))))))

;;;###autoload
(defun +consult-preview-tramp-excluded-p (buffer)
  "Return non-nil if BUFFER should be excluded from consult preview.
Excludes Tramp buffers so preview never opens a remote connection."
  (when-let* ((dir (buffer-local-value 'default-directory buffer)))
    (file-remote-p dir)))

;;;###autoload
(defun +consult-yank-replace-region (&optional kill)
  "Replace the active region with a kill-ring entry selected by Consult.
With prefix argument KILL, save the replaced text in the kill ring.
If selection is aborted, restore the original region text."
  (interactive "P")
  (unless (use-region-p)
    (user-error "No active region"))
  (let ((replaced-text (when kill
                         (filter-buffer-substring (region-beginning)
                                                  (region-end)))))
    (atomic-change-group
      (delete-active-region)
      (let ((current-prefix-arg nil))
        (call-interactively #'consult-yank-pop))
      (when kill
        (kill-new replaced-text)))))

;;;###autoload
(defun +consult-ripgrep-here ()
  (interactive)
  (consult-ripgrep default-directory nil))

;;;###autoload
(defun +consult-grep-export-dired ()
  "Export current Consult grep candidates to a Dired buffer."
  (interactive)
  (let ((embark-exporters-alist
         (cons '(consult-grep . +consult-grep--export-dired)
               embark-exporters-alist)))
    (embark-export)))

;;;###autoload
(defun +consult-grep--export-dired (candidates)
  "Create a Dired buffer for files from Consult grep CANDIDATES."
  (let ((files (delete-dups
                (delq nil
                      (mapcar #'+consult-grep--candidate-file candidates)))))
    (if files
        (+grep-embark-export-dired-unique files)
      (user-error "No files in grep candidates"))))

;;;###autoload
(defun +consult-grep--candidate-file (candidate)
  "Return the file path from a Consult grep CANDIDATE."
  (when (stringp candidate)
    (when-let* ((file (or (get-text-property 0 'consult--prefix-group candidate)
                          (when-let* ((file-end (next-single-property-change
                                                 0 'face candidate)))
                            (substring-no-properties candidate 0 file-end)))))
      (expand-file-name file))))

;;;###autoload
(defun +consult-find-todos ()
  "Search all todos."
  (interactive)
  (consult-line "TODO"))

;;;###autoload
(defun +consult-org-agenda-todos (&optional match)
  "Jump to an Org agenda TODO heading.

MATCH is as in `org-map-entries'."
  (interactive)
  (require 'consult-org)
  (unless org-agenda-files
    (user-error "No agenda files"))
  (let ((prefix t))
    (consult--read
     (consult--slow-operation "Collecting headings..."
       (or (consult-org--headings prefix match 'agenda)
           (user-error "No headings")))
     :prompt "Go to heading: "
     :category 'org-heading
     :sort nil
     :require-match t
     :history '(:input consult-org--history)
     :narrow (consult-org--narrow)
     :initial-narrow ?t
     :state (consult--jump-state)
     :annotate #'consult-org--annotate
     :group #'consult-org--group
     :lookup (apply-partially #'consult--lookup-prop 'org-marker))))

;;;###autoload
(defun +consult-find-bound-function (key-sequence)
  "Goto the definition of the command bound to `KEY-SEQUENCE'"
  (interactive
   (list (read-key-sequence "Press key: ")))
  (let ((sym (key-binding key-sequence)))
    (cond
     ((null sym)
      (user-error "No command is bound to %s"
                  key-sequence))
     ((commandp sym t)
      (find-function sym))
     (t
      (user-error "%s is bound to %s which is not a command"
                  (key-description key-sequence)
                  sym)))))

;;;###autoload
(defun +consult-find-key-binding (key-sequence)
  "Goto the key binding form for the command bound to KEY-SEQUENCE."
  (interactive
   (list (read-key-sequence "Press key: ")))
  (+project-tab-switch-to-project "~/.emacs.d" t)
  (let ((sym (key-binding key-sequence))
        (last-key (substring (key-description key-sequence) -1)))
    (cond
     ((null sym)
      (user-error "No command is bound to %s"
                  key-sequence))
     ((commandp sym t)
      (consult-ripgrep "~/.emacs.d"
                       (format "%s\" \\..*%s)"
                               (regexp-quote last-key)
                               (regexp-quote (symbol-name sym)))))
     (t
      (user-error "%s is bound to %s which is not a command"
                  (key-description key-sequence)
                  sym)))))

;;;###autoload
(defun +consult-kmacro ()
  (interactive)
  (with-undo-amalgamate
    (call-interactively #'consult-kmacro)))

(defvar-local consult-toggle-preview-orig nil)

;;;###autoload
(defun +consult-toggle-preview ()
  "Command to enable/disable preview."
  (interactive)
  (if consult-toggle-preview-orig
      (setq consult--preview-function consult-toggle-preview-orig
            consult-toggle-preview-orig nil)
    (setq consult-toggle-preview-orig consult--preview-function
          consult--preview-function #'ignore)))

;;;###autoload
(defun +consult-find-package ()
  (interactive)
  (+project-tab-switch-to-project "~/.emacs.d" t)
  (consult-ripgrep "~/.emacs.d/" "use-package "))

;;;###autoload
(defun +consult-project-find-todos ()
  (interactive)
  (consult-ripgrep (project-root (project-current t)) "TODO"))

;;;###autoload
(defun +consult-narrow-help ()
  "Show prefix help for `consult-narrow-key'."
  (interactive)
  (consult--require-minibuffer)
  (unless consult-narrow-key
    (user-error "`consult-narrow-key' is not configured"))
  (setq unread-command-events
        (append (listify-key-sequence
                 (vconcat (consult--key-parse consult-narrow-key)
                          (kbd "C-h")))
                unread-command-events)))

(keymap-global-set "<remap> <consult-bookmark>" #'+consult-bookmark)
(keymap-set project-prefix-map "B" #'+consult-project-bookmark)

(provide 'consult-extras)
