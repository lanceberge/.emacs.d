;;; ghostel-llm-copy-as-format-test.el --- Ghostel table copy tests -*- lexical-binding: t -*-

(require 'ert)
(require 'ghostel-llm-copy-as-format)
(require 'selected)

(defmacro +ghostel-llm-copy-as-format-test--with-selection (command text &rest body)
  "Run BODY with TEXT selected in a Ghostel buffer running COMMAND."
  (declare (indent 2) (debug t))
  `(let ((kill-ring (list "previous kill"))
         (kill-ring-yank-pointer nil)
         (interprogram-cut-function nil)
         (interprogram-paste-function nil)
         (select-active-regions nil)
         (transient-mark-mode t))
     (with-temp-buffer
       (insert ,text)
       (ghostel-mode)
       (setq-local +ghostel-llm-command ,command)
       (+ghostel-llm-mode 1)
       (selected-minor-mode 1)
       (goto-char (point-max))
       (push-mark (point-min) t t)
       ,@body)))

(ert-deftest +ghostel-llm-copy-as-format-test-codex-wrapped-grid ()
  (+ghostel-llm-copy-as-format-test--with-selection "codexp"
      "•  Latin       English
  ━━━━━━━━━  ━━━━━━━━━━━━━━
   vulpēs      fox
  ─────────  ──────────────
   fungōrum    king of
   rēx         mushrooms"
    (+ghostel-llm-copy-as-format-test--check-copy
     "| Latin | English |
| --- | --- |
| vulpēs | fox |
| fungōrum rēx | king of mushrooms |"
     '(("Latin" "English") hline ("vulpēs" "fox") ("fungōrum rēx" "king of mushrooms")))))

(ert-deftest +ghostel-llm-copy-as-format-test-claude-boxed-grid ()
  (+ghostel-llm-copy-as-format-test--with-selection "claude --model sonnet"
      "⏺ ┌────────┬─────────┐
  │ Item   │ Details │
  ├────────┼─────────┤
  │ Latin  │ a | b   │
  │        │ c       │
  ├────────┼─────────┤
  │        │ umbra   │
  └────────┴─────────┘"
    (+ghostel-llm-copy-as-format-test--check-copy
     "| Item | Details |
| --- | --- |
| Latin | a \\| b c |
|  | umbra |"
     '(("Item" "Details") hline ("Latin" "a \\vert{} b c") ("" "umbra")))))

(ert-deftest +ghostel-llm-copy-as-format-test-markdown-pipe-table ()
  (dolist (command '("codex" "claude"))
    (ert-info (command)
      (+ghostel-llm-copy-as-format-test--with-selection command
          "  | Latin | Meaning |\n  |:---|---:|\n  |x\\|y| |\n  |umbra|shadow|"
        (+ghostel-llm-copy-as-format-test--check-copy
         "| Latin | Meaning |\n|:---|---:|\n|x\\|y| |\n|umbra|shadow|"
         '(("Latin" "Meaning") hline ("x\\vert{}y" "") ("umbra" "shadow")))))))

(ert-deftest +ghostel-llm-copy-as-format-test-selection-start-and-wide-characters ()
  (+ghostel-llm-copy-as-format-test--with-selection "codex"
      "•  Latin      English
  ━━━━━━━━  ━━━━━━━━━━━━
   日本       vulpēs
  ────────  ────────────
   umbra      shadow"
    (set-mark (+ (point-min) (length "•  ")))
    (+ghostel-llm-copy-as-format-test--check-copy
     "| Latin | English |\n| --- | --- |\n| 日本 | vulpēs |\n| umbra | shadow |"
     '(("Latin" "English") hline ("日本" "vulpēs") ("umbra" "shadow")))))

(ert-deftest +ghostel-llm-copy-as-format-test-invalid-selection-preserves-kill-ring ()
  (dolist (text '("prose with a | in it"
                  "│ incomplete │\n├─────┼────┤\n│ different │ count │"
                  "•  Latin     English\n  ━━━━━━━  ━━━━━━━━━\n   long string walks past the boundaries"
                  "├────┼────┤\n│foo │bar │"))
    (ert-info (text)
      (+ghostel-llm-copy-as-format-test--with-selection "codex" text
        (should-error (call-interactively #'+ghostel-llm-copy-as-format-org) :type 'user-error)
        (should (equal kill-ring '("previous kill")))))))

(ert-deftest +ghostel-llm-copy-as-format-test-region-keybindings ()
  (+ghostel-llm-copy-as-format-test--with-selection "codex" "| Latin |\n|---|\n| umbra |"
    (should (eq (key-binding "Wm") #'+ghostel-llm-copy-as-format-markdown))
    (should (eq (key-binding "Wo") #'+ghostel-llm-copy-as-format-org))
    (+ghostel-llm-mode -1)
    (should (eq (key-binding "Wm") #'copy-as-format-markdown))
    (should (eq (key-binding "Wo") #'copy-as-format-org-mode))
    (+ghostel-llm-mode 1)
    (deactivate-mark)
    (should-not +modal-ghostel-llm-selected-region-active-mode)
    (should-error (call-interactively #'+ghostel-llm-copy-as-format-markdown) :type 'user-error)
    (should (equal kill-ring '("previous kill")))))

(defun +ghostel-llm-copy-as-format-test--check-copy (markdown org-rows)
  "Check both copy commands against MARKDOWN and ORG-ROWS in the current buffer."
  (let ((source (buffer-string)))
    (call-interactively #'+ghostel-llm-copy-as-format-markdown)
    (should (equal (car kill-ring) markdown))
    (call-interactively #'+ghostel-llm-copy-as-format-org)
    (should (equal (org-table-to-lisp (car kill-ring)) org-rows))
    (should (equal (buffer-string) source))))

(provide 'ghostel-llm-copy-as-format-test)
;;; ghostel-llm-copy-as-format-test.el ends here
