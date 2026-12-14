;;; project-mark-test.el --- Tests for project-mark -*- lexical-binding: t -*-

(require 'ert)
(require 'project-mark)

(defmacro +project-mark-test--with-buffers (&rest body)
  "Run BODY with buffers A and B in one project and C in a nested project."
  (declare (indent 0))
  `(let ((a (generate-new-buffer " *mark-a*"))
         (b (generate-new-buffer " *mark-b*"))
         (c (generate-new-buffer " *mark-c*"))
         (project-find-functions
          (list (lambda (dir) (unless (equal dir "/") (cons 'transient dir)))))
         (global-mark-ring nil)
         (+project-mark--rings (make-hash-table :test #'equal))
         (enabled +project-mark-mode))
     (save-window-excursion
       (unwind-protect
           (progn
             (dolist (buffer (list a b c))
               (with-current-buffer buffer
                 (setq default-directory (if (eq buffer c) "/a/c/" "/a/"))
                 (insert "abcdef")))
             (+project-mark-mode 1)
             (switch-to-buffer a)
             ,@body)
         (unless enabled (+project-mark-mode -1))
         (mapc #'kill-buffer (list a b c))))))

(ert-deftest +project-mark-test-independent-rings ()
  (+project-mark-test--with-buffers
    (push-mark 1 t)
    (with-current-buffer b (push-mark 2 t))
    (with-current-buffer c (push-mark 3 t))
    (let ((original global-mark-ring))
      (+project-mark-pop)
      (should (eq (current-buffer) b))
      (should (= (point) 2))
      (+project-mark-pop)
      (should (eq (current-buffer) a))
      (should (= (point) 1))
      (+project-mark-unpop)
      (+project-mark-unpop)
      (should (eq (current-buffer) a))
      (should (= (point) 7))
      (should (eq original global-mark-ring)))
    (+project-mark-pop-global)
    (should (eq (current-buffer) c))
    (should (= (point) 3))
    (+project-mark-unpop-global)
    (should (eq (current-buffer) a))
    (should (= (point) 7))
    (+project-mark-pop)
    (should (eq (current-buffer) b))))

(ert-deftest +project-mark-test-same-buffer-and-eviction ()
  (+project-mark-test--with-buffers
    (let ((global-mark-ring-max 3))
      (dolist (pos '(1 2 3 4 4)) (push-mark pos t))
      (should (equal (mapcar #'marker-position (gethash "/a/" +project-mark--rings))
                     '(4 3 2)))
      (with-current-buffer c (push-mark 6 t))
      (goto-char 4)
      (+project-mark-pop)
      (should (= (point) 3))
      (+project-mark-pop)
      (should (= (point) 2))
      (+project-mark-pop)
      (should (= (point) 4)))))

(ert-deftest +project-mark-test-dead-and-moved-buffers ()
  (+project-mark-test--with-buffers
    (push-mark 1 t)
    (with-current-buffer b
      (push-mark 2 t)
      (setq default-directory "/a/c/"))
    (with-temp-buffer
      (setq default-directory "/a/")
      (push-mark nil t))
    (+project-mark-pop)
    (should (eq (current-buffer) a))
    (should (= (point) 1))))

(ert-deftest +project-mark-test-empty-and-outside-project ()
  (+project-mark-test--with-buffers
    (should-error (+project-mark-pop-global) :type 'user-error)
    (with-current-buffer c (push-mark 3 t))
    (should-error (+project-mark-unpop) :type 'user-error)
    (setq default-directory "/")
    (+project-mark-unpop)
    (should (eq (current-buffer) c))
    (+project-mark-pop-global)
    (should (eq (current-buffer) a))))

;;; project-mark-test.el ends here
