;;; mindmapper-todo-test.el --- Tests for TODO/DONE markers -*- lexical-binding: t; -*-

;;; Commentary:

;; Run with:  make test

;;; Code:

(require 'ert)
(require 'mindmapper)

(defun mindmapper-todo-test--write (file text)
  "Write TEXT to FILE silently."
  (write-region text nil file nil 'silent))

(defun mindmapper-todo-test--contents (file)
  "Return FILE contents as a string."
  (with-temp-buffer
    (insert-file-contents file)
    (buffer-string)))

(ert-deftest mindmapper-todo-key-binding ()
  (should (eq (lookup-key mindmapper-view-mode-map (kbd "C-c C-t"))
              #'mindmapper-view-todo-toggle)))

(ert-deftest mindmapper-todo-org-cycle-and-render ()
  (let* ((dir (make-temp-file "mindmapper-todo-org-" t))
         (file (expand-file-name "map.org" dir))
         (source nil)
         (view nil))
    (mindmapper-todo-test--write
     file
     (concat "* Root\n:PROPERTIES:\n:ID: r\n:END:\n"
             "** TODO Alpha\n:PROPERTIES:\n:ID: a\n:END:\nbody\n"
             "** DONE Beta\n:PROPERTIES:\n:ID: b\n:END:\n"))
    (unwind-protect
        (progn
          (setq source (find-file-noselect file)
                view (mindmapper-view source t))
          (with-current-buffer view
            (should (equal "TODO"
                           (gethash '("Root" "Alpha") mindmapper--todo)))
            (should (equal "DONE"
                           (gethash '("Root" "Beta") mindmapper--todo)))
            (should (string-match-p "TODO Alpha" (buffer-string)))
            (should (string-match-p "DONE Beta" (buffer-string)))
            (mindmapper-view--goto-path '(root 0))
            (goto-char (+ (point) 6))
            (let ((char (char-after)))
              (mindmapper-view-todo-toggle)
              (should (equal '(root 0) (mindmapper-view--path-at-point)))
              (should (= char (char-after))))
            (should (equal "DONE"
                           (gethash '("Root" "Alpha") mindmapper--todo)))
            (should (string-match-p "DONE Alpha" (buffer-string)))
            (mindmapper-view-todo-toggle)
            (should-not (gethash '("Root" "Alpha") mindmapper--todo))
            (should-not (string-match-p "DONE Alpha" (buffer-string)))
            (mindmapper-view-todo-toggle)
            (should (equal "TODO"
                           (gethash '("Root" "Alpha") mindmapper--todo))))
          (let ((text (mindmapper-todo-test--contents file)))
            (should (string-match-p "^\\*\\* TODO Alpha$" text))
            (should-not (string-match-p "TODO TODO" text))
            ;; Parsed label omits the TODO keyword.
            (should (equal "Alpha"
                           (mindmapper-node-label
                            (car (mindmapper-node-children
                                  (mindmapper-parse-file file))))))))
      (when (buffer-live-p view) (kill-buffer view))
      (when (buffer-live-p source) (kill-buffer source))
      (delete-directory dir t))))

(ert-deftest mindmapper-todo-markdown-cycle-and-render ()
  (let* ((dir (make-temp-file "mindmapper-todo-md-" t))
         (file (expand-file-name "map.md" dir))
         (source nil)
         (view nil))
    (mindmapper-todo-test--write
     file
     (concat
      "<!-- -*- mode: mindmapper-markdown; -*- -->\n"
      "# Root\n\n<!-- mindmapper\n:ID: r\n:END: -->\n\n"
      "## Alpha\n\n<!-- mindmapper\n:ID: a\n:END: -->\n"))
    (unwind-protect
        (progn
          (setq source (find-file-noselect file)
                view (mindmapper-view source t))
          (with-current-buffer view
            (mindmapper-view--goto-path '(root 0))
            (mindmapper-view-todo-toggle)
            (should (string-match-p "TODO Alpha" (buffer-string)))
            (should (string-match-p ":TODO: TODO"
                                    (mindmapper-todo-test--contents file)))
            (mindmapper-view-todo-toggle)
            (should (string-match-p "DONE Alpha" (buffer-string)))
            (should (string-match-p ":TODO: DONE"
                                    (mindmapper-todo-test--contents file)))
            (mindmapper-view-todo-toggle)
            (should-not (string-match-p ":TODO:"
                                        (mindmapper-todo-test--contents file)))
            (should-not (file-exists-p (concat file ".todo")))))
      (when (buffer-live-p view) (kill-buffer view))
      (when (buffer-live-p source) (kill-buffer source))
      (delete-directory dir t))))

(ert-deftest mindmapper-todo-migrates-between-formats ()
  (let* ((dir (make-temp-file "mindmapper-todo-migrate-" t))
         (org-file (expand-file-name "map.org" dir))
         (md-file (expand-file-name "map.md" dir))
         (back-org (expand-file-name "back.org" dir)))
    (mindmapper-todo-test--write
     org-file
     "* TODO Root\n** DONE Alpha\n** Beta\n")
    (mindmapper-migrate-to-markdown org-file md-file)
    (let* ((tree (mindmapper-parse-file md-file))
           (alpha (car (mindmapper-node-children tree)))
           (beta (cadr (mindmapper-node-children tree))))
      (should (equal "TODO" (mindmapper-node-todo tree)))
      (should (equal "DONE" (mindmapper-node-todo alpha)))
      (should (null (mindmapper-node-todo beta))))
    (mindmapper-migrate-to-org md-file back-org)
    (let* ((tree (mindmapper-parse-file back-org))
           (alpha (car (mindmapper-node-children tree))))
      (should (equal "TODO" (mindmapper-node-todo tree)))
      (should (equal "DONE" (mindmapper-node-todo alpha))))
    (delete-directory dir t)))

(ert-deftest mindmapper-todo-edit-does-not-jump-to-source-heading ()
  (let* ((dir (make-temp-file "mindmapper-todo-source-point-" t))
         (file (expand-file-name "map.org" dir))
         (source nil)
         (view nil))
    (mindmapper-todo-test--write
     file
     (concat "* Root\n** TODO Alpha\nbody\n"
             "** TODO Last\nbody\n"))
    (unwind-protect
        (progn
          (setq source (find-file-noselect file))
          ;; Source point sits on the last heading while the horizontal view
          ;; is focused on Alpha.
          (with-current-buffer source
            (goto-char (point-min))
            (search-forward "** TODO Last")
            (beginning-of-line))
          (setq view (mindmapper-view source t))
          (with-current-buffer view
            (mindmapper-view--goto-path '(root 0))
            ;; TODO -> DONE -> nil removes bytes before the source point,
            ;; shifting its numeric position but not its heading.
            (mindmapper-view-todo-toggle)
            (mindmapper-view-todo-toggle)
            (run-hooks 'post-command-hook)
            (should (equal '(root 0) mindmapper-view--active))
            (should (equal '(root 0) (mindmapper-view--path-at-point)))))
      (when (buffer-live-p view) (kill-buffer view))
      (when (buffer-live-p source) (kill-buffer source))
      (delete-directory dir t))))

(provide 'mindmapper-todo-test)
;;; mindmapper-todo-test.el ends here
