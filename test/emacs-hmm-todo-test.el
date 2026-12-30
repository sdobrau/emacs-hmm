;;; emacs-hmm-todo-test.el --- Tests for TODO/DONE markers -*- lexical-binding: t; -*-

;;; Commentary:

;; Run with:  make test

;;; Code:

(require 'ert)
(require 'emacs-hmm)

(defun emacs-hmm-todo-test--write (file text)
  "Write TEXT to FILE silently."
  (write-region text nil file nil 'silent))

(defun emacs-hmm-todo-test--contents (file)
  "Return FILE contents as a string."
  (with-temp-buffer
    (progn (emacs-hmm-save-pending-buffers) (insert-file-contents file))
    (buffer-string)))

(ert-deftest emacs-hmm-todo-key-binding ()
  (should (eq (lookup-key emacs-hmm-view-mode-map (kbd "C-c C-t"))
              #'emacs-hmm-view-todo-toggle)))

(ert-deftest emacs-hmm-todo-org-cycle-and-render ()
  (let* ((dir (make-temp-file "emacs-hmm-todo-org-" t))
         (file (expand-file-name "map.org" dir))
         (source nil)
         (view nil))
    (emacs-hmm-todo-test--write
     file
     (concat "* Root\n:PROPERTIES:\n:ID: r\n:END:\n"
             "** TODO Alpha\n:PROPERTIES:\n:ID: a\n:END:\nbody\n"
             "** DONE Beta\n:PROPERTIES:\n:ID: b\n:END:\n"))
    (unwind-protect
        (progn
          (setq source (find-file-noselect file)
                view (emacs-hmm-view source t))
          (with-current-buffer view
            (should (equal "TODO"
                           (gethash '("Root" "Alpha") emacs-hmm--todo)))
            (should (equal "DONE"
                           (gethash '("Root" "Beta") emacs-hmm--todo)))
            (should (string-match-p "TODO Alpha" (buffer-string)))
            (should (string-match-p "DONE Beta" (buffer-string)))
            (emacs-hmm-view--goto-path '(root 0))
            (goto-char (+ (point) 6))
            (let ((char (char-after)))
              (emacs-hmm-view-todo-toggle)
              (should (equal '(root 0) (emacs-hmm-view--path-at-point)))
              (should (= char (char-after))))
            (should (equal "DONE"
                           (gethash '("Root" "Alpha") emacs-hmm--todo)))
            (should (string-match-p "DONE Alpha" (buffer-string)))
            (emacs-hmm-view-todo-toggle)
            (should-not (gethash '("Root" "Alpha") emacs-hmm--todo))
            (should-not (string-match-p "DONE Alpha" (buffer-string)))
            (emacs-hmm-view-todo-toggle)
            (should (equal "TODO"
                           (gethash '("Root" "Alpha") emacs-hmm--todo))))
          (let ((text (emacs-hmm-todo-test--contents file)))
            (should (string-match-p "^\\*\\* TODO Alpha$" text))
            (should-not (string-match-p "TODO TODO" text))
            ;; Parsed label omits the TODO keyword.
            (should (equal "Alpha"
                           (emacs-hmm-node-label
                            (car (emacs-hmm-node-children
                                  (progn (emacs-hmm-save-pending-buffers) (emacs-hmm-parse-file file)))))))))
      (when (buffer-live-p view) (kill-buffer view))
      (when (buffer-live-p source) (kill-buffer source))
      (delete-directory dir t))))

(ert-deftest emacs-hmm-todo-markdown-cycle-and-render ()
  (let* ((dir (make-temp-file "emacs-hmm-todo-md-" t))
         (file (expand-file-name "map.md" dir))
         (source nil)
         (view nil))
    (emacs-hmm-todo-test--write
     file
     (concat
      "<!-- -*- mode: emacs-hmm-markdown; -*- -->\n"
      "# Root\n\n<!-- emacs-hmm\n:ID: r\n:END: -->\n\n"
      "## Alpha\n\n<!-- emacs-hmm\n:ID: a\n:END: -->\n"))
    (unwind-protect
        (progn
          (setq source (find-file-noselect file)
                view (emacs-hmm-view source t))
          (with-current-buffer view
            (emacs-hmm-view--goto-path '(root 0))
            (emacs-hmm-view-todo-toggle)
            (should (string-match-p "TODO Alpha" (buffer-string)))
            (should (string-match-p ":TODO: TODO"
                                    (emacs-hmm-todo-test--contents file)))
            (emacs-hmm-view-todo-toggle)
            (should (string-match-p "DONE Alpha" (buffer-string)))
            (should (string-match-p ":TODO: DONE"
                                    (emacs-hmm-todo-test--contents file)))
            (emacs-hmm-view-todo-toggle)
            (should-not (string-match-p ":TODO:"
                                        (emacs-hmm-todo-test--contents file)))
            (should-not (file-exists-p (concat file ".todo")))))
      (when (buffer-live-p view) (kill-buffer view))
      (when (buffer-live-p source) (kill-buffer source))
      (delete-directory dir t))))

(ert-deftest emacs-hmm-todo-migrates-between-formats ()
  (let* ((dir (make-temp-file "emacs-hmm-todo-migrate-" t))
         (org-file (expand-file-name "map.org" dir))
         (md-file (expand-file-name "map.md" dir))
         (back-org (expand-file-name "back.org" dir)))
    (emacs-hmm-todo-test--write
     org-file
     "* TODO Root\n** DONE Alpha\n** Beta\n")
    (emacs-hmm-migrate-to-markdown org-file md-file)
    (let* ((tree (progn (emacs-hmm-save-pending-buffers) (emacs-hmm-parse-file md-file)))
           (alpha (car (emacs-hmm-node-children tree)))
           (beta (cadr (emacs-hmm-node-children tree))))
      (should (equal "TODO" (emacs-hmm-node-todo tree)))
      (should (equal "DONE" (emacs-hmm-node-todo alpha)))
      (should (null (emacs-hmm-node-todo beta))))
    (emacs-hmm-migrate-to-org md-file back-org)
    (let* ((tree (progn (emacs-hmm-save-pending-buffers) (emacs-hmm-parse-file back-org)))
           (alpha (car (emacs-hmm-node-children tree))))
      (should (equal "TODO" (emacs-hmm-node-todo tree)))
      (should (equal "DONE" (emacs-hmm-node-todo alpha))))
    (delete-directory dir t)))

(ert-deftest emacs-hmm-todo-edit-does-not-jump-to-source-heading ()
  (let* ((dir (make-temp-file "emacs-hmm-todo-source-point-" t))
         (file (expand-file-name "map.org" dir))
         (source nil)
         (view nil))
    (emacs-hmm-todo-test--write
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
          (setq view (emacs-hmm-view source t))
          (with-current-buffer view
            (emacs-hmm-view--goto-path '(root 0))
            ;; TODO -> DONE -> nil removes bytes before the source point,
            ;; shifting its numeric position but not its heading.
            (emacs-hmm-view-todo-toggle)
            (emacs-hmm-view-todo-toggle)
            (run-hooks 'post-command-hook)
            (should (equal '(root 0) emacs-hmm-view--active))
            (should (equal '(root 0) (emacs-hmm-view--path-at-point)))))
      (when (buffer-live-p view) (kill-buffer view))
      (when (buffer-live-p source) (kill-buffer source))
      (delete-directory dir t))))

(provide 'emacs-hmm-todo-test)
;;; emacs-hmm-todo-test.el ends here
