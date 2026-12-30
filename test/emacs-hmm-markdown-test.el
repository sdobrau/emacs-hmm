;;; emacs-hmm-markdown-test.el --- Tests for Markdown mind maps -*- lexical-binding: t; -*-

;;; Commentary:

;; Run with:  make test

;;; Code:

(require 'ert)
(require 'emacs-hmm)

(defun emacs-hmm-markdown-test--write (file text)
  "Write TEXT to FILE silently."
  (write-region text nil file nil 'silent))

(defun emacs-hmm-markdown-test--contents (file)
  "Return FILE's contents as a string."
  (with-temp-buffer
    (progn (emacs-hmm-save-pending-buffers) (insert-file-contents file))
    (buffer-string)))

(ert-deftest emacs-hmm-markdown-parse-and-metadata ()
  (let* ((dir (make-temp-file "emacs-hmm-md-parse-" t))
         (file (expand-file-name "map.md" dir)))
    (unwind-protect
        (progn
          (emacs-hmm-markdown-test--write
           file
           (concat
            "<!-- -*- mode: emacs-hmm-markdown; -*- -->\n"
            "# Root\n\n"
            "<!-- emacs-hmm\n:ID: root-id\n:END: -->\n\n"
            "Root detail.\n"
            "## Alpha\n\n"
            "<!-- emacs-hmm\n:ID: alpha-id\n:TAGS: one two\n"
            ":LINKS: [[id:beta-id]]\n:BOOKMARK: t\n:END: -->\n\n"
            "Alpha line 1.\nAlpha line 2.\n"
            "## Beta\n\n"
            "<!-- emacs-hmm\n:ID: beta-id\n:END: -->\n"))
          (let* ((tree (progn (emacs-hmm-save-pending-buffers) (emacs-hmm-parse-file file)))
                 (alpha (car (emacs-hmm-node-children tree)))
                 (beta (cadr (emacs-hmm-node-children tree))))
            (should (equal "Root" (emacs-hmm-node-label tree)))
            (should (equal "Root detail." (emacs-hmm-node-detail tree)))
            (should (equal "Alpha line 1.\nAlpha line 2."
                           (emacs-hmm-node-detail alpha)))
            (should (equal '("one" "two") (emacs-hmm-node-tags alpha)))
            (should (equal "alpha-id" (emacs-hmm-node-id alpha)))
            (should (equal '("beta-id") (emacs-hmm-node-links alpha)))
            (should (emacs-hmm-node-bookmark alpha))
            (should (equal "beta-id" (emacs-hmm-node-id beta))))
          (let ((annotations (emacs-hmm--org-tree-annotations file)))
            (should (equal "Alpha line 1.\nAlpha line 2."
                           (gethash '("Root" "Alpha")
                                    (plist-get annotations :details))))
            (should (equal '("one" "two")
                           (gethash '("Root" "Alpha")
                                    (plist-get annotations :tags))))
            (should (gethash '("Root" "Alpha")
                             (plist-get annotations :bookmarks)))
            (let ((links (plist-get annotations :links)))
              (should (member '("Root" "Beta")
                              (gethash '("Root" "Alpha") links)))
              (should (member '("Root" "Alpha")
                              (gethash '("Root" "Beta") links))))))
      (delete-directory dir t))))

(ert-deftest emacs-hmm-markdown-rejects-multiple-roots ()
  (should-error
   (emacs-hmm-parse-string "# One\nbody\n# Two\nbody\n")
   :type 'user-error))

(ert-deftest emacs-hmm-markdown-code-fence-not-heading ()
  (let ((tree (emacs-hmm-parse-string
               (concat "# Root\n\nBody.\n```sh\n# not a heading\n```\n\n"
                       "## Child\n\nChild body.\n"))))
    (should (= 1 (length (emacs-hmm-node-children tree))))
    (should (equal "Child"
                   (emacs-hmm-node-label
                    (car (emacs-hmm-node-children tree)))))))

(ert-deftest emacs-hmm-markdown-migrates-org-and-views ()
  (let* ((dir (make-temp-file "emacs-hmm-md-migrate-" t))
         (org-file (expand-file-name "map.org" dir))
         (target (expand-file-name "map.md" dir))
         (source nil)
         (view nil))
    (unwind-protect
        (progn
          (emacs-hmm-markdown-test--write
           org-file
           (concat
            "# -*- mode: emacs-hmm-org; -*-\n"
            "* Root\n:PROPERTIES:\n:ID: root-id\n:END:\nRoot detail.\n"
            "** Alpha :one:two:\n:PROPERTIES:\n:ID: alpha-id\n"
            ":LINKS: [[id:beta-id]]\n:BOOKMARK: t\n:END:\nAlpha detail.\n"
            "** Beta\n:PROPERTIES:\n:ID: beta-id\n:END:\n"))
          (emacs-hmm-migrate-to-markdown org-file target)
          (should (string-prefix-p
                   "<!-- -*- mode: emacs-hmm-markdown; -*- -->"
                   (emacs-hmm-markdown-test--contents target)))
          (let ((large-file-warning-threshold nil))
            (setq source (find-file-noselect target))
            (setq view (emacs-hmm-view source t)))
          (with-current-buffer view
            (should emacs-hmm--tree)
            (should (equal "Root detail."
                           (gethash '("Root") emacs-hmm--details)))
            (should (equal '("one" "two")
                           (gethash '("Root" "Alpha") emacs-hmm--tags)))
            (should (gethash '("Root" "Alpha") emacs-hmm--bookmarks))
            (should (member '("Root" "Beta")
                            (gethash '("Root" "Alpha")
                                     emacs-hmm--links)))
            (should (string-match-p "Root" (buffer-string)))))
      (when (buffer-live-p view) (kill-buffer view))
      (when (buffer-live-p source) (kill-buffer source))
      (delete-directory dir t))))

(ert-deftest emacs-hmm-markdown-editing-metadata-in-place ()
  (let* ((dir (make-temp-file "emacs-hmm-md-edit-" t))
         (file (expand-file-name "map.md" dir))
         (emacs-hmm-view-auto-expand-child nil)
         (source nil)
         (view nil))
    (emacs-hmm-markdown-test--write
     file
     (concat
      "<!-- -*- mode: emacs-hmm-markdown; -*- -->\n"
      "# Root\n\n<!-- emacs-hmm\n:ID: r\n:END: -->\n\nRoot body.\n"
      "## Alpha\n\n<!-- emacs-hmm\n:ID: a\n:TAGS: old\n:END: -->\n\nAlpha body.\n"
      "## Beta\n\n<!-- emacs-hmm\n:ID: b\n:END: -->\n"))
    (unwind-protect
        (progn
          (setq source (find-file-noselect file)
                view (emacs-hmm-view source t))
          (with-current-buffer view
            (emacs-hmm-view--goto-path '(root 0))
            (emacs-hmm-tag-node "new")
            (emacs-hmm--set-detail file '("Root" "Alpha") "Updated body.")
            (emacs-hmm--add-link file '("Root" "Alpha") '("Root" "Beta"))
            (emacs-hmm-view-bookmark-node)
            (emacs-hmm-view-add-child "Child")
            (should (equal '(root 0 0) emacs-hmm-view--active)))
          (let ((text (emacs-hmm-markdown-test--contents file)))
            (should (string-match-p ":TAGS: old new" text))
            (should (string-match-p "Updated body\\." text))
            (should-not (string-match-p "Alpha body\\." text))
            (should (string-match-p ":LINKS: \\[\\[id:b\\]\\]" text))
            (should (string-match-p ":LINKS: \\[\\[id:a\\]\\]" text))
            (should (string-match-p ":BOOKMARK: t" text))
            (should (string-match-p "### Child" text))
            (should (string-match-p
                     ":ID: [0-9a-f]\\{8\\}-[0-9a-f]\\{4\\}-4[0-9a-f]\\{3\\}-[89ab][0-9a-f]\\{3\\}-[0-9a-f]\\{12\\}"
                     (substring text (string-match "### Child" text))))))
      (when (buffer-live-p view) (kill-buffer view))
      (when (buffer-live-p source) (kill-buffer source))
      (delete-directory dir t))))

(ert-deftest emacs-hmm-markdown-visiting-cookie-and-point-focus ()
  (let* ((dir (make-temp-file "emacs-hmm-md-visit-" t))
         (file (expand-file-name "map.md" dir))
         (source nil)
         (view nil))
    (emacs-hmm-markdown-test--write
     file
     (concat
      "<!-- -*- mode: emacs-hmm-markdown; -*- -->\n"
      "# Root\n\n<!-- emacs-hmm\n:ID: r\n:END: -->\n\n"
      "## Alpha\n\n<!-- emacs-hmm\n:ID: a\n:END: -->\n\n"
      "### A1\n\n<!-- emacs-hmm\n:ID: a1\n:END: -->\n\nA1 body.\n"
      "## Beta\n\n<!-- emacs-hmm\n:ID: b\n:END: -->\n\n"
      "### B1\n\n<!-- emacs-hmm\n:ID: b1\n:END: -->\n"))
    (unwind-protect
        (progn
          (setq source (find-file-noselect file))
          (with-current-buffer source
            (goto-char (point-min))
            (search-forward "A1 body.")
            (beginning-of-line))
          (setq view (emacs-hmm-view source t))
          (with-current-buffer view
            (should (equal '(root 0 0) emacs-hmm-view--active))
            (should (equal '(root 0 0) emacs-hmm-view--focus-canonical)))
          (kill-buffer view)
          (setq view nil)
          (let ((visit (find-file file)))
            (should (derived-mode-p 'emacs-hmm-view-mode))
            (kill-buffer visit)))
      (when (buffer-live-p view) (kill-buffer view))
      (when (buffer-live-p source) (kill-buffer source))
      (delete-directory dir t))))

(ert-deftest emacs-hmm-markdown-moves-active-subtree ()
  (let* ((dir (make-temp-file "emacs-hmm-md-move-" t))
         (file (expand-file-name "map.md" dir))
         (source nil)
         (view nil))
    (emacs-hmm-markdown-test--write
     file
     (concat
      "<!-- -*- mode: emacs-hmm-markdown; -*- -->\n"
      "# Root\n\n<!-- emacs-hmm\n:ID: root\n:END: -->\n\n"
      "## Alpha\n\n"
      "<!-- emacs-hmm\n:ID: alpha\n:TAGS: foo\n:END: -->\n\n"
      "Alpha body.\n\n"
      "```sh\n# not a heading\necho hi\n```\n\n"
      "### A1\n\n<!-- emacs-hmm\n:ID: a1\n:END: -->\n\nA1 body.\n\n"
      "## Beta\n\n<!-- emacs-hmm\n:ID: beta\n:END: -->\n"))
    (unwind-protect
        (progn
          (setq source (find-file-noselect file)
                view (emacs-hmm-view source t))
          (with-current-buffer view
            (emacs-hmm-view--goto-path '(root 0))
            (let ((emacs-hmm-move-confirm nil))
              (cl-letf (((symbol-function 'completing-read)
                         (lambda (&rest _) "Root › Beta")))
                (emacs-hmm-view-move-marked-nodes))))
          (let ((text (emacs-hmm-markdown-test--contents file)))
            (should (string-match-p "^## Beta$" text))
            (should (string-match-p "^### Alpha$" text))
            (should (string-match-p "^#### A1$" text))
            (should (string-match-p
                     "```sh\n# not a heading\necho hi\n```" text)))
          (let* ((tree (progn (emacs-hmm-save-pending-buffers) (emacs-hmm-parse-file file)))
                 (beta (car (emacs-hmm-node-children tree)))
                 (alpha (car (emacs-hmm-node-children beta)))
                 (a1 (car (emacs-hmm-node-children alpha))))
            (should (equal "Beta" (emacs-hmm-node-label beta)))
            (should (equal "Alpha" (emacs-hmm-node-label alpha)))
            (should (equal "A1" (emacs-hmm-node-label a1)))
            (should (equal "alpha" (emacs-hmm-node-id alpha)))
            (should (equal '("foo") (emacs-hmm-node-tags alpha)))
            (should (equal "Alpha body.\n\n```sh\n# not a heading\necho hi\n```"
                           (emacs-hmm-node-detail alpha)))))
      (when (buffer-live-p view) (kill-buffer view))
      (when (buffer-live-p source) (kill-buffer source))
      (delete-directory dir t))))

(ert-deftest emacs-hmm-markdown-duplicate-labels-edit-second ()
  (let* ((dir (make-temp-file "emacs-hmm-md-dupe-" t))
         (file (expand-file-name "map.md" dir))
         (source nil)
         (view nil))
    (emacs-hmm-markdown-test--write
     file
     (concat
      "<!-- -*- mode: emacs-hmm-markdown; -*- -->\n"
      "# Root\n\n<!-- emacs-hmm\n:ID: root\n:END: -->\n\n"
      "## Same\n\n<!-- emacs-hmm\n:ID: one\n:END: -->\n\nFirst.\n\n"
      "## Same\n\n<!-- emacs-hmm\n:ID: two\n:END: -->\n\nSecond.\n"))
    (unwind-protect
        (progn
          (setq source (find-file-noselect file)
                view (emacs-hmm-view source t))
          (with-current-buffer view
            (emacs-hmm-view--goto-path '(root 1))
            (emacs-hmm-view-rename-node "Other"))
          (let* ((tree (progn (emacs-hmm-save-pending-buffers) (emacs-hmm-parse-file file)))
                 (children (emacs-hmm-node-children tree)))
            (should (equal '("Same" "Other")
                           (mapcar #'emacs-hmm-node-label children)))
            (should (equal "one" (emacs-hmm-node-id (car children))))
            (should (equal "two" (emacs-hmm-node-id (cadr children))))))
      (when (buffer-live-p view) (kill-buffer view))
      (when (buffer-live-p source) (kill-buffer source))
      (delete-directory dir t))))

(ert-deftest emacs-hmm-migration-edge-cases ()
  (let* ((dir (make-temp-file "emacs-hmm-migrate-edge-" t))
         (org-file (expand-file-name "map.org" dir))
         (md-file (expand-file-name "map.md" dir))
         (back-org (expand-file-name "back.org" dir))
         (md-source (expand-file-name "source.md" dir))
         (org-target (expand-file-name "target.org" dir))
         (org-text
          (concat
           "# -*- mode: emacs-hmm-org; -*-\n"
           "* Root\n:PROPERTIES:\n:ID: root-id\n:END:\nRoot body.\n"
           "** Alpha :foo_bar:\n:PROPERTIES:\n:ID: alpha-id\n"
           ":LINKS: [[id:beta-id]] [[id:missing-id]]\n:END:\n"
           "Alpha line\n * fake heading\n# markdown-like heading\n"
           "** Beta\n:PROPERTIES:\n:ID: beta-id\n:END:\n")))
    (unwind-protect
        (progn
          (emacs-hmm-markdown-test--write org-file org-text)
          (emacs-hmm-migrate-to-markdown org-file md-file)
          (let* ((text (emacs-hmm-markdown-test--contents md-file))
                 (tree (progn (emacs-hmm-save-pending-buffers) (emacs-hmm-parse-file md-file)))
                 (alpha (car (emacs-hmm-node-children tree)))
                 (beta (cadr (emacs-hmm-node-children tree))))
            (should (string-match-p "\\\\# markdown-like heading" text))
            (should-not (string-match-p "missing-id" text))
            (should (equal "Alpha line\n* fake heading\n# markdown-like heading"
                           (emacs-hmm-node-detail alpha)))
            (should (equal (list (emacs-hmm-node-id beta))
                           (emacs-hmm-node-links alpha))))
          (emacs-hmm-migrate-to-org md-file back-org)
          (let* ((tree (progn (emacs-hmm-save-pending-buffers) (emacs-hmm-parse-file back-org)))
                 (alpha (car (emacs-hmm-node-children tree)))
                 (beta (cadr (emacs-hmm-node-children tree))))
            (should (equal "Alpha line\n* fake heading\n# markdown-like heading"
                           (emacs-hmm-node-detail alpha)))
            (should (equal '("foo_bar") (emacs-hmm-node-tags alpha)))
            (should (equal (list (emacs-hmm-node-id beta))
                           (emacs-hmm-node-links alpha))))
          ;; Same source and target is refused and leaves the file untouched.
          (let ((before (emacs-hmm-markdown-test--contents org-file)))
            (should-error (emacs-hmm-migrate-to-markdown org-file org-file)
                          :type 'user-error)
            (should-error (emacs-hmm-migrate-to-org org-file org-file)
                          :type 'user-error)
            (should (equal before
                           (emacs-hmm-markdown-test--contents org-file))))
          ;; Markdown special tags and dangling links migrate safely.
          (emacs-hmm-markdown-test--write
           md-source
           (concat
            "<!-- -*- mode: emacs-hmm-markdown; -*- -->\n"
            "# Root\n\n<!-- emacs-hmm\n:ID: r\n:END: -->\n\n"
            "## Alpha\n\n<!-- emacs-hmm\n:ID: a\n:TAGS: foo-bar x\n"
            ":LINKS: [[id:b]] [[id:nope]]\n:END: -->\n\n"
            "## Beta\n\n<!-- emacs-hmm\n:ID: b\n:END: -->\n"))
          (emacs-hmm-migrate-to-org md-source org-target)
          (let* ((text (emacs-hmm-markdown-test--contents org-target))
                 (tree (progn (emacs-hmm-save-pending-buffers) (emacs-hmm-parse-file org-target)))
                 (alpha (car (emacs-hmm-node-children tree))))
            (should-not (string-match-p "nope" text))
            (should (equal '("foo_bar" "x") (emacs-hmm-node-tags alpha)))
            (should (= 1 (length (emacs-hmm-node-links alpha))))))
      (delete-directory dir t))))

(provide 'emacs-hmm-markdown-test)
;;; emacs-hmm-markdown-test.el ends here
