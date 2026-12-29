;;; mindmapper-markdown-test.el --- Tests for Markdown mind maps -*- lexical-binding: t; -*-

;;; Commentary:

;; Run with:  make test

;;; Code:

(require 'ert)
(require 'mindmapper)

(defun mindmapper-markdown-test--write (file text)
  "Write TEXT to FILE silently."
  (write-region text nil file nil 'silent))

(defun mindmapper-markdown-test--contents (file)
  "Return FILE's contents as a string."
  (with-temp-buffer
    (insert-file-contents file)
    (buffer-string)))

(ert-deftest mindmapper-markdown-parse-and-metadata ()
  (let* ((dir (make-temp-file "mindmapper-md-parse-" t))
         (file (expand-file-name "map.md" dir)))
    (unwind-protect
        (progn
          (mindmapper-markdown-test--write
           file
           (concat
            "<!-- -*- mode: mindmapper-markdown; -*- -->\n"
            "# Root\n\n"
            "<!-- mindmapper\n:ID: root-id\n:END: -->\n\n"
            "Root detail.\n"
            "## Alpha\n\n"
            "<!-- mindmapper\n:ID: alpha-id\n:TAGS: one two\n"
            ":LINKS: [[id:beta-id]]\n:BOOKMARK: t\n:END: -->\n\n"
            "Alpha line 1.\nAlpha line 2.\n"
            "## Beta\n\n"
            "<!-- mindmapper\n:ID: beta-id\n:END: -->\n"))
          (let* ((tree (mindmapper-parse-file file))
                 (alpha (car (mindmapper-node-children tree)))
                 (beta (cadr (mindmapper-node-children tree))))
            (should (equal "Root" (mindmapper-node-label tree)))
            (should (equal "Root detail." (mindmapper-node-detail tree)))
            (should (equal "Alpha line 1.\nAlpha line 2."
                           (mindmapper-node-detail alpha)))
            (should (equal '("one" "two") (mindmapper-node-tags alpha)))
            (should (equal "alpha-id" (mindmapper-node-id alpha)))
            (should (equal '("beta-id") (mindmapper-node-links alpha)))
            (should (mindmapper-node-bookmark alpha))
            (should (equal "beta-id" (mindmapper-node-id beta))))
          (let ((annotations (mindmapper--org-tree-annotations file)))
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

(ert-deftest mindmapper-markdown-rejects-multiple-roots ()
  (should-error
   (mindmapper-parse-string "# One\nbody\n# Two\nbody\n")
   :type 'user-error))

(ert-deftest mindmapper-markdown-code-fence-not-heading ()
  (let ((tree (mindmapper-parse-string
               (concat "# Root\n\nBody.\n```sh\n# not a heading\n```\n\n"
                       "## Child\n\nChild body.\n"))))
    (should (= 1 (length (mindmapper-node-children tree))))
    (should (equal "Child"
                   (mindmapper-node-label
                    (car (mindmapper-node-children tree)))))))

(ert-deftest mindmapper-markdown-migrates-org-and-views ()
  (let* ((dir (make-temp-file "mindmapper-md-migrate-" t))
         (org-file (expand-file-name "map.org" dir))
         (target (expand-file-name "map.md" dir))
         (source nil)
         (view nil))
    (unwind-protect
        (progn
          (mindmapper-markdown-test--write
           org-file
           (concat
            "# -*- mode: mindmapper-org; -*-\n"
            "* Root\n:PROPERTIES:\n:ID: root-id\n:END:\nRoot detail.\n"
            "** Alpha :one:two:\n:PROPERTIES:\n:ID: alpha-id\n"
            ":LINKS: [[id:beta-id]]\n:BOOKMARK: t\n:END:\nAlpha detail.\n"
            "** Beta\n:PROPERTIES:\n:ID: beta-id\n:END:\n"))
          (mindmapper-migrate-to-markdown org-file target)
          (should (string-prefix-p
                   "<!-- -*- mode: mindmapper-markdown; -*- -->"
                   (mindmapper-markdown-test--contents target)))
          (let ((large-file-warning-threshold nil))
            (setq source (find-file-noselect target))
            (setq view (mindmapper-view source t)))
          (with-current-buffer view
            (should mindmapper--tree)
            (should (equal "Root detail."
                           (gethash '("Root") mindmapper--details)))
            (should (equal '("one" "two")
                           (gethash '("Root" "Alpha") mindmapper--tags)))
            (should (gethash '("Root" "Alpha") mindmapper--bookmarks))
            (should (member '("Root" "Beta")
                            (gethash '("Root" "Alpha")
                                     mindmapper--links)))
            (should (string-match-p "Root" (buffer-string)))))
      (when (buffer-live-p view) (kill-buffer view))
      (when (buffer-live-p source) (kill-buffer source))
      (delete-directory dir t))))

(ert-deftest mindmapper-markdown-editing-metadata-in-place ()
  (let* ((dir (make-temp-file "mindmapper-md-edit-" t))
         (file (expand-file-name "map.md" dir))
         (mindmapper-view-auto-expand-child nil)
         (source nil)
         (view nil))
    (mindmapper-markdown-test--write
     file
     (concat
      "<!-- -*- mode: mindmapper-markdown; -*- -->\n"
      "# Root\n\n<!-- mindmapper\n:ID: r\n:END: -->\n\nRoot body.\n"
      "## Alpha\n\n<!-- mindmapper\n:ID: a\n:TAGS: old\n:END: -->\n\nAlpha body.\n"
      "## Beta\n\n<!-- mindmapper\n:ID: b\n:END: -->\n"))
    (unwind-protect
        (progn
          (setq source (find-file-noselect file)
                view (mindmapper-view source t))
          (with-current-buffer view
            (mindmapper-view--goto-path '(root 0))
            (mindmapper-tag-node "new")
            (mindmapper--set-detail file '("Root" "Alpha") "Updated body.")
            (mindmapper--add-link file '("Root" "Alpha") '("Root" "Beta"))
            (mindmapper-view-bookmark-node)
            (mindmapper-view-add-child "Child")
            (should (equal '(root 0 0) mindmapper-view--active)))
          (let ((text (mindmapper-markdown-test--contents file)))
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

(ert-deftest mindmapper-markdown-visiting-cookie-and-point-focus ()
  (let* ((dir (make-temp-file "mindmapper-md-visit-" t))
         (file (expand-file-name "map.md" dir))
         (source nil)
         (view nil))
    (mindmapper-markdown-test--write
     file
     (concat
      "<!-- -*- mode: mindmapper-markdown; -*- -->\n"
      "# Root\n\n<!-- mindmapper\n:ID: r\n:END: -->\n\n"
      "## Alpha\n\n<!-- mindmapper\n:ID: a\n:END: -->\n\n"
      "### A1\n\n<!-- mindmapper\n:ID: a1\n:END: -->\n\nA1 body.\n"
      "## Beta\n\n<!-- mindmapper\n:ID: b\n:END: -->\n\n"
      "### B1\n\n<!-- mindmapper\n:ID: b1\n:END: -->\n"))
    (unwind-protect
        (progn
          (setq source (find-file-noselect file))
          (with-current-buffer source
            (goto-char (point-min))
            (search-forward "A1 body.")
            (beginning-of-line))
          (setq view (mindmapper-view source t))
          (with-current-buffer view
            (should (equal '(root 0 0) mindmapper-view--active))
            (should (equal '(root 0 0) mindmapper-view--focus-canonical)))
          (kill-buffer view)
          (setq view nil)
          (let ((visit (find-file file)))
            (should (derived-mode-p 'mindmapper-view-mode))
            (kill-buffer visit)))
      (when (buffer-live-p view) (kill-buffer view))
      (when (buffer-live-p source) (kill-buffer source))
      (delete-directory dir t))))

(ert-deftest mindmapper-markdown-moves-active-subtree ()
  (let* ((dir (make-temp-file "mindmapper-md-move-" t))
         (file (expand-file-name "map.md" dir))
         (source nil)
         (view nil))
    (mindmapper-markdown-test--write
     file
     (concat
      "<!-- -*- mode: mindmapper-markdown; -*- -->\n"
      "# Root\n\n<!-- mindmapper\n:ID: root\n:END: -->\n\n"
      "## Alpha\n\n"
      "<!-- mindmapper\n:ID: alpha\n:TAGS: foo\n:END: -->\n\n"
      "Alpha body.\n\n"
      "```sh\n# not a heading\necho hi\n```\n\n"
      "### A1\n\n<!-- mindmapper\n:ID: a1\n:END: -->\n\nA1 body.\n\n"
      "## Beta\n\n<!-- mindmapper\n:ID: beta\n:END: -->\n"))
    (unwind-protect
        (progn
          (setq source (find-file-noselect file)
                view (mindmapper-view source t))
          (with-current-buffer view
            (mindmapper-view--goto-path '(root 0))
            (let ((mindmapper-move-confirm nil))
              (cl-letf (((symbol-function 'completing-read)
                         (lambda (&rest _) "Root › Beta")))
                (mindmapper-view-move-marked-nodes))))
          (let ((text (mindmapper-markdown-test--contents file)))
            (should (string-match-p "^## Beta$" text))
            (should (string-match-p "^### Alpha$" text))
            (should (string-match-p "^#### A1$" text))
            (should (string-match-p
                     "```sh\n# not a heading\necho hi\n```" text)))
          (let* ((tree (mindmapper-parse-file file))
                 (beta (car (mindmapper-node-children tree)))
                 (alpha (car (mindmapper-node-children beta)))
                 (a1 (car (mindmapper-node-children alpha))))
            (should (equal "Beta" (mindmapper-node-label beta)))
            (should (equal "Alpha" (mindmapper-node-label alpha)))
            (should (equal "A1" (mindmapper-node-label a1)))
            (should (equal "alpha" (mindmapper-node-id alpha)))
            (should (equal '("foo") (mindmapper-node-tags alpha)))
            (should (equal "Alpha body.\n\n```sh\n# not a heading\necho hi\n```"
                           (mindmapper-node-detail alpha)))))
      (when (buffer-live-p view) (kill-buffer view))
      (when (buffer-live-p source) (kill-buffer source))
      (delete-directory dir t))))

(ert-deftest mindmapper-markdown-duplicate-labels-edit-second ()
  (let* ((dir (make-temp-file "mindmapper-md-dupe-" t))
         (file (expand-file-name "map.md" dir))
         (source nil)
         (view nil))
    (mindmapper-markdown-test--write
     file
     (concat
      "<!-- -*- mode: mindmapper-markdown; -*- -->\n"
      "# Root\n\n<!-- mindmapper\n:ID: root\n:END: -->\n\n"
      "## Same\n\n<!-- mindmapper\n:ID: one\n:END: -->\n\nFirst.\n\n"
      "## Same\n\n<!-- mindmapper\n:ID: two\n:END: -->\n\nSecond.\n"))
    (unwind-protect
        (progn
          (setq source (find-file-noselect file)
                view (mindmapper-view source t))
          (with-current-buffer view
            (mindmapper-view--goto-path '(root 1))
            (mindmapper-view-rename-node "Other"))
          (let* ((tree (mindmapper-parse-file file))
                 (children (mindmapper-node-children tree)))
            (should (equal '("Same" "Other")
                           (mapcar #'mindmapper-node-label children)))
            (should (equal "one" (mindmapper-node-id (car children))))
            (should (equal "two" (mindmapper-node-id (cadr children))))))
      (when (buffer-live-p view) (kill-buffer view))
      (when (buffer-live-p source) (kill-buffer source))
      (delete-directory dir t))))

(ert-deftest mindmapper-migration-edge-cases ()
  (let* ((dir (make-temp-file "mindmapper-migrate-edge-" t))
         (org-file (expand-file-name "map.org" dir))
         (md-file (expand-file-name "map.md" dir))
         (back-org (expand-file-name "back.org" dir))
         (md-source (expand-file-name "source.md" dir))
         (org-target (expand-file-name "target.org" dir))
         (org-text
          (concat
           "# -*- mode: mindmapper-org; -*-\n"
           "* Root\n:PROPERTIES:\n:ID: root-id\n:END:\nRoot body.\n"
           "** Alpha :foo_bar:\n:PROPERTIES:\n:ID: alpha-id\n"
           ":LINKS: [[id:beta-id]] [[id:missing-id]]\n:END:\n"
           "Alpha line\n * fake heading\n# markdown-like heading\n"
           "** Beta\n:PROPERTIES:\n:ID: beta-id\n:END:\n")))
    (unwind-protect
        (progn
          (mindmapper-markdown-test--write org-file org-text)
          (mindmapper-migrate-to-markdown org-file md-file)
          (let* ((text (mindmapper-markdown-test--contents md-file))
                 (tree (mindmapper-parse-file md-file))
                 (alpha (car (mindmapper-node-children tree)))
                 (beta (cadr (mindmapper-node-children tree))))
            (should (string-match-p "\\\\# markdown-like heading" text))
            (should-not (string-match-p "missing-id" text))
            (should (equal "Alpha line\n* fake heading\n# markdown-like heading"
                           (mindmapper-node-detail alpha)))
            (should (equal (list (mindmapper-node-id beta))
                           (mindmapper-node-links alpha))))
          (mindmapper-migrate-to-org md-file back-org)
          (let* ((tree (mindmapper-parse-file back-org))
                 (alpha (car (mindmapper-node-children tree)))
                 (beta (cadr (mindmapper-node-children tree))))
            (should (equal "Alpha line\n* fake heading\n# markdown-like heading"
                           (mindmapper-node-detail alpha)))
            (should (equal '("foo_bar") (mindmapper-node-tags alpha)))
            (should (equal (list (mindmapper-node-id beta))
                           (mindmapper-node-links alpha))))
          ;; Same source and target is refused and leaves the file untouched.
          (let ((before (mindmapper-markdown-test--contents org-file)))
            (should-error (mindmapper-migrate-to-markdown org-file org-file)
                          :type 'user-error)
            (should-error (mindmapper-migrate-to-org org-file org-file)
                          :type 'user-error)
            (should (equal before
                           (mindmapper-markdown-test--contents org-file))))
          ;; Markdown special tags and dangling links migrate safely.
          (mindmapper-markdown-test--write
           md-source
           (concat
            "<!-- -*- mode: mindmapper-markdown; -*- -->\n"
            "# Root\n\n<!-- mindmapper\n:ID: r\n:END: -->\n\n"
            "## Alpha\n\n<!-- mindmapper\n:ID: a\n:TAGS: foo-bar x\n"
            ":LINKS: [[id:b]] [[id:nope]]\n:END: -->\n\n"
            "## Beta\n\n<!-- mindmapper\n:ID: b\n:END: -->\n"))
          (mindmapper-migrate-to-org md-source org-target)
          (let* ((text (mindmapper-markdown-test--contents org-target))
                 (tree (mindmapper-parse-file org-target))
                 (alpha (car (mindmapper-node-children tree))))
            (should-not (string-match-p "nope" text))
            (should (equal '("foo_bar" "x") (mindmapper-node-tags alpha)))
            (should (= 1 (length (mindmapper-node-links alpha))))))
      (delete-directory dir t))))

(provide 'mindmapper-markdown-test)
;;; mindmapper-markdown-test.el ends here
