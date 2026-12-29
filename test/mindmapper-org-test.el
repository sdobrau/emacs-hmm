;;; mindmapper-org-test.el --- Tests for Org-format mind maps -*- lexical-binding: t; -*-

;;; Commentary:

;; Run with:  make test

;;; Code:

(require 'ert)
(require 'mindmapper)

(defun mindmapper-org-test--write (file text)
  "Write TEXT to FILE silently."
  (write-region text nil file nil 'silent))

(defun mindmapper-org-test--contents (file)
  "Return FILE's contents as a string."
  (with-temp-buffer
    (insert-file-contents file)
    (buffer-string)))

(ert-deftest mindmapper-org-parse-structure-details-tags-links ()
  (let* ((dir (make-temp-file "mindmapper-org-parse-" t))
         (file (expand-file-name "map.org" dir)))
    (unwind-protect
        (progn
          (mindmapper-org-test--write
           file
           (concat
            "# -*- mode: mindmapper-org; -*-\n"
            "* Root\n"
            ":PROPERTIES:\n:ID: root-id\n:END:\n"
            "Root detail.\n"
            "** Alpha :one:two:\n"
            ":PROPERTIES:\n:ID: alpha-id\n:LINKS: [[id:beta-id]]\n"
            ":BOOKMARK: t\n:END:\n"
            "Alpha line 1.\nAlpha line 2.\n"
            "** Beta\n"
            ":PROPERTIES:\n:ID: beta-id\n:END:\n"))
          (let* ((tree (mindmapper-parse-file file))
                 (alpha (car (mindmapper-node-children tree)))
                 (beta (cadr (mindmapper-node-children tree))))
            (should (equal "Root" (mindmapper-node-label tree)))
            (should (equal "Root detail." (mindmapper-node-detail tree)))
            (should (equal '("one" "two") (mindmapper-node-tags alpha)))
            (should (equal "Alpha line 1.\nAlpha line 2."
                           (mindmapper-node-detail alpha)))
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

(ert-deftest mindmapper-org-rejects-multiple-roots ()
  (should-error
   (mindmapper-parse-string "* One\nbody\n* Two\nbody\n")
   :type 'user-error))

(ert-deftest mindmapper-org-editing-creates-org-properties ()
  (let* ((dir (make-temp-file "mindmapper-org-edit-" t))
         (file (expand-file-name "map.org" dir))
         (mindmapper-view-auto-expand-child nil)
         (source nil)
         (view nil))
    (mindmapper-org-test--write
     file
     (concat
      "* Root\n:PROPERTIES:\n:ID: root-id\n:END:\n"
      "Root body.\n"
      "** Alpha :old:\n:PROPERTIES:\n:ID: alpha-id\n:END:\n"
      "Alpha body.\n"
      "** Beta\n:PROPERTIES:\n:ID: beta-id\n:END:\n"))
    (unwind-protect
        (progn
          (setq source (find-file-noselect file)
                view (mindmapper-view source t))
          (with-current-buffer view
            (mindmapper-view--goto-path '(root 0))
            (mindmapper-tag-node "new")
            (mindmapper--set-detail file '("Root" "Alpha") "Updated body.")
            (mindmapper--add-link file '("Root" "Alpha") '("Root" "Beta"))
            (mindmapper-view-add-child "Child")
            (should (equal '(root 0 0) mindmapper-view--active)))
          (let ((text (mindmapper-org-test--contents file)))
            (should (string-match-p "\\*\\* Alpha :old:new:" text))
            (should (string-match-p "Updated body\\." text))
            (should-not (string-match-p "Alpha body\\." text))
            (should (string-match-p
                     ":LINKS: \\[\\[id:beta-id\\]\\]" text))
            (should (string-match-p
                     ":LINKS: \\[\\[id:alpha-id\\]\\]" text))
            (should (string-match-p "\\*\\*\\* Child" text))
            (should (string-match-p
                     ":ID: [0-9a-f]\\{8\\}-[0-9a-f]\\{4\\}-4[0-9a-f]\\{3\\}-[89ab][0-9a-f]\\{3\\}-[0-9a-f]\\{12\\}"
                     (substring text (string-match "\\*\\*\\* Child" text))))))
      (when (buffer-live-p view) (kill-buffer view))
      (when (buffer-live-p source) (kill-buffer source))
      (delete-directory dir t))))

(ert-deftest mindmapper-org-visiting-cookie-opens-view ()
  (let* ((dir (make-temp-file "mindmapper-org-visit-" t))
         (file (expand-file-name "map.org" dir))
         (view nil))
    (mindmapper-org-test--write
     file "# -*- mode: mindmapper-org; -*-\n* Root\n:PROPERTIES:\n:ID: r\n:END:\nBody.\n")
    (unwind-protect
        (progn
          (setq view (find-file file))
          (should (derived-mode-p 'mindmapper-view-mode))
          (should (string-match-p "Root" (buffer-string))))
      (when (buffer-live-p view) (kill-buffer view))
      (when-let* ((source (find-buffer-visiting file)))
        (kill-buffer source))
      (delete-directory dir t))))

(ert-deftest mindmapper-org-view-starts-focused-at-point-heading ()
  (let* ((dir (make-temp-file "mindmapper-org-focus-" t))
         (file (expand-file-name "map.org" dir))
         (source nil)
         (view nil))
    (mindmapper-org-test--write
     file
     (concat
      "# -*- mode: mindmapper-org; -*-\n"
      "* Root\n:PROPERTIES:\n:ID: r\n:END:\n"
      "** Alpha\n:PROPERTIES:\n:ID: a\n:END:\n"
      "*** A1\n:PROPERTIES:\n:ID: a1\n:END:\n"
      "A1 body line.\n"
      "*** A2\n:PROPERTIES:\n:ID: a2\n:END:\n"
      "** Beta\n:PROPERTIES:\n:ID: b\n:END:\n"
      "*** B1\n:PROPERTIES:\n:ID: b1\n:END:\n"))
    (unwind-protect
        (progn
          (setq source (find-file-noselect file))
          (with-current-buffer source
            (goto-char (point-min))
            (search-forward "A1 body line.")
            (beginning-of-line))
          (setq view (mindmapper-view source t))
          (with-current-buffer view
            (should (equal '(root 0 0) mindmapper-view--active))
            (should (equal '(root 0 0) mindmapper-view--focus-canonical))
            (should-not (gethash '(root) mindmapper--collapsed))
            (should-not (gethash '(root 0) mindmapper--collapsed))
            (should (gethash '(root 1) mindmapper--collapsed))
            (should (string-match-p "A1" (buffer-string)))))
      (when (buffer-live-p view) (kill-buffer view))
      (when (buffer-live-p source) (kill-buffer source))
      (delete-directory dir t))))

(ert-deftest mindmapper-org-switching-to-view-syncs-source-heading ()
  (let* ((dir (make-temp-file "mindmapper-org-sync-" t))
         (file (expand-file-name "map.org" dir))
         (source nil)
         (view nil))
    (mindmapper-org-test--write
     file
     (concat
      "# -*- mode: mindmapper-org; -*-\n"
      "* Root\n:PROPERTIES:\n:ID: r\n:END:\n"
      "** Alpha\n:PROPERTIES:\n:ID: a\n:END:\n"
      "*** A1\n:PROPERTIES:\n:ID: a1\n:END:\n"
      "A1 body.\n"
      "** Beta\n:PROPERTIES:\n:ID: b\n:END:\n"))
    (unwind-protect
        (progn
          (setq source (find-file-noselect file))
          (with-current-buffer source
            (goto-char (point-min)))
          (setq view (mindmapper-view source t))
          (with-current-buffer view
            (should (equal '(root) mindmapper-view--active)))
          (with-current-buffer source
            (goto-char (point-min))
            (search-forward "A1 body.")
            (beginning-of-line))
          (with-current-buffer view
            (run-hooks 'post-command-hook)
            (should (equal '(root 0 0) mindmapper-view--active))
            (should (equal '(root 0 0) mindmapper-view--focus-canonical))
            (should-not (gethash '(root 0) mindmapper--collapsed))
            (should (string-match-p "A1" (buffer-string)))))
      (when (buffer-live-p view) (kill-buffer view))
      (when (buffer-live-p source) (kill-buffer source))
      (delete-directory dir t))))

(ert-deftest mindmapper-org-autosave-on-switch ()
  (let* ((dir (make-temp-file "mindmapper-org-autosave-" t))
         (file (expand-file-name "map.org" dir))
         (source nil)
         (view nil))
    (mindmapper-org-test--write
     file
     (concat "* Root\n:PROPERTIES:\n:ID: r\n:END:\n"
             "** Alpha\n:PROPERTIES:\n:ID: a\n:END:\n"))
    (unwind-protect
        (progn
          (setq source (find-file-noselect file))
          (with-current-buffer source
            (goto-char (point-max))
            (insert "** Beta\n:PROPERTIES:\n:ID: b\n:END:\n"))
          (should (buffer-modified-p source))
          (setq view (mindmapper-view source t))
          (should-not (buffer-modified-p source))
          (should (string-match-p "\\*\\* Beta"
                                  (mindmapper-org-test--contents file)))
          (kill-buffer view)
          (setq view nil)
          (with-current-buffer source
            (goto-char (point-max))
            (insert "** Gamma\n:PROPERTIES:\n:ID: g\n:END:\n"))
          (let ((mindmapper-view-autosave-on-switch nil))
            (setq view (mindmapper-view source t)))
          (should (buffer-modified-p source))
          (should-not (string-match-p "\\*\\* Gamma"
                                      (mindmapper-org-test--contents file))))
      (when (buffer-live-p view) (kill-buffer view))
      (when (buffer-live-p source) (kill-buffer source))
      (delete-directory dir t))))

(ert-deftest mindmapper-org-source-and-view-share-one-window ()
  (let* ((dir (make-temp-file "mindmapper-org-window-" t))
         (file (expand-file-name "map.org" dir))
         (source nil)
         (view nil))
    (mindmapper-org-test--write
     file
     (concat "* Root\n:PROPERTIES:\n:ID: r\n:END:\n"
             "** Alpha\n:PROPERTIES:\n:ID: a\n:END:\n"))
    (unwind-protect
        (progn
          (delete-other-windows)
          (setq source (find-file-noselect file))
          (switch-to-buffer source)
          (let ((window (selected-window))
                (count (length (window-list))))
            (setq view (mindmapper-view source))
            (should (eq (selected-window) window))
            (should (eq (window-buffer window) view))
            (should (= (length (window-list)) count))
            (mindmapper-view-source)
            (should (eq (selected-window) window))
            (should (eq (window-buffer window) source))
            (should (eq (current-buffer) source))
            (should (= (length (window-list)) count))))
      (when (buffer-live-p view) (kill-buffer view))
      (when (buffer-live-p source) (kill-buffer source))
      (delete-directory dir t))))

(provide 'mindmapper-org-test)
;;; mindmapper-org-test.el ends here
