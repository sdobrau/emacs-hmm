;;; emacs-hmm-org-test.el --- Tests for Org-format mind maps -*- lexical-binding: t; -*-

;;; Commentary:

;; Run with:  make test

;;; Code:

(require 'ert)
(require 'emacs-hmm)

(defun emacs-hmm-org-test--write (file text)
  "Write TEXT to FILE silently."
  (write-region text nil file nil 'silent))

(defun emacs-hmm-org-test--contents (file)
  "Return FILE's contents as a string."
  (with-temp-buffer
    (progn (emacs-hmm-save-pending-buffers) (insert-file-contents file))
    (buffer-string)))

(ert-deftest emacs-hmm-org-parse-structure-details-tags-links ()
  (let* ((dir (make-temp-file "emacs-hmm-org-parse-" t))
         (file (expand-file-name "map.org" dir)))
    (unwind-protect
        (progn
          (emacs-hmm-org-test--write
           file
           (concat
            "# -*- mode: emacs-hmm-org; -*-\n"
            "* Root\n"
            ":PROPERTIES:\n:ID: root-id\n:END:\n"
            "Root detail.\n"
            "** Alpha :one:two:\n"
            ":PROPERTIES:\n:ID: alpha-id\n:LINKS: [[id:beta-id]]\n"
            ":BOOKMARK: t\n:END:\n"
            "Alpha line 1.\nAlpha line 2.\n"
            "** Beta\n"
            ":PROPERTIES:\n:ID: beta-id\n:END:\n"))
          (let* ((tree (progn (emacs-hmm-save-pending-buffers) (emacs-hmm-parse-file file)))
                 (alpha (car (emacs-hmm-node-children tree)))
                 (beta (cadr (emacs-hmm-node-children tree))))
            (should (equal "Root" (emacs-hmm-node-label tree)))
            (should (equal "Root detail." (emacs-hmm-node-detail tree)))
            (should (equal '("one" "two") (emacs-hmm-node-tags alpha)))
            (should (equal "Alpha line 1.\nAlpha line 2."
                           (emacs-hmm-node-detail alpha)))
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

(ert-deftest emacs-hmm-org-rejects-multiple-roots ()
  (should-error
   (emacs-hmm-parse-string "* One\nbody\n* Two\nbody\n")
   :type 'user-error))

(ert-deftest emacs-hmm-org-editing-creates-org-properties ()
  (let* ((dir (make-temp-file "emacs-hmm-org-edit-" t))
         (file (expand-file-name "map.org" dir))
         (emacs-hmm-view-auto-expand-child nil)
         (source nil)
         (view nil))
    (emacs-hmm-org-test--write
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
                view (emacs-hmm-view source t))
          (with-current-buffer view
            (emacs-hmm-view--goto-path '(root 0))
            (emacs-hmm-tag-node "new")
            (emacs-hmm--set-detail file '("Root" "Alpha") "Updated body.")
            (emacs-hmm--add-link file '("Root" "Alpha") '("Root" "Beta"))
            (emacs-hmm-view-add-child "Child")
            (should (equal '(root 0 0) emacs-hmm-view--active)))
          (let ((text (emacs-hmm-org-test--contents file)))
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

(ert-deftest emacs-hmm-org-visiting-cookie-opens-view ()
  (let* ((dir (make-temp-file "emacs-hmm-org-visit-" t))
         (file (expand-file-name "map.org" dir))
         (view nil))
    (emacs-hmm-org-test--write
     file "# -*- mode: emacs-hmm-org; -*-\n* Root\n:PROPERTIES:\n:ID: r\n:END:\nBody.\n")
    (unwind-protect
        (progn
          (setq view (find-file file))
          (should (derived-mode-p 'emacs-hmm-view-mode))
          (should (string-match-p "Root" (buffer-string))))
      (when (buffer-live-p view) (kill-buffer view))
      (when-let* ((source (find-buffer-visiting file)))
        (kill-buffer source))
      (delete-directory dir t))))

(ert-deftest emacs-hmm-org-view-starts-focused-at-point-heading ()
  (let* ((dir (make-temp-file "emacs-hmm-org-focus-" t))
         (file (expand-file-name "map.org" dir))
         (source nil)
         (view nil))
    (emacs-hmm-org-test--write
     file
     (concat
      "# -*- mode: emacs-hmm-org; -*-\n"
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
          (setq view (emacs-hmm-view source t))
          (with-current-buffer view
            (should (equal '(root 0 0) emacs-hmm-view--active))
            (should (equal '(root 0 0) emacs-hmm-view--focus-canonical))
            (should-not (gethash '(root) emacs-hmm--collapsed))
            (should-not (gethash '(root 0) emacs-hmm--collapsed))
            (should (gethash '(root 1) emacs-hmm--collapsed))
            (should (string-match-p "A1" (buffer-string)))))
      (when (buffer-live-p view) (kill-buffer view))
      (when (buffer-live-p source) (kill-buffer source))
      (delete-directory dir t))))

(ert-deftest emacs-hmm-org-switching-to-view-syncs-source-heading ()
  (let* ((dir (make-temp-file "emacs-hmm-org-sync-" t))
         (file (expand-file-name "map.org" dir))
         (source nil)
         (view nil))
    (emacs-hmm-org-test--write
     file
     (concat
      "# -*- mode: emacs-hmm-org; -*-\n"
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
          (setq view (emacs-hmm-view source t))
          (with-current-buffer view
            (should (equal '(root) emacs-hmm-view--active)))
          (with-current-buffer source
            (goto-char (point-min))
            (search-forward "A1 body.")
            (beginning-of-line))
          (with-current-buffer view
            (run-hooks 'post-command-hook)
            (should (equal '(root 0 0) emacs-hmm-view--active))
            (should (equal '(root 0 0) emacs-hmm-view--focus-canonical))
            (should-not (gethash '(root 0) emacs-hmm--collapsed))
            (should (string-match-p "A1" (buffer-string)))))
      (when (buffer-live-p view) (kill-buffer view))
      (when (buffer-live-p source) (kill-buffer source))
      (delete-directory dir t))))

(ert-deftest emacs-hmm-org-autosave-on-switch ()
  (let* ((dir (make-temp-file "emacs-hmm-org-autosave-" t))
         (file (expand-file-name "map.org" dir))
         (source nil)
         (view nil))
    (emacs-hmm-org-test--write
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
          (setq view (emacs-hmm-view source t))
          (should-not (buffer-modified-p source))
          (should (string-match-p "\\*\\* Beta"
                                  (emacs-hmm-org-test--contents file)))
          (kill-buffer view)
          (setq view nil)
          (with-current-buffer source
            (goto-char (point-max))
            (insert "** Gamma\n:PROPERTIES:\n:ID: g\n:END:\n"))
          (let ((emacs-hmm-view-autosave-on-switch nil))
            (setq view (emacs-hmm-view source t)))
          (should (buffer-modified-p source))
          (should-not (string-match-p "\\*\\* Gamma"
                                      (emacs-hmm-org-test--contents file))))
      (when (buffer-live-p view) (kill-buffer view))
      (when (buffer-live-p source) (kill-buffer source))
      (delete-directory dir t))))

(ert-deftest emacs-hmm-org-source-and-view-share-one-window ()
  (let* ((dir (make-temp-file "emacs-hmm-org-window-" t))
         (file (expand-file-name "map.org" dir))
         (source nil)
         (view nil))
    (emacs-hmm-org-test--write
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
            (setq view (emacs-hmm-view source))
            (should (eq (selected-window) window))
            (should (eq (window-buffer window) view))
            (should (= (length (window-list)) count))
            (emacs-hmm-view-source)
            (should (eq (selected-window) window))
            (should (eq (window-buffer window) source))
            (should (eq (current-buffer) source))
            (should (= (length (window-list)) count))))
      (when (buffer-live-p view) (kill-buffer view))
      (when (buffer-live-p source) (kill-buffer source))
      (delete-directory dir t))))

(provide 'emacs-hmm-org-test)
;;; emacs-hmm-org-test.el ends here
