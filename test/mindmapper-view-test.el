;;; mindmapper-view-test.el --- Tests for the horizontal view -*- lexical-binding: t; -*-

;;; Commentary:

;; Run with:  make test

;;; Code:

(require 'ert)
(require 'desktop)
(require 'mindmapper)

(defun mindmapper-view-test--org-map (text)
  "Convert indented fixture TEXT to an Org mind map string."
  (let ((stack nil)
        (counter 0)
        (out (list "# -*- mode: mindmapper-org; -*-")))
    (dolist (line (split-string (string-trim-right text "\n") "\n"))
      (let ((trimmed (string-trim-right line)))
        (unless (string-empty-p trimmed)
          (let* ((indent (- (length trimmed)
                            (length (string-trim-left trimmed))))
                 (label (string-trim-left trimmed)))
            (while (and stack (>= (car stack) indent))
              (pop stack))
            (let ((level (1+ (length stack))))
              (setq out (append out
                                (list (concat (make-string level ?*) " " label)
                                      ":PROPERTIES:"
                                      (format ":ID: view-test-%d" counter)
                                      ":END:")))
              (setq counter (1+ counter)))
            (push indent stack)))))
    (concat (mapconcat #'identity out "\n") "\n")))

(defun mindmapper-view-test--labels (node)
  "Return NODE labels as a nested list."
  (cons (mindmapper-node-label node)
        (mapcar #'mindmapper-view-test--labels
                (mindmapper-node-children node))))

(defmacro mindmapper-view-test-with-view (text &rest body)
  "Visit TEXT in a source buffer, open the horizontal view, and run BODY."
  (declare (indent 1))
  `(let* ((dir (make-temp-file "mindmapper-view-" t))
          (file (expand-file-name "map.org" dir))
          (source nil)
          (view nil))
     (write-region (mindmapper-view-test--org-map ,text) nil file nil 'silent)
     (unwind-protect
         (progn
           (setq source (find-file-noselect file)
                 view (mindmapper-view source))
           (with-current-buffer view
             (setq mindmapper-view--focus-canonical nil)
             (clrhash mindmapper--collapsed)
             (mindmapper-view--redraw mindmapper-view--active)
             ,@body))
       (when (buffer-live-p view)
         (kill-buffer view))
       (when (buffer-live-p source)
         (kill-buffer source))
       (delete-directory dir t))))

(ert-deftest mindmapper-view-default-depth-is-one ()
  (let* ((dir (make-temp-file "mindmapper-view-depth-" t))
         (file (expand-file-name "map.org" dir))
         (source nil)
         (view nil))
    (write-region (mindmapper-view-test--org-map
                   "Root\n  Alpha\n    A1\n  Beta\n")
                  nil file nil 'silent)
    (unwind-protect
        (progn
          (setq source (find-file-noselect file)
                view (mindmapper-view source))
          (with-current-buffer view
            (should (gethash '(root 0) mindmapper--collapsed))
            (should-not (string-match-p "A1" (buffer-string)))
            (should (string-match-p (regexp-quote "Alpha [+1]") (buffer-string)))))
      (when (buffer-live-p view) (kill-buffer view))
      (when (buffer-live-p source) (kill-buffer source))
      (delete-directory dir t))))

(ert-deftest mindmapper-view-bindings ()
  (should (eq (lookup-key mindmapper-org-mode-map (kbd "C-c C-h"))
              #'mindmapper-view))
  (should (eq (lookup-key mindmapper-markdown-mode-map (kbd "C-c C-h"))
              #'mindmapper-view))
  (dolist (binding '(("n" . mindmapper-view-next-node)
                     ("p" . mindmapper-view-previous-node)
                     ("C-n" . mindmapper-view-next-sibling-only)
                     ("C-p" . mindmapper-view-previous-sibling-only)
                     ("C-f" . mindmapper-view-next-sibling-only)
                     ("C-b" . mindmapper-view-previous-sibling-only)
                     ("M-n" . mindmapper-view-nav-forward)
                     ("M-p" . mindmapper-view-nav-back)
                     ("M-g i" . mindmapper-view-imenu)
                     ("M-g o" . ignore)
                     ("u" . mindmapper-view-parent)
                     ("S-TAB" . mindmapper-view-toggle-all)
                     ("C-c C-a" . mindmapper-view-expand-all)
                     ("E" . mindmapper-view-expand-subtree)
                     ("C-c C-f" . mindmapper-view-fold-all)
                     ("s" . mindmapper-view-narrow-to-subtree)
                     ("S" . mindmapper-view-widen)
                     ("C-c C-n" . mindmapper-view-narrow-to-subtree)
                     ("C-c C-w" . mindmapper-view-widen)
                     ("a" . mindmapper-view-add-sibling)
                     ("c" . mindmapper-view-add-child)
                     ("M-RET" . mindmapper-view-add-sibling)
                     ("b" . mindmapper-view-bookmark-node)
                     ("t" . mindmapper-view-tag-node)
                     ("/" . mindmapper-view-link-node)
                     ("L" . mindmapper-view-toggle-links)
                     ("RET" . mindmapper-view-ret)
                     ("q" . mindmapper-view-quit)
                     ("M-g b" . mindmapper-view-bookmark-jump)
                     ("e" . mindmapper-view-rename-node)
                     ("y" . mindmapper-view-copy-node)
                     ("C-y" . mindmapper-view-yank)
                     ("x" . mindmapper-view-delete-node)
                     ("m" . mindmapper-view-toggle-mark)
                     ("r" . mindmapper-view-move-marked-nodes)
                     ("V" . mindmapper-view-toggle-freeform)
                     ("v" . mindmapper-view-toggle-detail-view)
                     ("C-c V" . mindmapper-view-toggle-detail-current)
                     ("C" . mindmapper-view--center)))
    (should (eq (lookup-key mindmapper-view-mode-map (kbd (car binding)))
                (cdr binding)))))

(ert-deftest mindmapper-view-visiting-file-opens-view ()
  (let* ((dir (make-temp-file "mindmapper-view-visit-" t))
         (file (expand-file-name "map.org" dir))
         (view nil)
         (source nil))
    (write-region (mindmapper-view-test--org-map "Root\n  Alpha\n")
                  nil file nil 'silent)
    (unwind-protect
        (progn
          (setq view (find-file file))
          (should (buffer-live-p view))
          (should (eq (current-buffer) view))
          (should (derived-mode-p 'mindmapper-view-mode))
          (should (eq (window-buffer (selected-window)) view))
          (should (string-match-p "Alpha" (buffer-string)))
          (setq source (find-buffer-visiting file))
          (should (buffer-live-p source))
          (should (with-current-buffer source
                    (derived-mode-p 'mindmapper-org-mode))))
      (when (buffer-live-p view) (kill-buffer view))
      (when (buffer-live-p source) (kill-buffer source))
      (when-let* ((extra (find-buffer-visiting file)))
        (kill-buffer extra))
      (delete-directory dir t))))

(ert-deftest mindmapper-view-visiting-file-can-stay-in-source-mode ()
  (let* ((dir (make-temp-file "mindmapper-view-visit-source-" t))
         (file (expand-file-name "map.org" dir))
         (source nil)
         (mindmapper-open-view-on-visit nil))
    (write-region (mindmapper-view-test--org-map "Root\n  Alpha\n")
                  nil file nil 'silent)
    (unwind-protect
        (progn
          (setq source (find-file file))
          (should (eq (current-buffer) source))
          (should (derived-mode-p 'mindmapper-org-mode))
          (should-not (get-buffer
                       (format "*Mindmap View: %s*" (buffer-name source)))))
      (when (buffer-live-p source) (kill-buffer source))
      (delete-directory dir t))))

(ert-deftest mindmapper-view-imenu-index-before-first-draw ()
  (with-temp-buffer
    (mindmapper-view-mode)
    (should (null (mindmapper-view--imenu-index)))))

(ert-deftest mindmapper-view-disables-which-function-mode ()
  (require 'which-func)
  (let ((which-function-mode t))
    (with-temp-buffer
      (mindmapper-view-mode)
      (should-not which-func-mode))))

(ert-deftest mindmapper-view-bookmarks ()
  (mindmapper-view-test-with-view
      "Root\n  Alpha\n  Beta\n"
    (mindmapper-view--goto-path '(root 0))
    (mindmapper-view-bookmark-node)
    (let ((table (mindmapper--read-bookmarks file)))
      (should (gethash '("Root" "Alpha") table)))
    (let* ((text (buffer-string))
           (pos (1+ (string-match "Alpha" text)))
           (face (get-text-property pos 'face)))
      (should (memq 'mindmapper-view-bookmark
                    (if (listp face) face (list face)))))
    (mindmapper-view--goto-path '(root 1))
    (mindmapper-view-bookmark-node)
    (cl-letf (((symbol-function 'completing-read)
               (lambda (&rest _) "Alpha ‹ Root")))
      (mindmapper-view-bookmark-jump))
    (should (equal '(root 0) mindmapper-view--active))
    (mindmapper-view-bookmark-node)
    (let ((table (mindmapper--read-bookmarks file)))
      (should-not (gethash '("Root" "Alpha") table)))))

(ert-deftest mindmapper-view-bookmark-highlights-only-label-lines ()
  (mindmapper-view-test-with-view
      "Root\n  This is a very long node label that wraps across several lines\n"
    (mindmapper-view--goto-path '(root 0))
    (mindmapper-view-bookmark-node)
    (dolist (range (gethash '(root 0) mindmapper-view--line-ranges))
      (let ((text (buffer-substring-no-properties
                   (car range) (cdr range)))
            (face (get-text-property (car range) 'face)))
        (should (memq 'mindmapper-view-bookmark
                      (if (listp face) face (list face))))
        (should-not (string-match-p "[─│├└╫┬\n]" text))))))

(ert-deftest mindmapper-view-node-creation ()
  (mindmapper-view-test-with-view
      "Root\n  Alpha\n    A1\n  Beta\n"
    (mindmapper-view--goto-path '(root 0))
    (mindmapper-view-add-child "Child")
    (should (equal '(root 0 1) mindmapper-view--active))
    (should (= 1 (how-many "Child")))
    (with-temp-buffer
      (insert-file-contents file)
      (should (string-match-p "^\\*\\*\\* Child$" (buffer-string))))
    (mindmapper-view--goto-path '(root 0))
    (mindmapper-view-add-sibling "Sibling")
    (should (equal '(root 1) mindmapper-view--active))
    (should (= 1 (how-many "Sibling")))
    (with-temp-buffer
      (insert-file-contents file)
      (should (string-match-p "^\\*\\* Sibling$" (buffer-string))))
    (should-error (progn (mindmapper-view--goto-path '(root))
                         (mindmapper-view-add-sibling "Top"))
                  :type 'user-error)))

(ert-deftest mindmapper-view-add-node-survives-save-refresh ()
  "A save hook refreshing the view must not duplicate the new node."
  (mindmapper-view-test-with-view
      "Root\n  Alpha\n"
    (let ((view (current-buffer)))
      (with-current-buffer source
        (add-hook 'after-save-hook
                  (lambda ()
                    (with-current-buffer view
                      (mindmapper-view-refresh)))
                  nil t)))
    (mindmapper-view--goto-path '(root 0))
    (mindmapper-view-add-child "Child")
    (should (= 1 (how-many "Child")))
    (should (= 1 (length (mindmapper-node-children
                          (mindmapper--node-at '(root 0))))))
    (should (equal '(root 0 0) mindmapper-view--active))))

(ert-deftest mindmapper-view-point-stays-on-node ()
  (mindmapper-view-test-with-view
      "Root\n  Alpha\n  Beta\n"
    (mindmapper-view--goto-path '(root 0))
    (goto-char (point-max))
    (should-not (mindmapper-view--path-at-point))
    (run-hooks 'post-command-hook)
    (should (equal '(root 0) (mindmapper-view--path-at-point)))
    ;; Adding still works even when point was moved off a node manually.
    (goto-char (point-max))
    (mindmapper-view-add-child "Child")
    (should (= 1 (how-many "Child")))
    (should (equal '("Root" ("Alpha" ("Child")) ("Beta"))
                   (mindmapper-view-test--labels (mindmapper-parse-file file))))
    (mindmapper-view--goto-path '(root 1))
    (goto-char (point-max))
    (mindmapper-view-add-sibling "Sibling")
    (should (= 1 (how-many "Sibling")))
    (should (equal '("Root" ("Alpha" ("Child")) ("Beta") ("Sibling"))
                   (mindmapper-view-test--labels (mindmapper-parse-file file))))))

(ert-deftest mindmapper-view-delete-active-node ()
  (mindmapper-view-test-with-view
      "Root\n  Alpha\n    A1\n  Beta\n"
    (let ((mindmapper-delete-confirm nil))
      (mindmapper-view--goto-path '(root 0))
      (mindmapper-view-delete-node))
    (should (equal '("Root" ("Beta"))
                   (mindmapper-view-test--labels (mindmapper-parse-file file))))
    (should (equal '(root 0) mindmapper-view--active))))

(ert-deftest mindmapper-view-delete-last-sibling-focuses-previous ()
  (mindmapper-view-test-with-view
      "Root\n  Alpha\n  Beta\n  Gamma\n"
    (let ((mindmapper-delete-confirm nil))
      (mindmapper-view--goto-path '(root 2))
      (mindmapper-view-delete-node))
    (should (equal '(root 1) mindmapper-view--active))))

(ert-deftest mindmapper-view-move-active-node ()
  (mindmapper-view-test-with-view
      "Root\n  Alpha\n    A1\n  Beta\n"
    (let ((mindmapper-move-confirm nil))
      (mindmapper-view--goto-path '(root 0))
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (&rest _) "Root › Beta")))
        (mindmapper-view-move-marked-nodes)))
    (should (equal '("Root" ("Beta" ("Alpha" ("A1"))))
                   (mindmapper-view-test--labels (mindmapper-parse-file file))))
    (should-not mindmapper--marked)))

(ert-deftest mindmapper-view-code-block-is-one-node ()
  (mindmapper-view-test-with-view
      "Root\n  Code: bash\n    | echo hi\n    | echo bye\n  After\n"
    (should (= 3 (length mindmapper-view--nodes)))
    (should (string-match-p "Code: bash" (buffer-string)))
    (should (string-match-p "echo hi" (buffer-string)))
    (should (string-match-p "echo bye" (buffer-string)))
    (should-not (string-match-p "├───echo" (buffer-string)))
    (should (= 3 (length (gethash '(root 0) mindmapper-view--line-ranges))))))

(ert-deftest mindmapper-view-connectors-attach-on-first-line ()
  (mindmapper-view-test-with-view
      "Root\n  A very long label that wraps onto several lines in this view\n    Child\n"
    (dolist (node mindmapper-view--nodes)
      (should (= (mindmapper-view-node-y node)
                 (mindmapper-view--connector-row node))))
    (let* ((long-node (car (cl-remove-if-not
                            (lambda (node)
                              (equal (mindmapper-view-node-path node)
                                     '(root 0)))
                            mindmapper-view--nodes)))
           (long-node (or long-node
                          (user-error "Missing long node")))
           (lines (split-string (buffer-string) "\n"))
           (row (mindmapper-view-node-y long-node))
           (col (1- (mindmapper-view-node-x long-node))))
      (should (> (mindmapper-view-node-label-h long-node) 1))
      ;; The incoming horizontal connector is on the first label line.
      (should (eq (aref (nth row lines) col) ?─))
      (should-not (memq (aref (nth (1+ row) lines) col)
                        '(?─ ?╫ ?├ ?└ ?┬))))
    ;; A single-child chain aligns parent and child on the same first row.
    (dolist (node mindmapper-view--nodes)
      (when (= 1 (length (mindmapper-view-node-children node)))
        (should (= (mindmapper-view--connector-row node)
                   (mindmapper-view--connector-row
                    (car (mindmapper-view-node-children node)))))))
    (let* ((root (car (cl-remove-if-not
                       (lambda (node)
                         (equal (mindmapper-view-node-path node) '(root)))
                       mindmapper-view--nodes)))
           (lines (split-string (buffer-string) "\n")))
      (should (string-match-p "Root─+A very long label"
                              (nth (mindmapper-view-node-y root) lines))))))

(ert-deftest mindmapper-view-parent-aligns-with-child-connectors ()
  (mindmapper-view-test-with-view
      "Root\n  Alpha\n    A1\n  Beta\n"
    (let* ((root (car (cl-remove-if-not
                       (lambda (node)
                         (equal (mindmapper-view-node-path node) '(root)))
                       mindmapper-view--nodes)))
           (children (mindmapper-view-node-children root))
           (rows (mapcar #'mindmapper-view--connector-row children))
           (root-row (mindmapper-view--connector-row root)))
      (should (<= (apply #'min rows) root-row))
      (should (<= root-row (apply #'max rows))))))

(ert-deftest mindmapper-view-tagged-node-with-link-line-keeps-connectors ()
  (mindmapper-view-test-with-view
      "Root\n  python\n    profiling\n"
    (setq-local mindmapper--tags (make-hash-table :test 'equal))
    (puthash '("Root" "python") '("command") mindmapper--tags)
    (setq-local mindmapper--links (make-hash-table :test 'equal))
    (puthash '("Root" "python") '(("Root")) mindmapper--links)
    (puthash '("Root") '(("Root" "python")) mindmapper--links)
    (mindmapper-view--redraw '(root))
    (let* ((lines (split-string (buffer-string) "\n"))
           (label-line
            (cl-find-if (lambda (line)
                          (string-match-p "python #command" line))
                        lines)))
      (should label-line)
      (should (string-match-p "python #command─+profiling" label-line))
      (should (cl-find-if (lambda (line) (string-match-p "1 link" line))
                          lines)))))

(ert-deftest mindmapper-view-mark-focuses-next-sibling ()
  (mindmapper-view-test-with-view
      "Root\n  Alpha\n  Beta\n  Gamma\n"
    (mindmapper-view--goto-path '(root 0))
    (mindmapper-view-toggle-mark)
    (should (equal '(root 1) mindmapper-view--active))
    (mindmapper-view-toggle-mark)
    (should (equal '(root 2) mindmapper-view--active))
    (mindmapper-view-toggle-mark)
    (should (equal '(root 2) mindmapper-view--active))
    (mindmapper-view--goto-path '(root 0))
    (mindmapper-view-toggle-mark)
    (should (equal '(root 1) mindmapper-view--active))))

(ert-deftest mindmapper-view-auto-expand-closes-sibling-branches ()
  (mindmapper-view-test-with-view
      "Root\n  Alpha\n    A1\n    A2\n  Beta\n    B1\n    B2\n"
    (should (string-match-p "B1" (buffer-string)))
    (mindmapper-view--goto-path '(root 0))
    (should (string-match-p "A1" (buffer-string)))
    (should (string-match-p "A2" (buffer-string)))
    (should-not (string-match-p "B1" (buffer-string)))
    (should (gethash '(root 1) mindmapper--collapsed))))

(ert-deftest mindmapper-view-auto-expands-target-child ()
  (mindmapper-view-test-with-view
      "Root\n  Alpha\n    A1\n  Beta\n"
    (should mindmapper-view-auto-expand-child)
    (puthash '(root 0) t mindmapper--collapsed)
    (mindmapper-view--redraw '(root))
    (should-not (string-match-p "A1" (buffer-string)))
    (mindmapper-view--goto-path '(root 0))
    (should-not (gethash '(root 0) mindmapper--collapsed))
    (should (string-match-p "A1" (buffer-string)))
    (should (equal '(root 0) mindmapper-view--active))))

(ert-deftest mindmapper-view-auto-expand-can-be-disabled ()
  (mindmapper-view-test-with-view
      "Root\n  Alpha\n    A1\n  Beta\n"
    (let ((mindmapper-view-auto-expand-child nil))
      (puthash '(root 0) t mindmapper--collapsed)
      (mindmapper-view--redraw '(root))
      (mindmapper-view--goto-path '(root 0))
      (should (gethash '(root 0) mindmapper--collapsed))
      (should-not (string-match-p "A1" (buffer-string))))))

(ert-deftest mindmapper-view-shows-details-under-node ()
  (mindmapper-view-test-with-view
      "Root\n  Alpha\n  Beta\n"
    (mindmapper--set-detail file '("Root" "Alpha") "Alpha detail")
    (mindmapper--set-detail file '("Root" "Beta") "Beta detail")
    (mindmapper-view-refresh)
    (should mindmapper-view-detail-view)
    (should mindmapper-view-detail-current-only)
    ;; Only the current node shows a detail.
    (mindmapper-view--goto-path '(root 0))
    (should (string-match-p (regexp-quote "Alpha detail") (buffer-string)))
    (should-not (string-match-p (regexp-quote "Beta detail") (buffer-string)))
    (should-not (string-match-p
                 (regexp-quote "Alpha: Alpha detail")
                 (buffer-string)))
    (let ((pos (string-match "Alpha detail" (buffer-string))))
      (should (eq (get-text-property pos 'face) 'mindmapper-view-detail)))
    (mindmapper-view--goto-path '(root 1))
    (should-not (string-match-p (regexp-quote "Alpha detail") (buffer-string)))
    (should (string-match-p (regexp-quote "Beta detail") (buffer-string)))
    ;; v hides/shows details entirely.
    (mindmapper-view-toggle-detail-view)
    (should-not mindmapper-view-detail-view)
    (should-not (string-match-p
                 (regexp-quote "Beta detail")
                 (buffer-string)))
    (mindmapper-view-toggle-detail-view)
    (should (string-match-p
             (regexp-quote "Beta detail")
             (buffer-string)))
    ;; V switches between current-only and all nodes.
    (mindmapper-view-toggle-detail-current)
    (should-not mindmapper-view-detail-current-only)
    (should (string-match-p (regexp-quote "Alpha detail") (buffer-string)))
    (should (string-match-p (regexp-quote "Beta detail") (buffer-string)))
    (mindmapper-view-toggle-detail-current)
    (should mindmapper-view-detail-current-only)
    (should-not (string-match-p (regexp-quote "Alpha detail") (buffer-string)))
    (should (string-match-p (regexp-quote "Beta detail") (buffer-string)))))

(ert-deftest mindmapper-view-mark-and-freeform-view ()
  (mindmapper-view-test-with-view
      "Root\n  Alpha\n    A1\n  Beta\n  Gamma\n"
    (mindmapper-view--goto-path '(root 0))
    (mindmapper-view-toggle-mark)
    (mindmapper-view--goto-path '(root 1))
    (mindmapper-view-toggle-mark)
    (should (string-match-p (regexp-quote "* Alpha") (buffer-string)))
    (mindmapper-view-toggle-freeform)
    (should mindmapper-view--freeform)
    (should (string-match-p "Alpha" (buffer-string)))
    (should (string-match-p "Beta" (buffer-string)))
    (should-not (string-match-p "Gamma" (buffer-string)))
    (mindmapper-view-toggle-freeform)
    (should-not mindmapper-view--freeform)
    (should (string-match-p "Gamma" (buffer-string)))))

(ert-deftest mindmapper-view-rename-node ()
  (mindmapper-view-test-with-view
      "Root\n  Alpha\n    A1\n  Beta\n"
    (mindmapper-view--goto-path '(root 0))
    (mindmapper-view-rename-node "Renamed")
    (with-temp-buffer
      (insert-file-contents file)
      (should (string-match-p "^\\*\\* Renamed$" (buffer-string)))
      (should-not (string-match-p "^\\*\\* Alpha$" (buffer-string))))
    (should (equal '(root 0) mindmapper-view--active))))

(ert-deftest mindmapper-view-delete-marked-nodes ()
  (mindmapper-view-test-with-view
      "Root\n  Alpha\n    A1\n  Beta\n  Gamma\n"
    (let ((mindmapper-delete-confirm nil))
      (mindmapper-view--goto-path '(root 0))
      (mindmapper-view-toggle-mark)
      (mindmapper-view--goto-path '(root 1))
      (mindmapper-view-toggle-mark)
      (mindmapper-view-delete-node))
    (should (equal '("Root" ("Gamma"))
                   (mindmapper-view-test--labels (mindmapper-parse-file file))))
    (should (equal '(root 0) mindmapper-view--active))
    (should-not mindmapper--marked)))

(ert-deftest mindmapper-view-move-marked-nodes ()
  (mindmapper-view-test-with-view
      "Root\n  Alpha\n    A1\n  Beta\n  Gamma\n"
    (let ((mindmapper-move-confirm nil))
      (mindmapper-view--goto-path '(root 0))
      (mindmapper-view-toggle-mark)
      (mindmapper-view--goto-path '(root 1))
      (mindmapper-view-toggle-mark)
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (&rest _) "Root › Gamma")))
        (mindmapper-view-move-marked-nodes)))
    (should (equal '("Root" ("Gamma" ("Alpha" ("A1")) ("Beta")))
                   (mindmapper-view-test--labels (mindmapper-parse-file file))))
    (should-not mindmapper--marked)))

(ert-deftest mindmapper-view-move-active-node-in-overflow-view ()
  (let* ((parts (list "Root"))
         (path '(root)))
    (dotimes (i 8)
      (setq parts (append parts
                          (list (concat (make-string (* 2 (1+ i)) ?\s)
                                        "Long label number " (number-to-string i))))
            path (append path (list 0))))
    (let* ((sibling-label "A long destination sibling")
           (dest-crumb (concat "Root › " sibling-label)))
      (setq parts (append parts (list (concat "  " sibling-label))))
      (mindmapper-view-test-with-view
          (mapconcat #'identity parts "\n")
        (mindmapper-view--goto-path path)
        (let ((mindmapper-move-confirm nil))
          (cl-letf (((symbol-function 'completing-read)
                     (lambda (&rest _) dest-crumb)))
            (mindmapper-view-move-marked-nodes)))
        (should (equal '(root 1) mindmapper-view--active))
        (let ((tree (mindmapper-parse-file file)))
          (should (equal 2 (length (mindmapper-node-children tree))))
          (let ((dest (cadr (mindmapper-node-children tree))))
            (should (equal sibling-label (mindmapper-node-label dest)))
            (should (equal "Long label number 7"
                           (mindmapper-node-label
                            (car (mindmapper-node-children dest)))))))))))

(ert-deftest mindmapper-view-hides-emoji ()
  (should (equal "Welcome!" (mindmapper-view--strip-emoji "👾 Welcome!")))
  (should (equal "Done" (mindmapper-view--strip-emoji "Done 🚀")))
  (should (equal "A B" (mindmapper-view--strip-emoji "A 👾 B")))
  (should (equal "AB" (mindmapper-view--strip-emoji "A👾B")))
  (mindmapper-view-test-with-view
      "Root\n  👾 Welcome!\n    🚀 Launch\n"
    (should-not (string-match-p "👾\\|🚀" (buffer-string)))
    (should (string-match-p "Welcome!" (buffer-string)))
    (should (string-match-p "Launch" (buffer-string)))
    (mindmapper-view--goto-path '(root 0))
    (should-not (string-match-p "👾" header-line-format))
    (setq-local mindmapper--details (make-hash-table :test 'equal))
    (puthash '("Root" "👾 Welcome!") "🎉 Party detail" mindmapper--details)
    (setq-local mindmapper-view-detail-view t)
    (mindmapper-view--redraw '(root 0))
    (should-not (string-match-p "🎉" (buffer-string)))
    (should (string-match-p "Party detail" (buffer-string)))
    (should-not (string-match-p "   Party detail\|\n  Party detail" (buffer-string)))))

(ert-deftest mindmapper-view-renders-horizontal-tree ()
  (mindmapper-view-test-with-view
      "Root\n  Alpha: first branch\n    A1\n  Beta\n"
    (should (derived-mode-p 'mindmapper-view-mode))
    (should (equal '(root) mindmapper-view--active))
    (should (string-match-p "Root" (buffer-string)))
    (should (string-match-p "Alpha: first branch" (buffer-string)))
    (should (string-match-p "[├┌]" (buffer-string)))
    (should (string-match-p "└" (buffer-string)))
    (should (eq (overlay-get mindmapper-view--overlay 'face)
                'mindmapper-view-active))
    (let ((range (gethash '(root 0) mindmapper-view--ranges)))
      (should range)
      (let ((face (get-text-property (car range) 'face)))
        (should (memq 'mindmapper-view-node
                      (if (listp face) face (list face)))))
      (should (equal (get-text-property (car range) 'mindmapper-view-path)
                     '(root 0))))))

(ert-deftest mindmapper-view-active-highlights-only-label-text ()
  (should (eq (face-attribute 'mindmapper-view-active :inherit nil t)
              'hl-line))
  (mindmapper-view-test-with-view
      "Root\n  This is a very long node label that should wrap across several lines\n    Child\n"
    (mindmapper-view--goto-path '(root 0))
    (should (= (length (gethash '(root 0) mindmapper-view--line-ranges))
               (length mindmapper-view--overlays)))
    (dolist (overlay mindmapper-view--overlays)
      (let ((text (buffer-substring-no-properties
                   (overlay-start overlay) (overlay-end overlay))))
        (should-not (string-match-p "[─│├└╫┬]" text))))))

(ert-deftest mindmapper-view-key-prefix-is-fontified ()
  (mindmapper-view-test-with-view
      "Root\n  Key: value\n"
    (let* ((text (buffer-string))
           (key (1+ (string-match "Key" text)))
           (value (1+ (string-match "value" text)))
           (key-face (get-text-property key 'face))
           (value-face (get-text-property value 'face)))
      (should (memq 'mindmapper-view-key
                    (if (listp key-face) key-face (list key-face))))
      (should-not (memq 'mindmapper-view-key
                        (if (listp value-face) value-face (list value-face)))))))

(ert-deftest mindmapper-view-key-prefix-accepts-more-separators ()
  (dolist (label '("Key: value"
                   "Key - value"))
    (mindmapper-view-test-with-view
        (concat "Root\n  " label "\n")
      (let* ((text (buffer-string))
             (key (1+ (string-match "Key" text)))
             (value-pos (string-match "value" text))
             (key-face (get-text-property key 'face)))
        (should (memq 'mindmapper-view-key
                      (if (listp key-face) key-face (list key-face))))
        (when value-pos
          (let ((value-face (get-text-property (1+ value-pos) 'face)))
            (should-not (memq 'mindmapper-view-key
              (if (listp value-face)
                                  value-face
                                (list value-face)))))))))
  ;; Only colon+space and spaced-hyphen separators color a key.
  (dolist (label '("Key / value"
                   "Key = value"
                   "Key | value"
                   "Key → value"
                   "Key => value"
                   "Key:value"
                   "Key -value"
                   "Key- value"
                   "Key; value"
                   "Key · value"
                   "Key• value"
                   "Key — value"
                   "Key – value"
                   "a --"
                   "a -- b"
                   "Key -- value"
                   "a - -x"
                   "a || b"
                   "a :: b"
                   "a =="
                   "Key:"
                   "Key - "
                   "a ->"
                   "a =>"
                   "a: --flag"
                   "#:foo uninterned symbols"
                   "read-symbol-shorthands can rewrite symbol names during read; do not let untrusted content exploit reader configuration; cache data should avoid symbols or use a strict whitelist"
                   "Dispatch syntax constructs objects: #s(...) records/hash tables, #(...) vectors, #&... bool vectors, #:foo uninterned symbols, #x/#o/#b numbers; our caches only need plain lists/strings/numbers/booleans"))
    (should-not (mindmapper-view--key-prefix-end label)))
  ;; Wrapped label lines must not be key-colored when the full label has
  ;; brackets/parentheses or no strict key separator.
  (mindmapper-view-test-with-view
      (concat "Root\n  Dispatch syntax constructs objects: #s(...) records/hash tables, "
              "#(...) vectors, #&... bool vectors, #:foo uninterned symbols\n")
    (let ((found nil))
      (dotimes (i (point-max))
        (let ((face (get-text-property (1+ i) 'face)))
          (when (memq 'mindmapper-view-key
                      (if (listp face) face (list face)))
            (setq found t))))
      (should-not found)))
  ;; Brackets and parentheses suppress key coloring.
  (dolist (label '("[4-8] — jump of 4 to 8 arbitrary bytes"
                   "( 90 | CC ) — alternatives"
                   "[YARA-X vs YARA](https://example.test/)"
                   "_IO(type, nr) — no argument"
                   "TCGETS (0x5401): get termios attributes"
                   "foo [bar]: baz"
                   "foo (bar): baz"))
    (should-not (mindmapper-view--key-prefix-end label)))
  ;; Hyphenated words are not key/value pairs.
  (mindmapper-view-test-with-view
      "Root\n  Union-based (in-band)\n"
    (let* ((text (buffer-string))
           (pos (1+ (string-match "Union" text)))
           (face (get-text-property pos 'face)))
      (should-not (memq 'mindmapper-view-key
                        (if (listp face) face (list face)))))))

(ert-deftest mindmapper-view-navigation ()
  (mindmapper-view-test-with-view
      "Root\n  Alpha\n    A1\n  Beta\n"
    (mindmapper-view-child)
    (should (equal '(root 0) mindmapper-view--active))
    (mindmapper-view-next-sibling)
    (should (equal '(root 1) mindmapper-view--active))
    (mindmapper-view-previous-sibling)
    (should (equal '(root 0) mindmapper-view--active))
    (mindmapper-view-child)
    (should (equal '(root 0 0) mindmapper-view--active))
    (mindmapper-view-parent)
    (should (equal '(root 0) mindmapper-view--active))
    (mindmapper-view-root)
    (should (equal '(root) mindmapper-view--active))
    (mindmapper-view-next-node)
    (should (equal '(root 0) mindmapper-view--active))
    (mindmapper-view-next-node)
    (should (equal '(root 0 0) mindmapper-view--active))
    (mindmapper-view-previous-node)
    (should (equal '(root 0) mindmapper-view--active))
    (mindmapper-view-next-sibling-only)
    (should (equal '(root 1) mindmapper-view--active))
    (mindmapper-view-previous-sibling-only)
    (should (equal '(root 0) mindmapper-view--active))))

(ert-deftest mindmapper-view-folded-count-is-customizable ()
  (mindmapper-view-test-with-view
      "Root\n  Alpha\n    A1\n    A2\n"
    (let ((mindmapper-view-folded-count-scope 'children)
          (mindmapper-view-folded-count-format "[%d children]"))
      (mindmapper-view-fold-all)
      (should (string-match-p (regexp-quote "Alpha [2 children]")
                              (buffer-string))))
    (let ((mindmapper-view-folded-count nil))
      (mindmapper-view-fold-all)
      (should (string-match-p (regexp-quote "Alpha [+]")
                              (buffer-string))))))

(ert-deftest mindmapper-view-folding ()
  (mindmapper-view-test-with-view
      "Root\n  Alpha\n    A1\n  Beta\n"
    (mindmapper-view--goto-path '(root 0))
    (mindmapper-view-toggle-node)
    (should (gethash '(root 0) mindmapper--collapsed))
    (should (string-match-p (regexp-quote "Alpha [+1]") (buffer-string)))
    (should-not (string-match-p "A1" (buffer-string)))
    (mindmapper-view-toggle-node)
    (should-not (gethash '(root 0) mindmapper--collapsed))
    (should (string-match-p "A1" (buffer-string)))))

(ert-deftest mindmapper-view-fold-all-and-toggle-all ()
  (mindmapper-view-test-with-view
      "Root\n  Alpha\n    A1\n  Beta\n    B1\n"
    (should-not (gethash '(root 0) mindmapper--collapsed))
    (mindmapper-view-fold-all)
    (should (gethash '(root 0) mindmapper--collapsed))
    (should (gethash '(root 1) mindmapper--collapsed))
    (should-not (string-match-p "A1" (buffer-string)))
    (should (string-match-p (regexp-quote "Alpha [+1]") (buffer-string)))
    (mindmapper-view-expand-all)
    (should-not (gethash '(root 0) mindmapper--collapsed))
    (should (string-match-p "A1" (buffer-string)))
    (mindmapper-view-toggle-all)
    (should (gethash '(root 0) mindmapper--collapsed))
    (mindmapper-view-toggle-all)
    (should-not (gethash '(root 0) mindmapper--collapsed))))

(ert-deftest mindmapper-view-expand-subtree ()
  (mindmapper-view-test-with-view
      "Root\n  Alpha\n    A1\n      A1a\n    A2\n  Beta\n    B1\n"
    (let ((mindmapper-view-auto-expand-child nil))
      (mindmapper-view-fold-all)
      (should (gethash '(root 0) mindmapper--collapsed))
      (should (gethash '(root 0 0) mindmapper--collapsed))
      (should (gethash '(root 1) mindmapper--collapsed))
      (mindmapper-view--goto-path '(root 0))
      (mindmapper-view-expand-subtree)
      (should-not (gethash '(root 0) mindmapper--collapsed))
      (should-not (gethash '(root 0 0) mindmapper--collapsed))
      (should (gethash '(root 1) mindmapper--collapsed))
      (should (string-match-p "A1a" (buffer-string)))
      (should (string-match-p "A2" (buffer-string)))
      (should-not (string-match-p "B1" (buffer-string)))
      (should (equal mindmapper-view--active '(root 0))))))

(ert-deftest mindmapper-view-narrows-to-subtree ()
  (mindmapper-view-test-with-view
      "Root\n  Alpha\n    A1\n      A1a\n    A2\n  Beta\n    B1\n"
    (mindmapper-view--goto-path '(root 0))
    (mindmapper-view-narrow-to-subtree)
    (should (equal mindmapper-view--narrow-path '(root 0)))
    (should (equal mindmapper-view--active '(root 0)))
    (should (string-match-p "Alpha" (buffer-string)))
    (should (string-match-p "A1" (buffer-string)))
    (should (string-match-p "A2" (buffer-string)))
    (should-not (string-match-p "Root" (buffer-string)))
    (should-not (string-match-p "Beta" (buffer-string)))
    (should-not (string-match-p "B1" (buffer-string)))
    (mindmapper-view-expand-subtree)
    (should (string-match-p "A1a" (buffer-string)))
    ;; The narrowed root acts as the view root.
    (mindmapper-view--goto-path '(root 0 0))
    (mindmapper-view-root)
    (should (equal mindmapper-view--active '(root 0)))
    (mindmapper-view-parent)
    (should (equal mindmapper-view--active '(root 0)))
    (should-error (mindmapper-view--goto-path '(root 1)) :type 'user-error)
    (should-error (mindmapper-view--goto-path '(root 1)) :type 'user-error)
    ;; Widening restores the full map and keeps the active node.
    (mindmapper-view--goto-path '(root 0 0))
    (mindmapper-view-widen)
    (should-not mindmapper-view--narrow-path)
    (should (equal mindmapper-view--active '(root 0 0)))
    (should (string-match-p "Beta" (buffer-string)))
    (should (string-match-p "Root" (buffer-string)))))

(ert-deftest mindmapper-view-narrow-restricts-jumps ()
  (mindmapper-view-test-with-view
      "Root\n  Alpha\n    A1\n  Beta\n    B1\n"
    (mindmapper-view--goto-path '(root 0))
    (mindmapper-view-narrow-to-subtree)
    (let (candidates)
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (_prompt collection &rest _)
                   (setq candidates (all-completions "" collection))
                   "A1 ‹ Alpha ‹ Root")))
        (mindmapper-view-imenu))
      (should (member "A1 ‹ Alpha ‹ Root" candidates))
      (should-not (member "Beta ‹ Root" candidates))
      (should-not (member "B1 ‹ Beta ‹ Root" candidates)))
    (should (equal '(root 0 0) mindmapper-view--active))
    (should (equal mindmapper-view--narrow-path '(root 0)))
    (mindmapper-view-bookmark-node)
    (mindmapper-view--goto-path '(root 0))
    (mindmapper-view-bookmark-node)
    (mindmapper-view--goto-path '(root 0 0))
    (let ((target "A1 ‹ Alpha ‹ Root"))
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (&rest _) target)))
        (mindmapper-view-bookmark-jump)))
    (should (equal '(root 0 0) mindmapper-view--active))))

(ert-deftest mindmapper-view-refreshes-from-source-save ()
  (mindmapper-view-test-with-view
      "Root\n  Alpha\n"
    (with-current-buffer source
      (goto-char (point-max))
      (insert "** Beta\n:PROPERTIES:\n:ID: beta\n:END:\n")
      (save-buffer))
    (should (string-match-p "Beta" (buffer-string)))
    (should (gethash '(root 1) mindmapper-view--ranges))))

(ert-deftest mindmapper-view-imenu-and-history ()
  (mindmapper-view-test-with-view
      "Root\n  Alpha\n    A1\n  Beta\n"
    (should (assoc "Root" (mindmapper-view--imenu-index)))
    (let ((target "A1 ‹ Alpha ‹ Root"))
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (&rest _) target)))
        (mindmapper-view-imenu)))
    (should (equal '(root 0 0) mindmapper-view--active))
    (should (> mindmapper--nav-index 0))
    (mindmapper-view-nav-back)
    (should (equal '(root) mindmapper-view--active))
    (mindmapper-view-nav-forward)
    (should (equal '(root 0 0) mindmapper-view--active))))

(ert-deftest mindmapper-view-jump-cache-invalidates-on-add ()
  (mindmapper-view-test-with-view
      "Root\n  Alpha\n  Beta\n"
    (mindmapper--jump-index)
    (should mindmapper--jump-cache)
    (mindmapper-view--goto-path '(root 0))
    (mindmapper-view-add-child "CacheChild")
    (should-not mindmapper--jump-cache)
    (should (assoc "CacheChild ‹ Alpha ‹ Root" (mindmapper--jump-index)))))

(ert-deftest mindmapper-view-jump-cache-invalidates-on-tag ()
  (mindmapper-view-test-with-view
      "Root\n  Alpha\n"
    (mindmapper--jump-index)
    (mindmapper-view--goto-path '(root 0))
    (mindmapper-tag-node "cachetag")
    (should-not mindmapper--jump-cache)
    (mindmapper--jump-index)
    (should (member "cachetag" mindmapper--jump-cache-all-tags))))

(ert-deftest mindmapper-view-source-jump ()
  (mindmapper-view-test-with-view
      "Root\n  Alpha\n    A1\n"
    (mindmapper-view--goto-path '(root 0 0))
    (mindmapper-view-source)
    (should (eq (current-buffer) source))
    (should (string-match-p "A1" (thing-at-point 'line t)))))

(ert-deftest mindmapper-view-incremental-focus-matches-full-focus ()
  "Incremental auto-expand must reproduce a full `mindmapper--focus-path'."
  (mindmapper-view-test-with-view
      "Root\n  A\n    A1\n    A2\n  B\n    B1\n  C\n"
    (cl-labels ((keys ()
                  (sort (let (ks)
                          (maphash (lambda (k _) (push (copy-sequence k) ks))
                                   mindmapper--collapsed)
                          ks)
                        (lambda (a b)
                          (string< (format "%S" a) (format "%S" b))))))
      ;; First jump does a full focus, the second one is incremental.
      (mindmapper-view--goto-path '(root 0))
      (mindmapper-view--goto-path '(root 1 0))
      (let ((incremental (keys))
            (text (buffer-string)))
        (mindmapper--focus-path '(root 1 0))
        (mindmapper-view--redraw '(root 1 0))
        (should (equal incremental (keys)))
        (should (equal text (buffer-string)))))))

(ert-deftest mindmapper-view-tagging-displays-and-removes-tag ()
  (mindmapper-view-test-with-view
      "Root\n  Alpha\n  Beta\n"
    (mindmapper-view--goto-path '(root 0))
    (mindmapper-tag-node "security")
    (should (string-match-p "#security" (buffer-string)))
    (goto-char (point-min))
    (search-forward "#security")
    (let ((face (get-text-property (1- (point)) 'face)))
      (should (memq 'mindmapper-tag
                    (if (listp face) face (list face)))))
    (should (eq (face-attribute 'mindmapper-tag :inherit nil t)
                'font-lock-constant-face))
    (should (equal '("security")
                   (gethash '("Root" "Alpha") (mindmapper--read-tags file))))
    (let ((current-prefix-arg '(4)))
      (cl-letf (((symbol-function 'completing-read-multiple)
                 (lambda (&rest _) '("security"))))
        (call-interactively #'mindmapper-tag-node)))
    (should-not (string-match-p "#security" (buffer-string)))
    (should-not (gethash '("Root" "Alpha") (mindmapper--read-tags file)))))

(ert-deftest mindmapper-view-imenu-supports-tag-filter ()
  (mindmapper-view-test-with-view
      "Root\n  Alpha\n  Beta\n"
    (unless mindmapper--tags
      (setq-local mindmapper--tags (make-hash-table :test 'equal)))
    (puthash '("Root" "Alpha") '("foo") mindmapper--tags)
    (puthash '("Root" "Beta") '("foo" "bar") mindmapper--tags)
    (let ((calls 0))
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (_prompt _collection &rest _)
                   (setq calls (1+ calls))
                   (cond
                    ((= calls 1) "t:foo,")
                    ((= calls 2) "t:foo,")
                    (t "Alpha ‹ Root")))))
        (mindmapper-view-imenu))
      (should (= 3 calls))
      (should (equal '(root 0) mindmapper-view--active))
      (should (string-match-p "Alpha" (buffer-string))))))

(ert-deftest mindmapper-view-tag-command-stays-in-view ()
  (mindmapper-view-test-with-view
      "Root\n  Alpha\n  Beta\n"
    (mindmapper-view--goto-path '(root 0))
    (let ((buffer (current-buffer))
          (view-redraws 0))
      (cl-letf (((symbol-function 'mindmapper-view--redraw)
                 (lambda (&rest _) (setq view-redraws (1+ view-redraws))))
                ((symbol-function 'completing-read)
                 (lambda (&rest _) "security")))
        (execute-kbd-macro (kbd "t")))
      (should (eq buffer (current-buffer)))
      (should (eq major-mode 'mindmapper-view-mode))
      (should (>= view-redraws 1)))))

(ert-deftest mindmapper-view-d-edits-detail-under-node ()
  (mindmapper-view-test-with-view
      "Root\n  Alpha\n  Beta\n"
    (mindmapper-view--goto-path '(root 0))
    (cl-letf (((symbol-function 'read-string)
               (lambda (&rest _) "Commentary text.")))
      (execute-kbd-macro (kbd "d")))
    (should (equal "Commentary text."
                   (gethash '("Root" "Alpha") (mindmapper--read-details file))))
    (should (string-match-p "Alpha" (buffer-string)))
    (should (string-match-p "Commentary text." (buffer-string)))
    (should-not (string-match-p "Alpha: Commentary" (buffer-string)))
    (with-temp-buffer
      (insert-file-contents file)
      (should (string-match-p "Commentary" (buffer-string))))
    (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "")))
      (execute-kbd-macro (kbd "d")))
    (should-not (string-match-p "Commentary" (buffer-string)))))

(ert-deftest mindmapper-view-link-stores-and-displays-count ()
  (mindmapper-view-test-with-view
      "Root\n  Alpha\n  Beta\n"
    (mindmapper-view--goto-path '(root 0))
    (mindmapper--jump-index)
    (let (prompt)
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (p &rest _) (setq prompt p) "Beta ‹ Root")))
        (mindmapper-view-link-node nil))
      (should (string-prefix-p "Link to node" prompt))
      (should-not (string-match-p "Done" prompt)))
    (let (prompt)
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (p &rest _) (setq prompt p) "")))
        (mindmapper-view-link-node '(4)))
      (should (string-match-p "RET finishes" prompt)))
    (should (equal '(("Root" "Beta"))
                   (gethash '("Root" "Alpha") (mindmapper--read-links file))))
    (should (equal '(("Root" "Alpha"))
                   (gethash '("Root" "Beta") (mindmapper--read-links file))))
    (should (string-match-p "1 link" (buffer-string)))
    (let ((pos (1+ (string-match "1 link" (buffer-string)))))
      (should (eq (get-text-property pos 'face) 'mindmapper-view-node)))
    ;; The link count is metadata, not part of the source label.
    (with-temp-buffer
      (insert-file-contents file)
      (should-not (string-match-p "1 link" (buffer-string))))))

(ert-deftest mindmapper-view-link-view-navigates-then-ret-selects ()
  (mindmapper-view-test-with-view
      "Root\n  Alpha\n  Beta\n  Gamma\n"
    (mindmapper-view--goto-path '(root 0))
    (mindmapper--jump-index)
    (let ((answers '("Beta ‹ Root" "Gamma ‹ Root" "")))
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (&rest _) (pop answers))))
        (mindmapper-view-link-node '(4))))
    (mindmapper-view-toggle-links)
    (should mindmapper-view--link-view)
    (should (string-match-p "Alpha" (buffer-string)))
    (should (string-match-p "Beta" (buffer-string)))
    (should (string-match-p "Gamma" (buffer-string)))
    (should-not (string-match-p "Root" (buffer-string)))
    ;; Moving inside the graph does not leave it.
    (mindmapper-view-next-node)
    (should mindmapper-view--link-view)
    (should (equal '(root 1) mindmapper-view--active))
    (should-not (string-match-p "Root" (buffer-string)))
    ;; RET selects the node and returns to the full graph focused on it.
    (execute-kbd-macro (kbd "RET"))
    (should-not mindmapper-view--link-view)
    (should (equal '(root 1) mindmapper-view--active))
    (should (string-match-p "Root" (buffer-string)))
    ;; Beta has a single link (Alpha): L jumps straight there.
    (mindmapper-view-toggle-links)
    (should-not mindmapper-view--link-view)
    (should (equal '(root 0) mindmapper-view--active))))

(ert-deftest mindmapper-view-multi-link-stops-on-empty-input ()
  (mindmapper-view-test-with-view
      "Root\n  Alpha\n  Beta\n  Gamma\n"
    (mindmapper-view--goto-path '(root))
    (mindmapper--jump-index)
    (let ((answers '("Alpha ‹ Root" "Beta ‹ Root" "")))
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (&rest _) (pop answers))))
        (mindmapper-view-link-node '(4))))
    (let ((links (gethash '("Root") (mindmapper--read-links file))))
      (should (= 2 (length links)))
      (should (member '("Root" "Alpha") links))
      (should (member '("Root" "Beta") links)))
    (should-not (gethash '("Root" "Gamma") (mindmapper--read-links file)))))

(ert-deftest mindmapper-view-delete-and-rename-update-links ()
  (mindmapper-view-test-with-view
      "Root\n  Alpha\n  Beta\n"
    (mindmapper-view--goto-path '(root 0))
    (mindmapper--jump-index)
    (cl-letf (((symbol-function 'completing-read)
               (lambda (&rest _) "Beta ‹ Root")))
      (mindmapper-view-link-node nil))
    (mindmapper-view-rename-node "Renamed")
    (let ((table (mindmapper--read-links file)))
      (should (gethash '("Root" "Renamed") table))
      (should (gethash '("Root" "Beta") table))
      (should-not (gethash '("Root" "Alpha") table)))
    (let ((mindmapper-delete-confirm nil))
      (mindmapper-view--goto-path '(root 0))
      (mindmapper-view-delete-node))
    (let ((table (mindmapper--read-links file)))
      (should-not (gethash '("Root" "Renamed") table))
      (should-not (gethash '("Root" "Beta") table)))))

(ert-deftest mindmapper-view-q-leaves-link-graph ()
  (mindmapper-view-test-with-view
      "Root\n  Alpha\n  Beta\n"
    (mindmapper-view--goto-path '(root))
    (mindmapper--jump-index)
    (let ((answers '("Alpha ‹ Root" "Beta ‹ Root" "")))
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (&rest _) (pop answers))))
        (mindmapper-view-link-node '(4))))
    (mindmapper-view-toggle-links)
    (should mindmapper-view--link-view)
    (execute-kbd-macro (kbd "q"))
    (should-not mindmapper-view--link-view)
    (should (string-match-p "Root" (buffer-string)))))

(ert-deftest mindmapper-view-centers-active-in-link-view ()
  (mindmapper-view-test-with-view
      "Root\n  Alpha\n  Beta\n  Gamma\n"
    (should mindmapper-view-center-selected)
    (mindmapper-view--goto-path '(root 0))
    (mindmapper--jump-index)
    (let ((answers '("Beta ‹ Root" "Gamma ‹ Root" "")))
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (&rest _) (pop answers))))
        (mindmapper-view-link-node '(4))))
    (mindmapper-view-toggle-links)
    (let ((centers 0))
      (cl-letf (((symbol-function 'mindmapper-view--center)
                 (lambda () (setq centers (1+ centers)))))
        (mindmapper-view--goto-path '(root 1))
        (should (>= centers 1))
        (let ((mindmapper-view-center-selected nil)
              (centers 0))
          (mindmapper-view--goto-path '(root 1))
          (should (= centers 0)))))))

(ert-deftest mindmapper-view-center-view-pads-the-whole-display ()
  (mindmapper-view-test-with-view
      "Root\n  Alpha\n  Beta\n"
    (should mindmapper-view-center-view)
    (should mindmapper-view--view-window-size)
    (let ((centered (buffer-string)))
      ;; Blank rows above the graph and full-width margins around it.
      (should (string-match-p "\\` +\\'" (car (split-string centered "\n"))))
      (should (> (length (car (split-string centered "\n"))) 40)))
    (let ((mindmapper-view-center-view nil))
      (mindmapper-view--redraw '(root))
      (should-not (string-match-p "\\` +\\'" (car (split-string (buffer-string) "\n"))))
      (should (< (length (car (split-string (buffer-string) "\n"))) 40)))))

(ert-deftest mindmapper-view-overflow-breadcrumb-parent ()
  (let* ((parts (list "Root"))
         (path '(root)))
    (dotimes (i 14)
      (setq parts (append parts (list (concat (make-string (* 2 (1+ i)) ?\s)
                                             (format "Long label number %d" i)))))
      (setq path (append path (list 0))))
    (mindmapper-view-test-with-view
        (mapconcat #'identity parts "\n")
      (should mindmapper-view-breadcrumb-parent)
      (mindmapper-view--goto-path path)
      (should (equal path mindmapper-view--active))
      (should (= 2 (length mindmapper-view--nodes)))
      (let ((pseudo (car mindmapper-view--nodes)))
        (should-not (mindmapper-view-node-path pseudo))
        (should (equal "Root" (string-trim (car (mindmapper-view-node-lines pseudo)))))
        (let ((pos (string-match "│" (buffer-string))))
          (should pos)
          (should (eq (get-text-property (1+ pos) 'face)
                      'mindmapper-view-connector))))
      (should-not (car mindmapper-view--view-overflow))
      (let ((window (get-buffer-window (current-buffer) t)))
        (should window)
        (should (= 0 (window-hscroll window)))))))

(ert-deftest mindmapper-view-overflow-scrolls-when-breadcrumb-disabled ()
  (let* ((parts (list "Root"))
         (path '(root)))
    (dotimes (i 14)
      (setq parts (append parts (list (concat (make-string (* 2 (1+ i)) ?\s)
                                             (format "Long label number %d" i)))))
      (setq path (append path (list 0))))
    (let ((mindmapper-view-breadcrumb-parent nil))
      (mindmapper-view-test-with-view
          (mapconcat #'identity parts "\n")
        (should (car mindmapper-view--view-overflow))
        (mindmapper-view--goto-path path)
        (let ((window (get-buffer-window (current-buffer) t)))
          (should window)
          (should (> (window-hscroll window) 0)))))))

(ert-deftest mindmapper-view-overflow-breadcrumb-keeps-siblings ()
  (let* ((parts (list "Root"))
         (path '(root)))
    (dotimes (i 10)
      (setq parts (append parts (list (concat (make-string (* 2 (1+ i)) ?\s)
                                             (format "Long chain label %d" i)))))
      (setq path (append path (list 0))))
    ;; One sibling of the active node, under the same parent.
    (let ((parent (butlast path))
          (sibling-path (append (butlast path) (list 1))))
      (setq parts (append parts (list (concat (make-string (* 2 (1- (length path))) ?\s)
                                             "Parent sibling"))))
      (mindmapper-view-test-with-view
          (mapconcat #'identity parts "\n")
        (mindmapper-view--goto-path path)
        (should (equal path mindmapper-view--active))
        (should (string-match-p "│" (buffer-string)))
        (should (string-match-p "Parent sibling" (buffer-string)))
        (should (member sibling-path
                        (mapcar #'mindmapper-view-node-path
                                mindmapper-view--nodes)))
        (should (= 2 (length (cl-remove-if-not
                              #'mindmapper-view-node-path
                              mindmapper-view--nodes))))))))

(ert-deftest mindmapper-view-breadcrumb-many-earlier-siblings-stay-nonnegative ()
  (let* ((label "A very long label that forces horizontal overflow indeed")
         (parts (list "Root"
                      (concat "  " label)
                      (concat "    " label)))
         (active-path '(root 0 0 10)))
    (dotimes (_ 10)
      (setq parts (append parts (list (concat "      " label)))))
    (setq parts (append parts (list (concat "      " label " ACTIVE"))))
    (mindmapper-view-test-with-view
        (mapconcat #'identity parts "\n")
      (mindmapper-view--goto-path active-path)
      (should (equal active-path mindmapper-view--active))
      (should (cl-every (lambda (node)
                          (>= (mindmapper-view-node-y node) 0))
                        mindmapper-view--nodes)))))

(ert-deftest mindmapper-view-breadcrumb-siblings-keep-order-and-position ()
  (let* ((long "A very long ancestor label that overflows the window")
         (parts (list "Root"
                      (concat "  " long)
                      (concat "    " long)
                      (concat "      " long)))
         (parent-path '(root 0 0 0))
         (paths (cl-loop for i from 0 below 4
                         collect (append parent-path (list i)))))
    (dotimes (i 4)
      (setq parts (append parts (list (concat "        Sibling " (number-to-string i))))))
    (mindmapper-view-test-with-view
        (mapconcat #'identity parts "\n")
      (mindmapper-view--goto-path (nth 2 paths))
      (should (equal (nth 2 paths) mindmapper-view--active))
      (should (equal paths
                     (mapcar #'mindmapper-view-node-path
                             (cl-remove-if-not #'mindmapper-view-node-path
                                               mindmapper-view--nodes))))
      (let ((before (mapcar (lambda (node)
                              (list (mindmapper-view-node-path node)
                                    (mindmapper-view-node-x node)
                                    (mindmapper-view-node-y node)))
                            mindmapper-view--nodes)))
        (mindmapper-view--goto-path (nth 3 paths))
        (should (equal before
                       (mapcar (lambda (node)
                                 (list (mindmapper-view-node-path node)
                                       (mindmapper-view-node-x node)
                                       (mindmapper-view-node-y node)))
                               mindmapper-view--nodes)))))))

(ert-deftest mindmapper-view-breadcrumb-rail-has-no-gaps ()
  (let* ((long "A long ancestor label that forces overflow")
         (parts (list "Root"
                      (concat "  " long)
                      (concat "    " long)
                      (concat "      " long)))
         (parent-path '(root 0 0 0)))
    (dotimes (i 8)
      (setq parts (append parts (list (concat "        Sibling "
                                              (number-to-string i))))))
    (mindmapper-view-test-with-view
        (mapconcat #'identity parts "\n")
      (mindmapper-view--goto-path (append parent-path (list 3)))
      (let* ((pseudo (car mindmapper-view--nodes))
             (rail-x (+ (mindmapper-view-node-x pseudo)
                        (mindmapper-view-node-w pseudo) -1))
             (rows (mapcar #'mindmapper-view--connector-row
                           (mindmapper-view-node-children pseudo)))
             (last-row (max (apply #'max rows)
                            (+ (mindmapper-view-node-y pseudo)
                               (mindmapper-view-node-h pseudo) -1)))
             (lines (split-string (buffer-string) "\n")))
        (cl-loop for row from (mindmapper-view-node-y pseudo) to last-row
                 do (should (member (aref (nth row lines) rail-x)
                                    '(?│ ?├ ?└))))))))

(ert-deftest mindmapper-view-copy-node ()
  (mindmapper-view-test-with-view
      "Root\n  Alpha\n    A1\n  Beta\n"
    (mindmapper-view--goto-path '(root 0))
    (unless mindmapper--details
      (setq-local mindmapper--details (make-hash-table :test 'equal)))
    (puthash '("Root" "Alpha") "Alpha's detailed note." mindmapper--details)
    (let ((kill-ring nil))
      (mindmapper-view-copy-node)
      (should (equal "Alpha" (current-kill 0))))
    (let ((kill-ring nil))
      (mindmapper-view-copy-node '(4))
      (should (equal "Alpha\nAlpha's detailed note." (current-kill 0))))
    (mindmapper-view--goto-path '(root 1))
    (let ((kill-ring nil))
      (mindmapper-view-copy-node '(4))
      (should (equal "Beta" (current-kill 0))))))

(ert-deftest mindmapper-view-copy-code-node-yanks-body ()
  (mindmapper-view-test-with-view
      "Root\n  Code: bash\n    | echo hi\n    | echo bye\n  Beta\n"
    (mindmapper-view--goto-path '(root 0))
    (let ((kill-ring nil))
      (mindmapper-view-copy-node)
      (should (equal "echo hi\necho bye" (current-kill 0))))
    (let ((kill-ring nil))
      (mindmapper-view-copy-node '(4))
      (should (equal "echo hi\necho bye" (current-kill 0))))
    (unless mindmapper--details
      (setq-local mindmapper--details (make-hash-table :test 'equal)))
    (puthash '("Root" "Code: bash") "Code note." mindmapper--details)
    (let ((kill-ring nil))
      (mindmapper-view-copy-node '(4))
      (should (equal "echo hi\necho bye\nCode note." (current-kill 0))))))

(ert-deftest mindmapper-view-yank-list-as-children ()
  (mindmapper-view-test-with-view
      "Root\n  Alpha\n  Beta\n"
    (mindmapper-view--goto-path '(root 0))
    (let ((kill-ring
           (list (concat
                  "  ◦ _IO(type, nr) — no argument\n"
                  "  ◦ _IOR(type, nr, type) — kernel reads/writes to userspace\n"
                  "  ◦ _IOW(type, nr, type) — userspace writes to kernel\n"
                  "  ◦ _IOWR(type, nr, type) — bidirectional\n"))))
      (execute-kbd-macro (kbd "C-y")))
    (should
     (equal
      '("Root"
        ("Alpha"
         ("_IO(type, nr) — no argument")
         ("_IOR(type, nr, type) — kernel reads/writes to userspace")
         ("_IOW(type, nr, type) — userspace writes to kernel")
         ("_IOWR(type, nr, type) — bidirectional"))
        ("Beta"))
      (mindmapper-view-test--labels (mindmapper-parse-file file))))
    (should (equal '(root 0 0) mindmapper-view--active))
    (should (= 4 (length (mindmapper-node-children
                          (mindmapper--node-at '(root 0))))))))

(ert-deftest mindmapper-view-yank-list-item-types-and-nesting ()
  (mindmapper-view-test-with-view
      "Root\n  Alpha\n  Beta\n"
    (mindmapper-view--goto-path '(root 0))
    (let ((kill-ring
           (list (concat
                  "  1. First item\n"
                  "     ◦ Nested bullet\n"
                  "     • Another nested\n"
                  "  2) Second item\n"
                  "  - [x] Checked task\n"
                  "  ☐ Open task\n"
                  "  (a) Lettered\n"))))
      (mindmapper-view-yank))
    (should
     (equal
      '("Root"
        ("Alpha"
         ("First item" ("Nested bullet") ("Another nested"))
         ("Second item")
         ("Checked task")
         ("Open task")
         ("Lettered"))
        ("Beta"))
      (mindmapper-view-test--labels (mindmapper-parse-file file))))
    (let ((first (mindmapper--node-at '(root 0 0))))
      (should (equal "First item" (mindmapper-node-label first)))
      (should (equal '("Nested bullet" "Another nested")
                     (mapcar #'mindmapper-node-label
                             (mindmapper-node-children first)))))))

(ert-deftest mindmapper-view-yank-rejects-non-list ()
  (mindmapper-view-test-with-view
      "Root\n  Alpha\n"
    (mindmapper-view--goto-path '(root 0))
    (let ((kill-ring (list "just some plain text\n")))
      (should-error (mindmapper-view-yank) :type 'user-error))
    (should (equal '("Root" ("Alpha"))
                   (mindmapper-view-test--labels (mindmapper-parse-file file))))))

(ert-deftest mindmapper-view-desktop-registered ()
  (should (eq (cdr (assq 'mindmapper-view-mode desktop-buffer-mode-handlers))
              #'mindmapper-view--desktop-restore))
  (mindmapper-view-test-with-view
      "Root\n  Alpha\n  Beta\n"
    (should (eq desktop-save-buffer #'mindmapper-view--desktop-save))
    (should (desktop-save-buffer-p nil (buffer-name)
                                   'mindmapper-view-mode))))

(ert-deftest mindmapper-view-desktop-roundtrip ()
  (let* ((dir (make-temp-file "mindmapper-view-desktop-" t))
         (file (expand-file-name "map.org" dir))
         (source nil)
         (view nil)
         (mindmapper-view-auto-expand-child nil))
    (write-region
     (mindmapper-view-test--org-map
      "Root\n  Alpha\n    A1\n  Beta\n    B1\n  Gamma\n    G1\n")
     nil file nil 'silent)
    (unwind-protect
        (progn
          (setq source (find-file-noselect file)
                view (mindmapper-view source t))
          (let (state restored)
            (with-current-buffer view
              (mindmapper-view--goto-path '(root 1))
              (mindmapper-view-toggle-mark)
              (mindmapper-view--goto-path '(root 1))
              (setq mindmapper--collapsed (make-hash-table :test 'equal))
              (puthash '(root 1) t mindmapper--collapsed)
              (puthash '(root 2) t mindmapper--collapsed)
              (setq-local mindmapper-view-detail-view nil)
              (setq-local mindmapper-view-detail-current-only nil)
              (setq mindmapper--nav-history '(("Root" "Alpha")
                                               ("Root" "Beta"))
                    mindmapper--nav-index 1)
              (mindmapper-view-toggle-freeform)
              (let ((desktop-dirname dir)
                    (desktop-file-name-format 'absolute))
                (setq state (mindmapper-view--desktop-save dir))))
            (should (equal (plist-get state :file) file))
            (should (equal (plist-get state :active) '("Root" "Beta")))
            (should (plist-get state :freeform))
            (should (equal (plist-get state :nav-history)
                           '(("Root" "Alpha") ("Root" "Beta"))))
            (should (= (plist-get state :nav-index) 1))
            (kill-buffer view)
            (setq view nil)
            (setq restored (mindmapper-view--desktop-restore
                            nil "*Mindmap View: map.org*" state))
            (should (buffer-live-p restored))
            (with-current-buffer restored
              (should (derived-mode-p 'mindmapper-view-mode))
              (should (equal mindmapper--file file))
              (should (equal mindmapper-view--active '(root 1)))
              (should (gethash '(root 1) mindmapper--collapsed))
              (should (gethash '(root 2) mindmapper--collapsed))
              (should mindmapper-view--freeform)
              (should (gethash '(root 1) mindmapper--marked))
              (should (gethash '(root 1 0) mindmapper--marked))
              (should-not mindmapper-view-detail-view)
              (should-not mindmapper-view-detail-current-only)
              (should (equal mindmapper--nav-history
                             '(("Root" "Alpha") ("Root" "Beta"))))
              (should (= mindmapper--nav-index 1))
              (should (string-match-p "Beta" (buffer-string)))
              (should-not (string-match-p "Alpha" (buffer-string))))
            (setq view restored)))
      (when (buffer-live-p view) (kill-buffer view))
      (when (buffer-live-p source) (kill-buffer source))
      (delete-directory dir t))))

(ert-deftest mindmapper-view-desktop-preserves-link-view ()
  (let* ((dir (make-temp-file "mindmapper-view-desktop-link-" t))
         (file (expand-file-name "map.org" dir))
         (source nil)
         (view nil)
         (mindmapper-view-auto-expand-child nil))
    (write-region (mindmapper-view-test--org-map
                   "Root\n  Alpha\n  Beta\n  Gamma\n")
                  nil file nil 'silent)
    (mindmapper--add-link file '("Root" "Alpha") '("Root" "Beta"))
    (mindmapper--add-link file '("Root" "Alpha") '("Root" "Gamma"))
    (unwind-protect
        (progn
          (setq source (find-file-noselect file)
                view (mindmapper-view source t))
          (let (state restored)
            (with-current-buffer view
              (mindmapper-view--goto-path '(root 0))
              (mindmapper-view-toggle-links)
              (should (equal mindmapper-view--link-view '(root 0)))
              (let ((desktop-dirname dir)
                    (desktop-file-name-format 'absolute))
                (setq state (mindmapper-view--desktop-save dir))))
            (should (equal (plist-get state :active) '("Root" "Alpha")))
            (should (equal (plist-get state :link-view)
                           '("Root" "Alpha")))
            (kill-buffer view)
            (setq view nil)
            (setq restored (mindmapper-view--desktop-restore
                            nil "*Mindmap View: map.org*" state))
            (with-current-buffer restored
              (should (equal mindmapper-view--link-view '(root 0)))
              (should (equal mindmapper-view--active '(root 0)))
              (should (string-match-p "Beta" (buffer-string)))
              (should (string-match-p "Gamma" (buffer-string))))
            (setq view restored)))
      (when (buffer-live-p view) (kill-buffer view))
      (when (buffer-live-p source) (kill-buffer source))
      (delete-directory dir t))))

(ert-deftest mindmapper-view-focus-skips-out-of-focus-subtrees ()
  (mindmapper-view-test-with-view
      "Root\n  Alpha\n    A1\n  Beta\n    B1\n"
    (mindmapper-view--goto-path '(root 0))
    (should (equal '(root 0) mindmapper-view--focus-canonical))
    ;; Even if the sibling branch is marked open, focus scope must keep
    ;; its descendants out of the layout.
    (remhash '(root 1) mindmapper--collapsed)
    (let ((built nil)
          (orig (symbol-function 'mindmapper-view--build)))
      (cl-letf (((symbol-function 'mindmapper-view--build)
                 (lambda (node path &optional no-children)
                   (push (copy-sequence path) built)
                   (funcall orig node path no-children))))
        (mindmapper-view--redraw '(root 0)))
      (should-not (member '(root 1 0) built))
      (should (string-match-p "Beta" (buffer-string)))
      (should-not (string-match-p "B1" (buffer-string))))))

(ert-deftest mindmapper-view-narrow-skips-outside-subtrees ()
  (mindmapper-view-test-with-view
      "Root\n  Alpha\n    A1\n  Beta\n    B1\n"
    (mindmapper-view--goto-path '(root 0))
    (mindmapper-view-narrow-to-subtree)
    (let ((built nil)
          (orig (symbol-function 'mindmapper-view--build)))
      (cl-letf (((symbol-function 'mindmapper-view--build)
                 (lambda (node path &optional no-children)
                   (push (copy-sequence path) built)
                   (funcall orig node path no-children))))
        (mindmapper-view--redraw '(root 0)))
      (should built)
      (should (cl-every (lambda (path)
                          (mindmapper--path-prefix-p '(root 0) path))
                        built))
      (should-not (string-match-p "Beta" (buffer-string)))
      (should-not (string-match-p "B1" (buffer-string))))))

(ert-deftest mindmapper-view-skips-source-scan-when-point-unchanged ()
  (let* ((dir (make-temp-file "mindmapper-view-source-skip-" t))
         (file (expand-file-name "map.org" dir))
         (source nil)
         (view nil)
         (scans 0))
    (write-region (concat "# -*- mode: mindmapper-org; -*-\n"
                          "* Root\n** Alpha\n** Beta\n")
                  nil file nil 'silent)
    (unwind-protect
        (progn
          (setq source (find-file-noselect file)
                view (mindmapper-view source t))
          (let ((orig (symbol-function 'mindmapper--org-point-path)))
            (cl-letf (((symbol-function 'mindmapper--org-point-path)
                       (lambda ()
                         (setq scans (1+ scans))
                         (funcall orig))))
              (with-current-buffer view
                (mindmapper-view--sync-from-source-point)
                (should (= scans 0))
                (with-current-buffer source
                  (goto-char (point-min))
                  (search-forward "** Alpha")
                  (beginning-of-line))
                (mindmapper-view--sync-from-source-point)
                (should (= scans 1))
                (mindmapper-view--sync-from-source-point)
                (should (= scans 1))))))
      (when (buffer-live-p view) (kill-buffer view))
      (when (buffer-live-p source) (kill-buffer source))
      (delete-directory dir t))))

(ert-deftest mindmapper-view-active-move-does-not-redraw-without-details ()
  (mindmapper-view-test-with-view
      "Root\n  Alpha\n  Beta\n"
    (mindmapper-view--goto-path '(root 0))
    (let ((redraws 0))
      (cl-letf (((symbol-function 'mindmapper-view--redraw)
                 (lambda (&rest _) (setq redraws (1+ redraws)))))
        (mindmapper-view--goto-path '(root 1))
        (should (= redraws 0))
        (should (equal '(root 1) mindmapper-view--active))
        (goto-char (car (gethash '(root 0) mindmapper-view--ranges)))
        (mindmapper-view--update-overlay)
        (should (= redraws 0))
        (should (equal '(root 0) mindmapper-view--active))))))

(ert-deftest mindmapper-view-parses-structured-annotations-once ()
  (let* ((dir (make-temp-file "mindmapper-view-parse-once-" t))
         (file (expand-file-name "map.org" dir))
         (source nil)
         (view nil)
         (annotation-reads 0)
         (parses 0))
    (write-region (concat "# -*- mode: mindmapper-org; -*-\n"
                          "* Root\n:PROPERTIES:\n:ID: r\n:END:\n"
                          "** Alpha :t1:\n:PROPERTIES:\n:ID: a\n"
                          ":END:\nAlpha detail\n")
                  nil file nil 'silent)
    (unwind-protect
        (progn
          (setq source (find-file-noselect file))
          (let ((orig-ann (symbol-function 'mindmapper--org-tree-annotations))
                (orig-parse (symbol-function 'mindmapper-parse-string)))
            (cl-letf (((symbol-function 'mindmapper--org-tree-annotations)
                       (lambda (f)
                         (setq annotation-reads (1+ annotation-reads))
                         (funcall orig-ann f)))
                      ((symbol-function 'mindmapper-parse-string)
                       (lambda (&rest args)
                         (setq parses (1+ parses))
                         (apply orig-parse args))))
              (setq view (mindmapper-view source t))
              (should (= 1 annotation-reads))
              (should (= 1 parses))
              (with-current-buffer view
                (should (equal "Alpha detail"
                               (gethash '("Root" "Alpha")
                                        mindmapper--details)))
                (should (equal '("t1")
                               (gethash '("Root" "Alpha")
                                        mindmapper--tags)))
                (mindmapper-view-refresh))
              (should (= 2 annotation-reads))
              (should (= 2 parses)))))
      (when (buffer-live-p view) (kill-buffer view))
      (when (buffer-live-p source) (kill-buffer source))
      (delete-directory dir t))))

(ert-deftest mindmapper-view-initial-render-respects-node-limit ()
  (let* ((lines (list "Root"))
         (text nil))
    (dotimes (i 150)
      (push (format "  Child %d" i) lines))
    (setq text (concat (mapconcat #'identity (nreverse lines) "\n") "\n"))
    (mindmapper-view-test-with-view
        text
      (should (<= (length mindmapper-view--nodes)
                  mindmapper-view-max-expanded-nodes))
      (should (<= mindmapper-view--visible-total
                  mindmapper-view-max-expanded-nodes)))))

(ert-deftest mindmapper-view-toggle-refuses-past-node-limit ()
  (let* ((lines (list "Root" "  Big")) text)
    (dotimes (i 120)
      (setq lines (append lines (list (format "    Leaf %d" i)))))
    (setq lines (append lines (list "  Small")))
    (setq text (concat (mapconcat #'identity lines "\n") "\n"))
    (mindmapper-view-test-with-view
        text
      (let ((mindmapper-view-auto-expand-child nil))
        (puthash '(root 0) t mindmapper--collapsed)
        (mindmapper-view--redraw '(root))
        (mindmapper-view--goto-path '(root 0))
        (should (gethash '(root 0) mindmapper--collapsed))
        (mindmapper-view-toggle-node)
        (should (gethash '(root 0) mindmapper--collapsed))
        (should (<= (length mindmapper-view--nodes)
                    mindmapper-view-max-expanded-nodes))))))

(ert-deftest mindmapper-view-expand-all-respects-node-limit ()
  (let* ((lines (list "Root" "  Big")) text)
    (dotimes (i 150)
      (setq lines (append lines (list (format "    Leaf %d" i)))))
    (setq text (concat (mapconcat #'identity lines "\n") "\n"))
    (mindmapper-view-test-with-view
        text
      (mindmapper-view-fold-all)
      (mindmapper-view-expand-all)
      (should (<= (length mindmapper-view--nodes)
                  mindmapper-view-max-expanded-nodes))
      (should (<= mindmapper-view--visible-total
                  mindmapper-view-max-expanded-nodes)))))

(ert-deftest mindmapper-view-expand-subtree-respects-node-limit ()
  (let* ((lines (list "Root" "  Big")) text)
    (dotimes (i 150)
      (setq lines (append lines (list (format "    Leaf %d" i)))))
    (setq text (concat (mapconcat #'identity lines "\n") "\n"))
    (mindmapper-view-test-with-view
        text
      (let ((mindmapper-view-auto-expand-child nil))
        (puthash '(root 0) t mindmapper--collapsed)
        (mindmapper-view--redraw '(root))
        (mindmapper-view--goto-path '(root 0))
        (mindmapper-view-expand-subtree)
        (should (<= (length mindmapper-view--nodes)
                    mindmapper-view-max-expanded-nodes))
        (should (<= mindmapper-view--visible-total
                    mindmapper-view-max-expanded-nodes))))))

(ert-deftest mindmapper-view-expand-refuses-at-exact-node-limit ()
  (let* ((make-text
          (lambda (leaf-count)
            (let ((lines (list "Root" "  Big")))
              (dotimes (i leaf-count)
                (setq lines (append lines (list (format "    Leaf %d" i)))))
              (concat (mapconcat #'identity lines "\n") "\n")))))
    ;; 1 root + 1 Big + 38 leaves = 40 visible nodes: refuse.
    (mindmapper-view-test-with-view
        (funcall make-text 38)
      (mindmapper-view-fold-all)
      (should (gethash '(root 0) mindmapper--collapsed))
      (mindmapper-view-expand-all)
      (should (gethash '(root 0) mindmapper--collapsed))
      (let ((mindmapper-view-auto-expand-child nil))
        (mindmapper-view--goto-path '(root 0))
        (mindmapper-view-expand-subtree)
        (should (gethash '(root 0) mindmapper--collapsed))
        (mindmapper-view-toggle-node)
        (should (gethash '(root 0) mindmapper--collapsed))))
    ;; 39 total nodes is below the refusal threshold.
    (mindmapper-view-test-with-view
        (funcall make-text 37)
      (mindmapper-view-fold-all)
      (mindmapper-view-expand-all)
      (should-not (gethash '(root 0) mindmapper--collapsed))
      (should (= 39 (length mindmapper-view--nodes))))))

(ert-deftest mindmapper-view-add-sibling-fails-before-prompt-at-root ()
  (mindmapper-view-test-with-view
      "Root\n  Alpha\n"
    (mindmapper-view--goto-path '(root))
    (let ((prompted nil))
      (cl-letf (((symbol-function 'read-string)
                 (lambda (&rest _)
                   (setq prompted t)
                   "Should not be read")))
        (should-error (call-interactively #'mindmapper-view-add-sibling)
                      :type 'user-error))
      (should-not prompted))))

(ert-deftest mindmapper-view-add-refuses-at-node-limit ()
  (let* ((lines (list "Root")))
    (dotimes (i 38)
      (setq lines (append lines (list (format "  Leaf %d" i)))))
    (mindmapper-view-test-with-view
        (mapconcat #'identity lines "\n")
      (mindmapper-view--goto-path '(root 0))
      (let ((before (mindmapper-count-nodes (mindmapper-parse-file file))))
        (should-error (mindmapper-view-add-child "Overflow")
                      :type 'user-error)
        (should (= before (mindmapper-count-nodes (mindmapper-parse-file file))))))))

(ert-deftest mindmapper-view-truncated-view-navigates-to-last-sibling ()
  (let* ((lines (list "Root")))
    (dotimes (i 45)
      (setq lines (append lines (list (format "  Leaf %d" i)))))
    (mindmapper-view-test-with-view
        (mapconcat #'identity lines "\n")
      (should mindmapper-view--truncated)
      (should (string-match-p "limited" header-line-format))
      (should (<= (length mindmapper-view--nodes)
                  mindmapper-view-max-expanded-nodes))
      (mindmapper-view--redraw '(root))
      (mindmapper-view--goto-path '(root 44))
      (should (equal '(root 44) mindmapper-view--active))
      (should (gethash '(root 44) mindmapper-view--ranges)))))

(ert-deftest mindmapper-view-detail-lines-are-capped ()
  (let ((lines nil))
    (dotimes (i 60)
      (push (format "Line %d" i) lines))
    (mindmapper-view-test-with-view
        "Root\n  Alpha\n"
      (mindmapper--set-detail file '("Root" "Alpha")
                              (mapconcat #'identity (nreverse lines) "\n"))
      (mindmapper-view-refresh)
      (mindmapper-view--goto-path '(root 0))
      (let* ((node (cl-find '(root 0) mindmapper-view--nodes
                            :key #'mindmapper-view-node-path
                            :test #'equal))
             (node-lines (mindmapper-view-node-lines node))
             (detail-lines (cl-remove-if-not
                            (lambda (line) (string-prefix-p "  " line))
                            node-lines)))
        (should (= (length detail-lines)
                   mindmapper-view-detail-max-lines))
        (should (equal "  …" (car (last detail-lines))))
        (let ((opened nil))
          (cl-letf (((symbol-function 'display-buffer)
                     (lambda (buffer &rest _) (setq opened buffer) buffer)))
            (mindmapper-show-detail))
          (should opened)
          (with-current-buffer opened
            (should (string-match-p "Line 59" (buffer-string)))
            (kill-buffer opened)))))))

(ert-deftest mindmapper-view-detail-and-code-view-remove-emoji ()
  (mindmapper-view-test-with-view
      "Root\n  Alpha\n  Code: bash\n    | echo 👾 hi\n"
    (mindmapper--set-detail file '("Root" "Alpha") "🎉 Party detail")
    (mindmapper-view-refresh)
    (mindmapper-view--goto-path '(root 0))
    (let (opened)
      (cl-letf (((symbol-function 'display-buffer)
                 (lambda (buffer &rest _) (setq opened buffer) buffer)))
        (mindmapper-show-detail))
      (should opened)
      (with-current-buffer opened
        (should-not (string-match-p "🎉" (buffer-string)))
        (should (string-match-p "Party detail" (buffer-string)))
        (kill-buffer opened)))
    (mindmapper-view--goto-path '(root 1))
    (let (opened)
      (cl-letf (((symbol-function 'display-buffer)
                 (lambda (buffer &rest _) (setq opened buffer) buffer)))
        (mindmapper-show-detail))
      (should opened)
      (with-current-buffer opened
        (should-not (string-match-p "👾" (buffer-string)))
        (should (string-match-p "echo hi" (buffer-string)))
        (kill-buffer opened)))))

(ert-deftest mindmapper-view-emoji-strip-preserves-face-properties ()
  (let ((stripped (mindmapper-view--strip-emoji
                   (propertize "👾 #tag" 'face 'mindmapper-tag))))
    (should (equal "#tag" stripped))
    (should (eq (get-text-property 0 'face stripped) 'mindmapper-tag))))

(ert-deftest mindmapper-view-expand-subtree-refuses-without-walking ()
  (let* ((lines (list "Root" "  Big")))
    (dotimes (i 150)
      (setq lines (append lines (list (format "    Leaf %d" i)))))
    (mindmapper-view-test-with-view
        (mapconcat #'identity lines "\n")
      (let ((mindmapper-view-auto-expand-child nil))
        (puthash '(root 0) t mindmapper--collapsed)
        (mindmapper-view--redraw '(root))
        (mindmapper-view--goto-path '(root 0))
        (let ((called 0)
              (orig (symbol-function 'mindmapper--subtree-paths)))
          (cl-letf (((symbol-function 'mindmapper--subtree-paths)
                     (lambda (&rest args)
                       (setq called (1+ called))
                       (apply orig args))))
            (mindmapper-view-expand-subtree))
          (should (= called 0))
          (should (gethash '(root 0) mindmapper--collapsed)))))))

(ert-deftest mindmapper-view-duplicate-labels-edit-correct-node ()
  (mindmapper-view-test-with-view
      "Root\n  Same\n  Same\n"
    (mindmapper-view--goto-path '(root 1))
    (cl-letf (((symbol-function 'read-string)
               (lambda (&rest _) "Second detail")))
      (mindmapper-edit-detail))
    (should (= 1 (how-many "Second detail")))
    (mindmapper-view--goto-path '(root 1))
    (mindmapper-view-todo-toggle)
    (mindmapper-view--goto-path '(root 1))
    (mindmapper-view-rename-node "Other")
    (let* ((tree (mindmapper-parse-file file))
           (children (mindmapper-node-children tree)))
      (should (equal '("Same" "Other")
                     (mapcar #'mindmapper-node-label children)))
      (should (null (mindmapper-node-detail (car children))))
      (should (equal "Second detail"
                     (mindmapper-node-detail (cadr children))))
      (should (null (mindmapper-node-todo (car children))))
      (should (equal "TODO" (mindmapper-node-todo (cadr children)))))))

(ert-deftest mindmapper-view-duplicate-labels-delete-correct-node ()
  (mindmapper-view-test-with-view
      "Root\n  Same\n  Same\n"
    (mindmapper-view--goto-path '(root 1))
    (let ((mindmapper-delete-confirm nil))
      (mindmapper-view-delete-node))
    (let* ((tree (mindmapper-parse-file file))
           (children (mindmapper-node-children tree)))
      (should (= 1 (length children)))
      (should (equal "Same" (mindmapper-node-label (car children)))))))

(ert-deftest mindmapper-view-edit-refuses-after-external-file-change ()
  (mindmapper-view-test-with-view
      "Root\n  Alpha\n"
    (with-temp-file file
      (insert (mindmapper-view-test--org-map "Root\n  Alpha\n  Beta\n")))
    (condition-case err
        (progn
          (mindmapper-view-add-child "Child")
          (ert-fail "Expected edit to be refused"))
      (user-error
       (should (string-match-p "revert" (error-message-string err)))))
    (mindmapper-view--goto-path '(root 0))
    (with-current-buffer source
      (revert-buffer t t t))
    (mindmapper-view--goto-path '(root 0))
    (mindmapper-view-add-child "Child")
    (should (equal '("Root" ("Alpha" ("Child")) ("Beta"))
                   (mindmapper-view-test--labels (mindmapper-parse-file file))))))

(ert-deftest mindmapper-view-edit-refuses-unsaved-source-buffer ()
  (mindmapper-view-test-with-view
      "Root\n  Alpha\n"
    (with-current-buffer source
      (goto-char (point-max))
      (insert "** Prompt change\\n"))
    (should-error (mindmapper-view-add-child "Child")
                  :type 'user-error)
    (should (equal '("Root" ("Alpha"))
                   (mindmapper-view-test--labels (mindmapper-parse-file file))))))

(provide 'mindmapper-view-test)
;;; mindmapper-view-test.el ends here
