;;; emacs-hmm-view-test.el --- Tests for the horizontal view -*- lexical-binding: t; -*-

;;; Commentary:

;; Run with:  make test

;;; Code:

(require 'ert)
(require 'desktop)
(require 'emacs-hmm)

(defun emacs-hmm-view-test--org-map (text)
  "Convert indented fixture TEXT to an Org mind map string."
  (let ((stack nil)
        (counter 0)
        (out (list "# -*- mode: emacs-hmm-org; -*-")))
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

(defun emacs-hmm-view-test--labels (node)
  "Return NODE labels as a nested list."
  (cons (emacs-hmm-node-label node)
        (mapcar #'emacs-hmm-view-test--labels
                (emacs-hmm-node-children node))))

(defmacro emacs-hmm-view-test-with-view (text &rest body)
  "Visit TEXT in a source buffer, open the horizontal view, and run BODY."
  (declare (indent 1))
  `(let* ((dir (make-temp-file "emacs-hmm-view-" t))
          (file (expand-file-name "map.org" dir))
          (source nil)
          (view nil))
     (write-region (emacs-hmm-view-test--org-map ,text) nil file nil 'silent)
     (unwind-protect
         (progn
           (setq source (find-file-noselect file)
                 view (emacs-hmm-view source))
           (with-current-buffer view
             (setq emacs-hmm-view--focus-canonical nil)
             (clrhash emacs-hmm--collapsed)
             (emacs-hmm-view--redraw emacs-hmm-view--active)
             ,@body))
       (when (buffer-live-p view)
         (kill-buffer view))
       (when (buffer-live-p source)
         (kill-buffer source))
       (delete-directory dir t))))

(ert-deftest emacs-hmm-view-default-depth-is-one ()
  (let* ((dir (make-temp-file "emacs-hmm-view-depth-" t))
         (file (expand-file-name "map.org" dir))
         (source nil)
         (view nil))
    (write-region (emacs-hmm-view-test--org-map
                   "Root\n  Alpha\n    A1\n  Beta\n")
                  nil file nil 'silent)
    (unwind-protect
        (progn
          (setq source (find-file-noselect file)
                view (emacs-hmm-view source))
          (with-current-buffer view
            (should (gethash '(root 0) emacs-hmm--collapsed))
            (should-not (string-match-p "A1" (buffer-string)))
            (should (string-match-p (regexp-quote "Alpha [+1]") (buffer-string)))))
      (when (buffer-live-p view) (kill-buffer view))
      (when (buffer-live-p source) (kill-buffer source))
      (delete-directory dir t))))

(ert-deftest emacs-hmm-view-bindings ()
  (should-not (eq (lookup-key emacs-hmm-org-mode-map (kbd "C-c C-h"))
                  #'emacs-hmm-view))
  (should-not (eq (lookup-key emacs-hmm-markdown-mode-map (kbd "C-c C-h"))
                  #'emacs-hmm-view))
  (dolist (binding '(("n" . emacs-hmm-view-next-node)
                     ("p" . emacs-hmm-view-previous-node)
                     ("C-n" . emacs-hmm-view-next-sibling-only)
                     ("C-p" . emacs-hmm-view-previous-sibling-only)
                     ("C-f" . emacs-hmm-view-next-sibling-only)
                     ("C-b" . emacs-hmm-view-previous-sibling-only)
                     ("M-n" . emacs-hmm-view-nav-forward)
                     ("M-p" . emacs-hmm-view-nav-back)
                     ("M-g i" . emacs-hmm-view-imenu)
                     ("M-g o" . ignore)
                     ("u" . emacs-hmm-view-parent)
                     ("R" . emacs-hmm-view-root)
                     ("S-TAB" . emacs-hmm-view-toggle-all)
                     ("C-c C-a" . emacs-hmm-view-expand-all)
                     ("E" . emacs-hmm-view-expand-subtree)
                     ("C-c C-f" . emacs-hmm-view-fold-all)
                     ("s" . emacs-hmm-view-narrow-to-subtree)
                     ("S" . emacs-hmm-view-widen)
                     ("C-c C-n" . emacs-hmm-view-narrow-to-subtree)
                     ("C-c C-w" . emacs-hmm-view-widen)
                     ("a" . emacs-hmm-view-add-sibling)
                     ("c" . emacs-hmm-view-add-child)
                     ("M-RET" . emacs-hmm-view-add-sibling)
                     ("b" . emacs-hmm-view-bookmark-node)
                     ("t" . emacs-hmm-view-tag-node)
                     ("/" . emacs-hmm-view-link-node)
                     ("L" . emacs-hmm-view-toggle-links)
                     ("RET" . emacs-hmm-view-ret)
                     ("q" . emacs-hmm-view-quit)
                     ("M-g b" . emacs-hmm-view-bookmark-jump)
                     ("e" . emacs-hmm-view-rename-node)
                     ("y" . emacs-hmm-view-copy-node)
                     ("C-y" . emacs-hmm-view-yank)
                     ("x" . emacs-hmm-view-delete-node)
                     ("m" . emacs-hmm-view-toggle-mark)
                     ("r" . emacs-hmm-view-move-marked-nodes)
                     ("V" . emacs-hmm-view-toggle-freeform)
                     ("v" . emacs-hmm-view-toggle-detail-view)
                     ("C-c V" . emacs-hmm-view-toggle-detail-current)
                     ("C" . emacs-hmm-view--center)))
    (should (eq (lookup-key emacs-hmm-view-mode-map (kbd (car binding)))
                (cdr binding)))))

(ert-deftest emacs-hmm-view-visiting-file-opens-view ()
  (let* ((dir (make-temp-file "emacs-hmm-view-visit-" t))
         (file (expand-file-name "map.org" dir))
         (view nil)
         (source nil))
    (write-region (emacs-hmm-view-test--org-map "Root\n  Alpha\n")
                  nil file nil 'silent)
    (unwind-protect
        (progn
          (setq view (find-file file))
          (should (buffer-live-p view))
          (should (eq (current-buffer) view))
          (should (derived-mode-p 'emacs-hmm-view-mode))
          (should (eq (window-buffer (selected-window)) view))
          (should (string-match-p "Alpha" (buffer-string)))
          (setq source (find-buffer-visiting file))
          (should (buffer-live-p source))
          (should (with-current-buffer source
                    (derived-mode-p 'emacs-hmm-org-mode))))
      (when (buffer-live-p view) (kill-buffer view))
      (when (buffer-live-p source) (kill-buffer source))
      (when-let* ((extra (find-buffer-visiting file)))
        (kill-buffer extra))
      (delete-directory dir t))))

(ert-deftest emacs-hmm-view-visiting-file-can-stay-in-source-mode ()
  (let* ((dir (make-temp-file "emacs-hmm-view-visit-source-" t))
         (file (expand-file-name "map.org" dir))
         (source nil)
         (emacs-hmm-open-view-on-visit nil))
    (write-region (emacs-hmm-view-test--org-map "Root\n  Alpha\n")
                  nil file nil 'silent)
    (unwind-protect
        (progn
          (setq source (find-file file))
          (should (eq (current-buffer) source))
          (should (derived-mode-p 'emacs-hmm-org-mode))
          (should-not (get-buffer
                       (format "*Emacs-HMM View: %s*" (buffer-name source)))))
      (when (buffer-live-p source) (kill-buffer source))
      (delete-directory dir t))))

(ert-deftest emacs-hmm-view-imenu-index-before-first-draw ()
  (with-temp-buffer
    (emacs-hmm-view-mode)
    (should (null (emacs-hmm-view--imenu-index)))))

(ert-deftest emacs-hmm-view-disables-which-function-mode ()
  (require 'which-func)
  (let ((which-function-mode t))
    (with-temp-buffer
      (emacs-hmm-view-mode)
      (should-not which-func-mode))))

(ert-deftest emacs-hmm-view-bookmarks ()
  (emacs-hmm-view-test-with-view
      "Root\n  Alpha\n  Beta\n"
    (emacs-hmm-view--goto-path '(root 0))
    (emacs-hmm-view-bookmark-node)
    (let ((table (emacs-hmm--read-bookmarks file)))
      (should (gethash '("Root" "Alpha") table)))
    (let* ((text (buffer-string))
           (pos (1+ (string-match "Alpha" text)))
           (face (get-text-property pos 'face)))
      (should (memq 'emacs-hmm-view-bookmark
                    (if (listp face) face (list face)))))
    (emacs-hmm-view--goto-path '(root 1))
    (emacs-hmm-view-bookmark-node)
    (cl-letf (((symbol-function 'completing-read)
               (lambda (&rest _) "Alpha ‹ Root")))
      (emacs-hmm-view-bookmark-jump))
    (should (equal '(root 0) emacs-hmm-view--active))
    (emacs-hmm-view-bookmark-node)
    (let ((table (emacs-hmm--read-bookmarks file)))
      (should-not (gethash '("Root" "Alpha") table)))))

(ert-deftest emacs-hmm-view-bookmark-highlights-only-label-lines ()
  (emacs-hmm-view-test-with-view
      "Root\n  This is a very long node label that wraps across several lines\n"
    (emacs-hmm-view--goto-path '(root 0))
    (emacs-hmm-view-bookmark-node)
    (dolist (range (gethash '(root 0) emacs-hmm-view--line-ranges))
      (let ((text (buffer-substring-no-properties
                   (car range) (cdr range)))
            (face (get-text-property (car range) 'face)))
        (should (memq 'emacs-hmm-view-bookmark
                      (if (listp face) face (list face))))
        (should-not (string-match-p "[─│├└╫┬\n]" text))))))

(ert-deftest emacs-hmm-view-node-creation ()
  (emacs-hmm-view-test-with-view
      "Root\n  Alpha\n    A1\n  Beta\n"
    (emacs-hmm-view--goto-path '(root 0))
    (emacs-hmm-view-add-child "Child")
    (should (equal '(root 0) emacs-hmm-view--active))
    (should (= 1 (how-many "Child")))
    (with-temp-buffer
      (progn (emacs-hmm-save-pending-buffers) (insert-file-contents file))
      (should (string-match-p "^\\*\\*\\* Child$" (buffer-string))))
    (emacs-hmm-view--goto-path '(root 0))
    (emacs-hmm-view-add-sibling "Sibling")
    (should (equal '(root 0) emacs-hmm-view--active))
    (should (= 1 (how-many "Sibling")))
    (with-temp-buffer
      (progn (emacs-hmm-save-pending-buffers) (insert-file-contents file))
      (should (string-match-p "^\\*\\* Sibling$" (buffer-string))))
    (should-error (progn (emacs-hmm-view--goto-path '(root))
                         (emacs-hmm-view-add-sibling "Top"))
                  :type 'user-error)))

(ert-deftest emacs-hmm-view-add-node-survives-save-refresh ()
  "A save hook refreshing the view must not duplicate the new node."
  (emacs-hmm-view-test-with-view
      "Root\n  Alpha\n"
    (let ((view (current-buffer)))
      (with-current-buffer source
        (add-hook 'after-save-hook
                  (lambda ()
                    (with-current-buffer view
                      (emacs-hmm-view-refresh)))
                  nil t)))
    (emacs-hmm-view--goto-path '(root 0))
    (emacs-hmm-view-add-child "Child")
    (should (= 1 (how-many "Child")))
    (should (= 1 (length (emacs-hmm-node-children
                          (emacs-hmm--node-at '(root 0))))))
    (should (equal '(root 0) emacs-hmm-view--active))))

(ert-deftest emacs-hmm-view-insert-updates-tree-without-reparse ()
  (emacs-hmm-view-test-with-view
      "Root\n  Alpha\n"
    (let ((parses 0)
          (orig-parse (symbol-function 'emacs-hmm-parse-string)))
      (cl-letf (((symbol-function 'emacs-hmm-parse-string)
                 (lambda (&rest args)
                   (setq parses (1+ parses))
                   (apply orig-parse args))))
        (emacs-hmm-view--goto-path '(root 0))
        (emacs-hmm-view-add-child "Child")
        (should (= 0 parses))
        (should (equal '(root 0) emacs-hmm-view--active))
        (should (equal '("Child")
                       (mapcar #'emacs-hmm-node-label
                               (emacs-hmm-node-children
                                (emacs-hmm--node-at '(root 0))))))
        (should (= 3 (emacs-hmm-node-size (emacs-hmm--node-at '(root)))))
        (emacs-hmm-view--goto-path '(root 0 0))
        (emacs-hmm-view-add-sibling "Sibling")
        (should (= 0 parses))
        (should (equal '(root 0 0) emacs-hmm-view--active))
        (should (equal '("Child" "Sibling")
                       (mapcar #'emacs-hmm-node-label
                               (emacs-hmm-node-children
                                (emacs-hmm--node-at '(root 0))))))
        (emacs-hmm-view--goto-path '(root 0))
        (let ((kill-ring (list "- One\n- Two\n")))
          (emacs-hmm-view-yank))
        (should (= 0 parses))
        (should (equal '(root 0) emacs-hmm-view--active))
        (should (equal '("Child" "Sibling" "One" "Two")
                       (mapcar #'emacs-hmm-node-label
                               (emacs-hmm-node-children
                                (emacs-hmm--node-at '(root 0))))))
        (should (= 6 (emacs-hmm-node-size
                      (emacs-hmm--node-at '(root)))))))
    (should (equal '("Root" ("Alpha" ("Child") ("Sibling") ("One") ("Two")))
                   (emacs-hmm-view-test--labels (progn (emacs-hmm-save-pending-buffers) (emacs-hmm-parse-file file)))))))

(ert-deftest emacs-hmm-view-deferred-save-updates-view-immediately ()
  (emacs-hmm-view-test-with-view
      "Root\n  Alpha\n"
    (let ((emacs-hmm-save-idle-delay 10))
      (emacs-hmm-view--goto-path '(root 0))
      (emacs-hmm-view-add-child "Child")
      (should (equal '("Child")
                     (mapcar #'emacs-hmm-node-label
                             (emacs-hmm-node-children
                              (emacs-hmm--node-at '(root 0))))))
      (should (emacs-hmm--pending-save-p source))
      (should (timerp emacs-hmm--save-timer))
      (should-not (with-temp-buffer
                    (insert-file-contents file)
                    (string-match-p "Child" (buffer-string))))
      (emacs-hmm-save-pending-buffers)
      (should-not (emacs-hmm--pending-save-p source))
      (should-not (with-current-buffer source (buffer-modified-p)))
      (should (null emacs-hmm--pending-save-buffers))
      (should-not (timerp emacs-hmm--save-timer))
      (should (with-temp-buffer
                (insert-file-contents file)
                (string-match-p "Child" (buffer-string)))))))

(ert-deftest emacs-hmm-view-point-stays-on-node ()
  (emacs-hmm-view-test-with-view
      "Root\n  Alpha\n  Beta\n"
    (emacs-hmm-view--goto-path '(root 0))
    (goto-char (point-max))
    (should-not (emacs-hmm-view--path-at-point))
    (run-hooks 'post-command-hook)
    (should (equal '(root 0) (emacs-hmm-view--path-at-point)))
    ;; Adding still works even when point was moved off a node manually.
    (goto-char (point-max))
    (emacs-hmm-view-add-child "Child")
    (should (= 1 (how-many "Child")))
    (should (equal '("Root" ("Alpha" ("Child")) ("Beta"))
                   (emacs-hmm-view-test--labels (progn (emacs-hmm-save-pending-buffers) (emacs-hmm-parse-file file)))))
    (emacs-hmm-view--goto-path '(root 1))
    (goto-char (point-max))
    (emacs-hmm-view-add-sibling "Sibling")
    (should (= 1 (how-many "Sibling")))
    (should (equal '("Root" ("Alpha" ("Child")) ("Beta") ("Sibling"))
                   (emacs-hmm-view-test--labels (progn (emacs-hmm-save-pending-buffers) (emacs-hmm-parse-file file)))))))

(ert-deftest emacs-hmm-view-delete-active-node ()
  (emacs-hmm-view-test-with-view
      "Root\n  Alpha\n    A1\n  Beta\n"
    (let ((emacs-hmm-delete-confirm nil))
      (emacs-hmm-view--goto-path '(root 0))
      (emacs-hmm-view-delete-node))
    (should (equal '("Root" ("Beta"))
                   (emacs-hmm-view-test--labels (progn (emacs-hmm-save-pending-buffers) (emacs-hmm-parse-file file)))))
    (should (equal '(root 0) emacs-hmm-view--active))))

(ert-deftest emacs-hmm-view-delete-last-sibling-focuses-previous ()
  (emacs-hmm-view-test-with-view
      "Root\n  Alpha\n  Beta\n  Gamma\n"
    (let ((emacs-hmm-delete-confirm nil))
      (emacs-hmm-view--goto-path '(root 2))
      (emacs-hmm-view-delete-node))
    (should (equal '(root 1) emacs-hmm-view--active))))

(ert-deftest emacs-hmm-view-move-active-node ()
  (emacs-hmm-view-test-with-view
      "Root\n  Alpha\n    A1\n  Beta\n"
    (let ((emacs-hmm-move-confirm nil))
      (emacs-hmm-view--goto-path '(root 0))
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (&rest _) "Root › Beta")))
        (emacs-hmm-view-move-marked-nodes)))
    (should (equal '("Root" ("Beta" ("Alpha" ("A1"))))
                   (emacs-hmm-view-test--labels (progn (emacs-hmm-save-pending-buffers) (emacs-hmm-parse-file file)))))
    (should-not emacs-hmm--marked)))

(ert-deftest emacs-hmm-view-code-block-is-one-node ()
  (emacs-hmm-view-test-with-view
      "Root\n  Code: bash\n    | echo hi\n    | echo bye\n  After\n"
    (should (= 3 (length emacs-hmm-view--nodes)))
    (should (string-match-p "Code: bash" (buffer-string)))
    (should (string-match-p "echo hi" (buffer-string)))
    (should (string-match-p "echo bye" (buffer-string)))
    (should-not (string-match-p "├───echo" (buffer-string)))
    (should (= 3 (length (gethash '(root 0) emacs-hmm-view--line-ranges))))))

(ert-deftest emacs-hmm-view-connectors-attach-on-first-line ()
  (emacs-hmm-view-test-with-view
      "Root\n  A very long label that wraps onto several lines in this view\n    Child\n"
    (dolist (node emacs-hmm-view--nodes)
      (should (= (emacs-hmm-view-node-y node)
                 (emacs-hmm-view--connector-row node))))
    (let* ((long-node (car (cl-remove-if-not
                            (lambda (node)
                              (equal (emacs-hmm-view-node-path node)
                                     '(root 0)))
                            emacs-hmm-view--nodes)))
           (long-node (or long-node
                          (user-error "Missing long node")))
           (lines (split-string (buffer-string) "\n"))
           (row (emacs-hmm-view-node-y long-node))
           (col (1- (emacs-hmm-view-node-x long-node))))
      (should (> (emacs-hmm-view-node-label-h long-node) 1))
      ;; The incoming horizontal connector is on the first label line.
      (should (eq (aref (nth row lines) col) ?─))
      (should-not (memq (aref (nth (1+ row) lines) col)
                        '(?─ ?╫ ?├ ?└ ?┬))))
    ;; A single-child chain aligns parent and child on the same first row.
    (dolist (node emacs-hmm-view--nodes)
      (when (= 1 (length (emacs-hmm-view-node-children node)))
        (should (= (emacs-hmm-view--connector-row node)
                   (emacs-hmm-view--connector-row
                    (car (emacs-hmm-view-node-children node)))))))
    (let* ((root (car (cl-remove-if-not
                       (lambda (node)
                         (equal (emacs-hmm-view-node-path node) '(root)))
                       emacs-hmm-view--nodes)))
           (lines (split-string (buffer-string) "\n")))
      (should (string-match-p "Root─+A very long label"
                              (nth (emacs-hmm-view-node-y root) lines))))))

(ert-deftest emacs-hmm-view-parent-aligns-with-child-connectors ()
  (emacs-hmm-view-test-with-view
      "Root\n  Alpha\n    A1\n  Beta\n"
    (let* ((root (car (cl-remove-if-not
                       (lambda (node)
                         (equal (emacs-hmm-view-node-path node) '(root)))
                       emacs-hmm-view--nodes)))
           (children (emacs-hmm-view-node-children root))
           (rows (mapcar #'emacs-hmm-view--connector-row children))
           (root-row (emacs-hmm-view--connector-row root)))
      (should (<= (apply #'min rows) root-row))
      (should (<= root-row (apply #'max rows))))))

(ert-deftest emacs-hmm-view-tagged-node-with-link-line-keeps-connectors ()
  (emacs-hmm-view-test-with-view
      "Root\n  python\n    profiling\n"
    (setq-local emacs-hmm--tags (make-hash-table :test 'equal))
    (puthash '("Root" "python") '("command") emacs-hmm--tags)
    (setq-local emacs-hmm--links (make-hash-table :test 'equal))
    (puthash '("Root" "python") '(("Root")) emacs-hmm--links)
    (puthash '("Root") '(("Root" "python")) emacs-hmm--links)
    (emacs-hmm-view--redraw '(root))
    (let* ((lines (split-string (buffer-string) "\n"))
           (label-line
            (cl-find-if (lambda (line)
                          (string-match-p "python #command" line))
                        lines)))
      (should label-line)
      (should (string-match-p "python #command─+profiling" label-line))
      (should (cl-find-if (lambda (line) (string-match-p "1 link" line))
                          lines)))))

(ert-deftest emacs-hmm-view-mark-focuses-next-sibling ()
  (emacs-hmm-view-test-with-view
      "Root\n  Alpha\n  Beta\n  Gamma\n"
    (emacs-hmm-view--goto-path '(root 0))
    (emacs-hmm-view-toggle-mark)
    (should (equal '(root 1) emacs-hmm-view--active))
    (emacs-hmm-view-toggle-mark)
    (should (equal '(root 2) emacs-hmm-view--active))
    (emacs-hmm-view-toggle-mark)
    (should (equal '(root 2) emacs-hmm-view--active))
    (emacs-hmm-view--goto-path '(root 0))
    (emacs-hmm-view-toggle-mark)
    (should (equal '(root 1) emacs-hmm-view--active))))

(ert-deftest emacs-hmm-view-auto-expand-closes-sibling-branches ()
  (emacs-hmm-view-test-with-view
      "Root\n  Alpha\n    A1\n    A2\n  Beta\n    B1\n    B2\n"
    (should (string-match-p "B1" (buffer-string)))
    (emacs-hmm-view--goto-path '(root 0))
    (should (string-match-p "A1" (buffer-string)))
    (should (string-match-p "A2" (buffer-string)))
    (should-not (string-match-p "B1" (buffer-string)))
    (should (gethash '(root 1) emacs-hmm--collapsed))))

(ert-deftest emacs-hmm-view-auto-expands-target-child ()
  (emacs-hmm-view-test-with-view
      "Root\n  Alpha\n    A1\n  Beta\n"
    (should emacs-hmm-view-auto-expand-child)
    (puthash '(root 0) t emacs-hmm--collapsed)
    (emacs-hmm-view--redraw '(root))
    (should-not (string-match-p "A1" (buffer-string)))
    (emacs-hmm-view--goto-path '(root 0))
    (should-not (gethash '(root 0) emacs-hmm--collapsed))
    (should (string-match-p "A1" (buffer-string)))
    (should (equal '(root 0) emacs-hmm-view--active))))

(ert-deftest emacs-hmm-view-auto-expand-can-be-disabled ()
  (emacs-hmm-view-test-with-view
      "Root\n  Alpha\n    A1\n  Beta\n"
    (let ((emacs-hmm-view-auto-expand-child nil))
      (puthash '(root 0) t emacs-hmm--collapsed)
      (emacs-hmm-view--redraw '(root))
      (emacs-hmm-view--goto-path '(root 0))
      (should (gethash '(root 0) emacs-hmm--collapsed))
      (should-not (string-match-p "A1" (buffer-string))))))

(ert-deftest emacs-hmm-view-shows-details-under-node ()
  (emacs-hmm-view-test-with-view
      "Root\n  Alpha\n  Beta\n"
    (emacs-hmm--set-detail file '("Root" "Alpha") "Alpha detail")
    (emacs-hmm--set-detail file '("Root" "Beta") "Beta detail")
    (emacs-hmm-view-refresh)
    (should emacs-hmm-view-detail-view)
    (should emacs-hmm-view-detail-current-only)
    ;; Only the current node shows a detail.
    (emacs-hmm-view--goto-path '(root 0))
    (should (string-match-p (regexp-quote "Alpha detail") (buffer-string)))
    (should-not (string-match-p (regexp-quote "Beta detail") (buffer-string)))
    (should-not (string-match-p
                 (regexp-quote "Alpha: Alpha detail")
                 (buffer-string)))
    (let ((pos (string-match "Alpha detail" (buffer-string))))
      (should (eq (get-text-property pos 'face) 'emacs-hmm-view-detail)))
    (emacs-hmm-view--goto-path '(root 1))
    (should-not (string-match-p (regexp-quote "Alpha detail") (buffer-string)))
    (should (string-match-p (regexp-quote "Beta detail") (buffer-string)))
    ;; v hides/shows details entirely.
    (emacs-hmm-view-toggle-detail-view)
    (should-not emacs-hmm-view-detail-view)
    (should-not (string-match-p
                 (regexp-quote "Beta detail")
                 (buffer-string)))
    (emacs-hmm-view-toggle-detail-view)
    (should (string-match-p
             (regexp-quote "Beta detail")
             (buffer-string)))
    ;; V switches between current-only and all nodes.
    (emacs-hmm-view-toggle-detail-current)
    (should-not emacs-hmm-view-detail-current-only)
    (should (string-match-p (regexp-quote "Alpha detail") (buffer-string)))
    (should (string-match-p (regexp-quote "Beta detail") (buffer-string)))
    (emacs-hmm-view-toggle-detail-current)
    (should emacs-hmm-view-detail-current-only)
    (should-not (string-match-p (regexp-quote "Alpha detail") (buffer-string)))
    (should (string-match-p (regexp-quote "Beta detail") (buffer-string)))))

(ert-deftest emacs-hmm-view-mark-and-freeform-view ()
  (emacs-hmm-view-test-with-view
      "Root\n  Alpha\n    A1\n  Beta\n  Gamma\n"
    (emacs-hmm-view--goto-path '(root 0))
    (emacs-hmm-view-toggle-mark)
    (emacs-hmm-view--goto-path '(root 1))
    (emacs-hmm-view-toggle-mark)
    (should (string-match-p (regexp-quote "* Alpha") (buffer-string)))
    (emacs-hmm-view-toggle-freeform)
    (should emacs-hmm-view--freeform)
    (should (string-match-p "Alpha" (buffer-string)))
    (should (string-match-p "Beta" (buffer-string)))
    (should-not (string-match-p "Gamma" (buffer-string)))
    (emacs-hmm-view-toggle-freeform)
    (should-not emacs-hmm-view--freeform)
    (should (string-match-p "Gamma" (buffer-string)))))

(ert-deftest emacs-hmm-view-rename-node ()
  (emacs-hmm-view-test-with-view
      "Root\n  Alpha\n    A1\n  Beta\n"
    (emacs-hmm-view--goto-path '(root 0))
    (emacs-hmm-view-rename-node "Renamed")
    (with-temp-buffer
      (progn (emacs-hmm-save-pending-buffers) (insert-file-contents file))
      (should (string-match-p "^\\*\\* Renamed$" (buffer-string)))
      (should-not (string-match-p "^\\*\\* Alpha$" (buffer-string))))
    (should (equal '(root 0) emacs-hmm-view--active))))

(ert-deftest emacs-hmm-view-delete-marked-nodes ()
  (emacs-hmm-view-test-with-view
      "Root\n  Alpha\n    A1\n  Beta\n  Gamma\n"
    (let ((emacs-hmm-delete-confirm nil))
      (emacs-hmm-view--goto-path '(root 0))
      (emacs-hmm-view-toggle-mark)
      (emacs-hmm-view--goto-path '(root 1))
      (emacs-hmm-view-toggle-mark)
      (emacs-hmm-view-delete-node))
    (should (equal '("Root" ("Gamma"))
                   (emacs-hmm-view-test--labels (progn (emacs-hmm-save-pending-buffers) (emacs-hmm-parse-file file)))))
    (should (equal '(root 0) emacs-hmm-view--active))
    (should-not emacs-hmm--marked)))

(ert-deftest emacs-hmm-view-move-marked-nodes ()
  (emacs-hmm-view-test-with-view
      "Root\n  Alpha\n    A1\n  Beta\n  Gamma\n"
    (let ((emacs-hmm-move-confirm nil))
      (emacs-hmm-view--goto-path '(root 0))
      (emacs-hmm-view-toggle-mark)
      (emacs-hmm-view--goto-path '(root 1))
      (emacs-hmm-view-toggle-mark)
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (&rest _) "Root › Gamma")))
        (emacs-hmm-view-move-marked-nodes)))
    (should (equal '("Root" ("Gamma" ("Alpha" ("A1")) ("Beta")))
                   (emacs-hmm-view-test--labels (progn (emacs-hmm-save-pending-buffers) (emacs-hmm-parse-file file)))))
    (should-not emacs-hmm--marked)))

(ert-deftest emacs-hmm-view-move-active-node-in-overflow-view ()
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
      (emacs-hmm-view-test-with-view
          (mapconcat #'identity parts "\n")
        (emacs-hmm-view--goto-path path)
        (let ((emacs-hmm-move-confirm nil))
          (cl-letf (((symbol-function 'completing-read)
                     (lambda (&rest _) dest-crumb)))
            (emacs-hmm-view-move-marked-nodes)))
        (should (equal '(root 1) emacs-hmm-view--active))
        (let ((tree (progn (emacs-hmm-save-pending-buffers) (emacs-hmm-parse-file file))))
          (should (equal 2 (length (emacs-hmm-node-children tree))))
          (let ((dest (cadr (emacs-hmm-node-children tree))))
            (should (equal sibling-label (emacs-hmm-node-label dest)))
            (should (equal "Long label number 7"
                           (emacs-hmm-node-label
                            (car (emacs-hmm-node-children dest)))))))))))

(ert-deftest emacs-hmm-view-hides-emoji ()
  (should (equal "Welcome!" (emacs-hmm-view--strip-emoji "👾 Welcome!")))
  (should (equal "Done" (emacs-hmm-view--strip-emoji "Done 🚀")))
  (should (equal "A B" (emacs-hmm-view--strip-emoji "A 👾 B")))
  (should (equal "AB" (emacs-hmm-view--strip-emoji "A👾B")))
  (emacs-hmm-view-test-with-view
      "Root\n  👾 Welcome!\n    🚀 Launch\n"
    (should-not (string-match-p "👾\\|🚀" (buffer-string)))
    (should (string-match-p "Welcome!" (buffer-string)))
    (should (string-match-p "Launch" (buffer-string)))
    (emacs-hmm-view--goto-path '(root 0))
    (should-not (string-match-p "👾" header-line-format))
    (setq-local emacs-hmm--details (make-hash-table :test 'equal))
    (puthash '("Root" "👾 Welcome!") "🎉 Party detail" emacs-hmm--details)
    (setq-local emacs-hmm-view-detail-view t)
    (emacs-hmm-view--redraw '(root 0))
    (should-not (string-match-p "🎉" (buffer-string)))
    (should (string-match-p "Party detail" (buffer-string)))
    (should-not (string-match-p "   Party detail\|\n  Party detail" (buffer-string)))))

(ert-deftest emacs-hmm-view-renders-horizontal-tree ()
  (emacs-hmm-view-test-with-view
      "Root\n  Alpha: first branch\n    A1\n  Beta\n"
    (should (derived-mode-p 'emacs-hmm-view-mode))
    (should (equal '(root) emacs-hmm-view--active))
    (should (string-match-p "Root" (buffer-string)))
    (should (string-match-p "Alpha: first branch" (buffer-string)))
    (should (string-match-p "[├┌]" (buffer-string)))
    (should (string-match-p "└" (buffer-string)))
    (should (eq (overlay-get emacs-hmm-view--overlay 'face)
                'emacs-hmm-view-active))
    (let ((range (gethash '(root 0) emacs-hmm-view--ranges)))
      (should range)
      (let ((face (get-text-property (car range) 'face)))
        (should (memq 'emacs-hmm-view-node
                      (if (listp face) face (list face)))))
      (should (equal (get-text-property (car range) 'emacs-hmm-view-path)
                     '(root 0))))))

(ert-deftest emacs-hmm-view-active-highlights-only-label-text ()
  (should (eq (face-attribute 'emacs-hmm-view-active :inherit nil t)
              'hl-line))
  (emacs-hmm-view-test-with-view
      "Root\n  This is a very long node label that should wrap across several lines\n    Child\n"
    (emacs-hmm-view--goto-path '(root 0))
    (should (= (length (gethash '(root 0) emacs-hmm-view--line-ranges))
               (length emacs-hmm-view--overlays)))
    (dolist (overlay emacs-hmm-view--overlays)
      (let ((text (buffer-substring-no-properties
                   (overlay-start overlay) (overlay-end overlay))))
        (should-not (string-match-p "[─│├└╫┬]" text))))))

(ert-deftest emacs-hmm-view-key-prefix-is-fontified ()
  (emacs-hmm-view-test-with-view
      "Root\n  Key: value\n"
    (let* ((text (buffer-string))
           (key (1+ (string-match "Key" text)))
           (value (1+ (string-match "value" text)))
           (key-face (get-text-property key 'face))
           (value-face (get-text-property value 'face)))
      (should (memq 'emacs-hmm-view-key
                    (if (listp key-face) key-face (list key-face))))
      (should-not (memq 'emacs-hmm-view-key
                        (if (listp value-face) value-face (list value-face)))))))

(ert-deftest emacs-hmm-view-key-prefix-accepts-more-separators ()
  (dolist (label '("Key: value"
                   "Key - value"))
    (emacs-hmm-view-test-with-view
        (concat "Root\n  " label "\n")
      (let* ((text (buffer-string))
             (key (1+ (string-match "Key" text)))
             (value-pos (string-match "value" text))
             (key-face (get-text-property key 'face)))
        (should (memq 'emacs-hmm-view-key
                      (if (listp key-face) key-face (list key-face))))
        (when value-pos
          (let ((value-face (get-text-property (1+ value-pos) 'face)))
            (should-not (memq 'emacs-hmm-view-key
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
    (should-not (emacs-hmm-view--key-prefix-end label)))
  ;; Wrapped label lines must not be key-colored when the full label has
  ;; brackets/parentheses or no strict key separator.
  (emacs-hmm-view-test-with-view
      (concat "Root\n  Dispatch syntax constructs objects: #s(...) records/hash tables, "
              "#(...) vectors, #&... bool vectors, #:foo uninterned symbols\n")
    (let ((found nil))
      (dotimes (i (point-max))
        (let ((face (get-text-property (1+ i) 'face)))
          (when (memq 'emacs-hmm-view-key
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
    (should-not (emacs-hmm-view--key-prefix-end label)))
  ;; Hyphenated words are not key/value pairs.
  (emacs-hmm-view-test-with-view
      "Root\n  Union-based (in-band)\n"
    (let* ((text (buffer-string))
           (pos (1+ (string-match "Union" text)))
           (face (get-text-property pos 'face)))
      (should-not (memq 'emacs-hmm-view-key
                        (if (listp face) face (list face)))))))

(ert-deftest emacs-hmm-view-navigation ()
  (emacs-hmm-view-test-with-view
      "Root\n  Alpha\n    A1\n  Beta\n"
    (emacs-hmm-view-child)
    (should (equal '(root 0) emacs-hmm-view--active))
    (emacs-hmm-view-next-sibling)
    (should (equal '(root 1) emacs-hmm-view--active))
    (emacs-hmm-view-previous-sibling)
    (should (equal '(root 0) emacs-hmm-view--active))
    (emacs-hmm-view-child)
    (should (equal '(root 0 0) emacs-hmm-view--active))
    (emacs-hmm-view-parent)
    (should (equal '(root 0) emacs-hmm-view--active))
    (emacs-hmm-view-root)
    (should (equal '(root) emacs-hmm-view--active))
    (emacs-hmm-view-next-node)
    (should (equal '(root 0) emacs-hmm-view--active))
    (emacs-hmm-view-next-node)
    (should (equal '(root 0 0) emacs-hmm-view--active))
    (emacs-hmm-view-previous-node)
    (should (equal '(root 0) emacs-hmm-view--active))
    (emacs-hmm-view-next-sibling-only)
    (should (equal '(root 1) emacs-hmm-view--active))
    (emacs-hmm-view-previous-sibling-only)
    (should (equal '(root 0) emacs-hmm-view--active))))

(ert-deftest emacs-hmm-view-goto-root-key ()
  (emacs-hmm-view-test-with-view
      "Root\n  Alpha\n    A1\n"
    (emacs-hmm-view--goto-path '(root 0 0))
    (let ((binding (lookup-key emacs-hmm-view-mode-map (kbd "R"))))
      (should (eq binding #'emacs-hmm-view-root))
      (call-interactively binding))
    (should (equal emacs-hmm-view--active '(root)))))

(ert-deftest emacs-hmm-view-folded-count-is-customizable ()
  (emacs-hmm-view-test-with-view
      "Root\n  Alpha\n    A1\n    A2\n"
    (let ((emacs-hmm-view-folded-count-scope 'children)
          (emacs-hmm-view-folded-count-format "[%d children]"))
      (emacs-hmm-view-fold-all)
      (should (string-match-p (regexp-quote "Alpha [2 children]")
                              (buffer-string))))
    (let ((emacs-hmm-view-folded-count nil))
      (emacs-hmm-view-fold-all)
      (should (string-match-p (regexp-quote "Alpha [+]")
                              (buffer-string))))))

(ert-deftest emacs-hmm-view-folding ()
  (emacs-hmm-view-test-with-view
      "Root\n  Alpha\n    A1\n  Beta\n"
    (emacs-hmm-view--goto-path '(root 0))
    (emacs-hmm-view-toggle-node)
    (should (gethash '(root 0) emacs-hmm--collapsed))
    (should (string-match-p (regexp-quote "Alpha [+1]") (buffer-string)))
    (should-not (string-match-p "A1" (buffer-string)))
    (emacs-hmm-view-toggle-node)
    (should-not (gethash '(root 0) emacs-hmm--collapsed))
    (should (string-match-p "A1" (buffer-string)))))

(ert-deftest emacs-hmm-view-fold-all-and-toggle-all ()
  (emacs-hmm-view-test-with-view
      "Root\n  Alpha\n    A1\n  Beta\n    B1\n"
    (should-not (gethash '(root 0) emacs-hmm--collapsed))
    (emacs-hmm-view-fold-all)
    (should (gethash '(root 0) emacs-hmm--collapsed))
    (should (gethash '(root 1) emacs-hmm--collapsed))
    (should-not (string-match-p "A1" (buffer-string)))
    (should (string-match-p (regexp-quote "Alpha [+1]") (buffer-string)))
    (emacs-hmm-view-expand-all)
    (should-not (gethash '(root 0) emacs-hmm--collapsed))
    (should (string-match-p "A1" (buffer-string)))
    (emacs-hmm-view-toggle-all)
    (should (gethash '(root 0) emacs-hmm--collapsed))
    (emacs-hmm-view-toggle-all)
    (should-not (gethash '(root 0) emacs-hmm--collapsed))))

(ert-deftest emacs-hmm-view-expand-subtree ()
  (emacs-hmm-view-test-with-view
      "Root\n  Alpha\n    A1\n      A1a\n    A2\n  Beta\n    B1\n"
    (let ((emacs-hmm-view-auto-expand-child nil))
      (emacs-hmm-view-fold-all)
      (should (gethash '(root 0) emacs-hmm--collapsed))
      (should (gethash '(root 0 0) emacs-hmm--collapsed))
      (should (gethash '(root 1) emacs-hmm--collapsed))
      (emacs-hmm-view--goto-path '(root 0))
      (emacs-hmm-view-expand-subtree)
      (should-not (gethash '(root 0) emacs-hmm--collapsed))
      (should-not (gethash '(root 0 0) emacs-hmm--collapsed))
      (should (gethash '(root 1) emacs-hmm--collapsed))
      (should (string-match-p "A1a" (buffer-string)))
      (should (string-match-p "A2" (buffer-string)))
      (should-not (string-match-p "B1" (buffer-string)))
      (should (equal emacs-hmm-view--active '(root 0))))))

(ert-deftest emacs-hmm-view-narrows-to-subtree ()
  (emacs-hmm-view-test-with-view
      "Root\n  Alpha\n    A1\n      A1a\n    A2\n  Beta\n    B1\n"
    (emacs-hmm-view--goto-path '(root 0))
    (emacs-hmm-view-narrow-to-subtree)
    (should (equal emacs-hmm-view--narrow-path '(root 0)))
    (should (equal emacs-hmm-view--active '(root 0)))
    (should (string-match-p "Alpha" (buffer-string)))
    (should (string-match-p "A1" (buffer-string)))
    (should (string-match-p "A2" (buffer-string)))
    (should-not (string-match-p "Root" (buffer-string)))
    (should-not (string-match-p "Beta" (buffer-string)))
    (should-not (string-match-p "B1" (buffer-string)))
    (emacs-hmm-view-expand-subtree)
    (should (string-match-p "A1a" (buffer-string)))
    ;; The narrowed root acts as the view root.
    (emacs-hmm-view--goto-path '(root 0 0))
    (emacs-hmm-view-root)
    (should (equal emacs-hmm-view--active '(root 0)))
    (emacs-hmm-view-parent)
    (should (equal emacs-hmm-view--active '(root 0)))
    (should-error (emacs-hmm-view--goto-path '(root 1)) :type 'user-error)
    (should-error (emacs-hmm-view--goto-path '(root 1)) :type 'user-error)
    ;; Widening restores the full map and keeps the active node.
    (emacs-hmm-view--goto-path '(root 0 0))
    (emacs-hmm-view-widen)
    (should-not emacs-hmm-view--narrow-path)
    (should (equal emacs-hmm-view--active '(root 0 0)))
    (should (string-match-p "Beta" (buffer-string)))
    (should (string-match-p "Root" (buffer-string)))))

(ert-deftest emacs-hmm-view-narrow-restricts-jumps ()
  (emacs-hmm-view-test-with-view
      "Root\n  Alpha\n    A1\n  Beta\n    B1\n"
    (emacs-hmm-view--goto-path '(root 0))
    (emacs-hmm-view-narrow-to-subtree)
    (let (candidates)
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (_prompt collection &rest _)
                   (setq candidates (all-completions "" collection))
                   "A1 ‹ Alpha ‹ Root")))
        (emacs-hmm-view-imenu))
      (should (member "A1 ‹ Alpha ‹ Root" candidates))
      (should-not (member "Beta ‹ Root" candidates))
      (should-not (member "B1 ‹ Beta ‹ Root" candidates)))
    (should (equal '(root 0 0) emacs-hmm-view--active))
    (should (equal emacs-hmm-view--narrow-path '(root 0)))
    (emacs-hmm-view-bookmark-node)
    (emacs-hmm-view--goto-path '(root 0))
    (emacs-hmm-view-bookmark-node)
    (emacs-hmm-view--goto-path '(root 0 0))
    (let ((target "A1 ‹ Alpha ‹ Root"))
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (&rest _) target)))
        (emacs-hmm-view-bookmark-jump)))
    (should (equal '(root 0 0) emacs-hmm-view--active))))

(ert-deftest emacs-hmm-view-refreshes-from-source-save ()
  (emacs-hmm-view-test-with-view
      "Root\n  Alpha\n"
    (with-current-buffer source
      (goto-char (point-max))
      (insert "** Beta\n:PROPERTIES:\n:ID: beta\n:END:\n")
      (save-buffer))
    (should (string-match-p "Beta" (buffer-string)))
    (should (gethash '(root 1) emacs-hmm-view--ranges))))

(ert-deftest emacs-hmm-view-imenu-and-history ()
  (emacs-hmm-view-test-with-view
      "Root\n  Alpha\n    A1\n  Beta\n"
    (should (assoc "Root" (emacs-hmm-view--imenu-index)))
    (let ((target "A1 ‹ Alpha ‹ Root"))
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (&rest _) target)))
        (emacs-hmm-view-imenu)))
    (should (equal '(root 0 0) emacs-hmm-view--active))
    (should (> emacs-hmm--nav-index 0))
    (emacs-hmm-view-nav-back)
    (should (equal '(root) emacs-hmm-view--active))
    (emacs-hmm-view-nav-forward)
    (should (equal '(root 0 0) emacs-hmm-view--active))))

(ert-deftest emacs-hmm-view-jump-cache-invalidates-on-add ()
  (emacs-hmm-view-test-with-view
      "Root\n  Alpha\n  Beta\n"
    (emacs-hmm--jump-index)
    (should emacs-hmm--jump-cache)
    (emacs-hmm-view--goto-path '(root 0))
    (emacs-hmm-view-add-child "CacheChild")
    (should-not emacs-hmm--jump-cache)
    (should (assoc "CacheChild ‹ Alpha ‹ Root" (emacs-hmm--jump-index)))))

(ert-deftest emacs-hmm-view-jump-cache-invalidates-on-tag ()
  (emacs-hmm-view-test-with-view
      "Root\n  Alpha\n"
    (emacs-hmm--jump-index)
    (emacs-hmm-view--goto-path '(root 0))
    (emacs-hmm-tag-node "cachetag")
    (should-not emacs-hmm--jump-cache)
    (emacs-hmm--jump-index)
    (should (member "cachetag" emacs-hmm--jump-cache-all-tags))))

(ert-deftest emacs-hmm-view-source-jump ()
  (emacs-hmm-view-test-with-view
      "Root\n  Alpha\n    A1\n"
    (emacs-hmm-view--goto-path '(root 0 0))
    (emacs-hmm-view-source)
    (should (eq (current-buffer) source))
    (should (string-match-p "A1" (thing-at-point 'line t)))))

(ert-deftest emacs-hmm-view-incremental-focus-matches-full-focus ()
  "Incremental auto-expand must reproduce a full `emacs-hmm--focus-path'."
  (emacs-hmm-view-test-with-view
      "Root\n  A\n    A1\n    A2\n  B\n    B1\n  C\n"
    (cl-labels ((keys ()
                  (sort (let (ks)
                          (maphash (lambda (k _) (push (copy-sequence k) ks))
                                   emacs-hmm--collapsed)
                          ks)
                        (lambda (a b)
                          (string< (format "%S" a) (format "%S" b))))))
      ;; First jump does a full focus, the second one is incremental.
      (emacs-hmm-view--goto-path '(root 0))
      (emacs-hmm-view--goto-path '(root 1 0))
      (let ((incremental (keys))
            (text (buffer-string)))
        (emacs-hmm--focus-path '(root 1 0))
        (emacs-hmm-view--redraw '(root 1 0))
        (should (equal incremental (keys)))
        (should (equal text (buffer-string)))))))

(ert-deftest emacs-hmm-view-tagging-displays-and-removes-tag ()
  (emacs-hmm-view-test-with-view
      "Root\n  Alpha\n  Beta\n"
    (emacs-hmm-view--goto-path '(root 0))
    (emacs-hmm-tag-node "security")
    (should (string-match-p "#security" (buffer-string)))
    (goto-char (point-min))
    (search-forward "#security")
    (let ((face (get-text-property (1- (point)) 'face)))
      (should (memq 'emacs-hmm-tag
                    (if (listp face) face (list face)))))
    (should (eq (face-attribute 'emacs-hmm-tag :inherit nil t)
                'font-lock-constant-face))
    (should (equal '("security")
                   (gethash '("Root" "Alpha") (emacs-hmm--read-tags file))))
    (let ((current-prefix-arg '(4)))
      (cl-letf (((symbol-function 'completing-read-multiple)
                 (lambda (&rest _) '("security"))))
        (call-interactively #'emacs-hmm-tag-node)))
    (should-not (string-match-p "#security" (buffer-string)))
    (should-not (gethash '("Root" "Alpha") (emacs-hmm--read-tags file)))))

(ert-deftest emacs-hmm-view-imenu-supports-tag-filter ()
  (emacs-hmm-view-test-with-view
      "Root\n  Alpha\n  Beta\n"
    (unless emacs-hmm--tags
      (setq-local emacs-hmm--tags (make-hash-table :test 'equal)))
    (puthash '("Root" "Alpha") '("foo") emacs-hmm--tags)
    (puthash '("Root" "Beta") '("foo" "bar") emacs-hmm--tags)
    (let ((calls 0))
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (_prompt _collection &rest _)
                   (setq calls (1+ calls))
                   (cond
                    ((= calls 1) "t:foo,")
                    ((= calls 2) "t:foo,")
                    (t "Alpha ‹ Root")))))
        (emacs-hmm-view-imenu))
      (should (= 3 calls))
      (should (equal '(root 0) emacs-hmm-view--active))
      (should (string-match-p "Alpha" (buffer-string))))))

(ert-deftest emacs-hmm-view-tag-command-stays-in-view ()
  (emacs-hmm-view-test-with-view
      "Root\n  Alpha\n  Beta\n"
    (emacs-hmm-view--goto-path '(root 0))
    (let ((buffer (current-buffer))
          (view-redraws 0))
      (cl-letf (((symbol-function 'emacs-hmm-view--redraw)
                 (lambda (&rest _) (setq view-redraws (1+ view-redraws))))
                ((symbol-function 'completing-read)
                 (lambda (&rest _) "security")))
        (execute-kbd-macro (kbd "t")))
      (should (eq buffer (current-buffer)))
      (should (eq major-mode 'emacs-hmm-view-mode))
      (should (>= view-redraws 1)))))

(ert-deftest emacs-hmm-view-d-edits-detail-under-node ()
  (emacs-hmm-view-test-with-view
      "Root\n  Alpha\n  Beta\n"
    (emacs-hmm-view--goto-path '(root 0))
    (cl-letf (((symbol-function 'read-string)
               (lambda (&rest _) "Commentary text.")))
      (execute-kbd-macro (kbd "d")))
    (should (equal "Commentary text."
                   (gethash '("Root" "Alpha") (emacs-hmm--read-details file))))
    (should (string-match-p "Alpha" (buffer-string)))
    (should (string-match-p "Commentary text." (buffer-string)))
    (should-not (string-match-p "Alpha: Commentary" (buffer-string)))
    (with-temp-buffer
      (progn (emacs-hmm-save-pending-buffers) (insert-file-contents file))
      (should (string-match-p "Commentary" (buffer-string))))
    (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "")))
      (execute-kbd-macro (kbd "d")))
    (should-not (string-match-p "Commentary" (buffer-string)))))

(ert-deftest emacs-hmm-view-link-stores-and-displays-count ()
  (emacs-hmm-view-test-with-view
      "Root\n  Alpha\n  Beta\n"
    (emacs-hmm-view--goto-path '(root 0))
    (emacs-hmm--jump-index)
    (let (prompt)
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (p &rest _) (setq prompt p) "Beta ‹ Root")))
        (emacs-hmm-view-link-node nil))
      (should (string-prefix-p "Link to node" prompt))
      (should-not (string-match-p "Done" prompt)))
    (let (prompt)
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (p &rest _) (setq prompt p) "")))
        (emacs-hmm-view-link-node '(4)))
      (should (string-match-p "RET finishes" prompt)))
    (should (equal '(("Root" "Beta"))
                   (gethash '("Root" "Alpha") (emacs-hmm--read-links file))))
    (should (equal '(("Root" "Alpha"))
                   (gethash '("Root" "Beta") (emacs-hmm--read-links file))))
    (should (string-match-p "1 link" (buffer-string)))
    (let ((pos (1+ (string-match "1 link" (buffer-string)))))
      (should (eq (get-text-property pos 'face) 'emacs-hmm-view-node)))
    ;; The link count is metadata, not part of the source label.
    (with-temp-buffer
      (progn (emacs-hmm-save-pending-buffers) (insert-file-contents file))
      (should-not (string-match-p "1 link" (buffer-string))))))

(ert-deftest emacs-hmm-view-link-view-navigates-then-ret-selects ()
  (emacs-hmm-view-test-with-view
      "Root\n  Alpha\n  Beta\n  Gamma\n"
    (emacs-hmm-view--goto-path '(root 0))
    (emacs-hmm--jump-index)
    (let ((answers '("Beta ‹ Root" "Gamma ‹ Root" "")))
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (&rest _) (pop answers))))
        (emacs-hmm-view-link-node '(4))))
    (emacs-hmm-view-toggle-links)
    (should emacs-hmm-view--link-view)
    (should (string-match-p "Alpha" (buffer-string)))
    (should (string-match-p "Beta" (buffer-string)))
    (should (string-match-p "Gamma" (buffer-string)))
    (should-not (string-match-p "Root" (buffer-string)))
    ;; Moving inside the graph does not leave it.
    (emacs-hmm-view-next-node)
    (should emacs-hmm-view--link-view)
    (should (equal '(root 1) emacs-hmm-view--active))
    (should-not (string-match-p "Root" (buffer-string)))
    ;; RET selects the node and returns to the full graph focused on it.
    (execute-kbd-macro (kbd "RET"))
    (should-not emacs-hmm-view--link-view)
    (should (equal '(root 1) emacs-hmm-view--active))
    (should (string-match-p "Root" (buffer-string)))
    ;; Beta has a single link (Alpha): L jumps straight there.
    (emacs-hmm-view-toggle-links)
    (should-not emacs-hmm-view--link-view)
    (should (equal '(root 0) emacs-hmm-view--active))))

(ert-deftest emacs-hmm-view-multi-link-stops-on-empty-input ()
  (emacs-hmm-view-test-with-view
      "Root\n  Alpha\n  Beta\n  Gamma\n"
    (emacs-hmm-view--goto-path '(root))
    (emacs-hmm--jump-index)
    (let ((answers '("Alpha ‹ Root" "Beta ‹ Root" "")))
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (&rest _) (pop answers))))
        (emacs-hmm-view-link-node '(4))))
    (let ((links (gethash '("Root") (emacs-hmm--read-links file))))
      (should (= 2 (length links)))
      (should (member '("Root" "Alpha") links))
      (should (member '("Root" "Beta") links)))
    (should-not (gethash '("Root" "Gamma") (emacs-hmm--read-links file)))))

(ert-deftest emacs-hmm-view-delete-and-rename-update-links ()
  (emacs-hmm-view-test-with-view
      "Root\n  Alpha\n  Beta\n"
    (emacs-hmm-view--goto-path '(root 0))
    (emacs-hmm--jump-index)
    (cl-letf (((symbol-function 'completing-read)
               (lambda (&rest _) "Beta ‹ Root")))
      (emacs-hmm-view-link-node nil))
    (emacs-hmm-view-rename-node "Renamed")
    (let ((table (emacs-hmm--read-links file)))
      (should (gethash '("Root" "Renamed") table))
      (should (gethash '("Root" "Beta") table))
      (should-not (gethash '("Root" "Alpha") table)))
    (let ((emacs-hmm-delete-confirm nil))
      (emacs-hmm-view--goto-path '(root 0))
      (emacs-hmm-view-delete-node))
    (let ((table (emacs-hmm--read-links file)))
      (should-not (gethash '("Root" "Renamed") table))
      (should-not (gethash '("Root" "Beta") table)))))

(ert-deftest emacs-hmm-view-q-leaves-link-graph ()
  (emacs-hmm-view-test-with-view
      "Root\n  Alpha\n  Beta\n"
    (emacs-hmm-view--goto-path '(root))
    (emacs-hmm--jump-index)
    (let ((answers '("Alpha ‹ Root" "Beta ‹ Root" "")))
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (&rest _) (pop answers))))
        (emacs-hmm-view-link-node '(4))))
    (emacs-hmm-view-toggle-links)
    (should emacs-hmm-view--link-view)
    (execute-kbd-macro (kbd "q"))
    (should-not emacs-hmm-view--link-view)
    (should (string-match-p "Root" (buffer-string)))))

(ert-deftest emacs-hmm-view-centers-active-in-link-view ()
  (emacs-hmm-view-test-with-view
      "Root\n  Alpha\n  Beta\n  Gamma\n"
    (should emacs-hmm-view-center-selected)
    (emacs-hmm-view--goto-path '(root 0))
    (emacs-hmm--jump-index)
    (let ((answers '("Beta ‹ Root" "Gamma ‹ Root" "")))
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (&rest _) (pop answers))))
        (emacs-hmm-view-link-node '(4))))
    (emacs-hmm-view-toggle-links)
    (let ((centers 0))
      (cl-letf (((symbol-function 'emacs-hmm-view--center)
                 (lambda () (setq centers (1+ centers)))))
        (emacs-hmm-view--goto-path '(root 1))
        (should (>= centers 1))
        (let ((emacs-hmm-view-center-selected nil)
              (centers 0))
          (emacs-hmm-view--goto-path '(root 1))
          (should (= centers 0)))))))

(ert-deftest emacs-hmm-view-center-view-pads-the-whole-display ()
  (emacs-hmm-view-test-with-view
      "Root\n  Alpha\n  Beta\n"
    (should emacs-hmm-view-center-view)
    (should emacs-hmm-view--view-window-size)
    (let ((centered (buffer-string)))
      ;; Blank rows above the graph and full-width margins around it.
      (should (string-match-p "\\` +\\'" (car (split-string centered "\n"))))
      (should (> (length (car (split-string centered "\n"))) 40)))
    (let ((emacs-hmm-view-center-view nil))
      (emacs-hmm-view--redraw '(root))
      (should-not (string-match-p "\\` +\\'" (car (split-string (buffer-string) "\n"))))
      (should (< (length (car (split-string (buffer-string) "\n"))) 40)))))

(ert-deftest emacs-hmm-view-overflow-breadcrumb-parent ()
  (let* ((parts (list "Root"))
         (path '(root)))
    (dotimes (i 14)
      (setq parts (append parts (list (concat (make-string (* 2 (1+ i)) ?\s)
                                             (format "Long label number %d" i)))))
      (setq path (append path (list 0))))
    (emacs-hmm-view-test-with-view
        (mapconcat #'identity parts "\n")
      (should emacs-hmm-view-breadcrumb-parent)
      (emacs-hmm-view--goto-path path)
      (should (equal path emacs-hmm-view--active))
      (should (= 2 (length emacs-hmm-view--nodes)))
      (let ((pseudo (car emacs-hmm-view--nodes)))
        (should-not (emacs-hmm-view-node-path pseudo))
        (should (equal "Root" (string-trim (car (emacs-hmm-view-node-lines pseudo)))))
        (let ((pos (string-match "│" (buffer-string))))
          (should pos)
          (should (eq (get-text-property (1+ pos) 'face)
                      'emacs-hmm-view-connector))))
      (should-not (car emacs-hmm-view--view-overflow))
      (let ((window (get-buffer-window (current-buffer) t)))
        (should window)
        (should (= 0 (window-hscroll window)))))))

(ert-deftest emacs-hmm-view-overflow-scrolls-when-breadcrumb-disabled ()
  (let* ((parts (list "Root"))
         (path '(root)))
    (dotimes (i 14)
      (setq parts (append parts (list (concat (make-string (* 2 (1+ i)) ?\s)
                                             (format "Long label number %d" i)))))
      (setq path (append path (list 0))))
    (let ((emacs-hmm-view-breadcrumb-parent nil))
      (emacs-hmm-view-test-with-view
          (mapconcat #'identity parts "\n")
        (should (car emacs-hmm-view--view-overflow))
        (emacs-hmm-view--goto-path path)
        (let ((window (get-buffer-window (current-buffer) t)))
          (should window)
          (should (> (window-hscroll window) 0)))))))

(ert-deftest emacs-hmm-view-overflow-breadcrumb-keeps-siblings ()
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
      (emacs-hmm-view-test-with-view
          (mapconcat #'identity parts "\n")
        (emacs-hmm-view--goto-path path)
        (should (equal path emacs-hmm-view--active))
        (should (string-match-p "│" (buffer-string)))
        (should (string-match-p "Parent sibling" (buffer-string)))
        (should (member sibling-path
                        (mapcar #'emacs-hmm-view-node-path
                                emacs-hmm-view--nodes)))
        (should (= 2 (length (cl-remove-if-not
                              #'emacs-hmm-view-node-path
                              emacs-hmm-view--nodes))))))))

(ert-deftest emacs-hmm-view-breadcrumb-many-earlier-siblings-stay-nonnegative ()
  (let* ((label "A very long label that forces horizontal overflow indeed")
         (parts (list "Root"
                      (concat "  " label)
                      (concat "    " label)))
         (active-path '(root 0 0 10)))
    (dotimes (_ 10)
      (setq parts (append parts (list (concat "      " label)))))
    (setq parts (append parts (list (concat "      " label " ACTIVE"))))
    (emacs-hmm-view-test-with-view
        (mapconcat #'identity parts "\n")
      (emacs-hmm-view--goto-path active-path)
      (should (equal active-path emacs-hmm-view--active))
      (should (cl-every (lambda (node)
                          (>= (emacs-hmm-view-node-y node) 0))
                        emacs-hmm-view--nodes)))))

(ert-deftest emacs-hmm-view-breadcrumb-siblings-keep-order-and-position ()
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
    (emacs-hmm-view-test-with-view
        (mapconcat #'identity parts "\n")
      (emacs-hmm-view--goto-path (nth 2 paths))
      (should (equal (nth 2 paths) emacs-hmm-view--active))
      (should (equal paths
                     (mapcar #'emacs-hmm-view-node-path
                             (cl-remove-if-not #'emacs-hmm-view-node-path
                                               emacs-hmm-view--nodes))))
      (let ((before (mapcar (lambda (node)
                              (list (emacs-hmm-view-node-path node)
                                    (emacs-hmm-view-node-x node)
                                    (emacs-hmm-view-node-y node)))
                            emacs-hmm-view--nodes)))
        (emacs-hmm-view--goto-path (nth 3 paths))
        (should (equal before
                       (mapcar (lambda (node)
                                 (list (emacs-hmm-view-node-path node)
                                       (emacs-hmm-view-node-x node)
                                       (emacs-hmm-view-node-y node)))
                               emacs-hmm-view--nodes)))))))

(ert-deftest emacs-hmm-view-breadcrumb-rail-has-no-gaps ()
  (let* ((long "A long ancestor label that forces overflow")
         (parts (list "Root"
                      (concat "  " long)
                      (concat "    " long)
                      (concat "      " long)))
         (parent-path '(root 0 0 0)))
    (dotimes (i 8)
      (setq parts (append parts (list (concat "        Sibling "
                                              (number-to-string i))))))
    (emacs-hmm-view-test-with-view
        (mapconcat #'identity parts "\n")
      (emacs-hmm-view--goto-path (append parent-path (list 3)))
      (let* ((pseudo (car emacs-hmm-view--nodes))
             (rail-x (+ (emacs-hmm-view-node-x pseudo)
                        (emacs-hmm-view-node-w pseudo) -1))
             (rows (mapcar #'emacs-hmm-view--connector-row
                           (emacs-hmm-view-node-children pseudo)))
             (last-row (max (apply #'max rows)
                            (+ (emacs-hmm-view-node-y pseudo)
                               (emacs-hmm-view-node-h pseudo) -1)))
             (lines (split-string (buffer-string) "\n")))
        (cl-loop for row from (emacs-hmm-view-node-y pseudo) to last-row
                 do (should (member (aref (nth row lines) rail-x)
                                    '(?│ ?├ ?└))))))))

(ert-deftest emacs-hmm-view-copy-node ()
  (emacs-hmm-view-test-with-view
      "Root\n  Alpha\n    A1\n  Beta\n"
    (emacs-hmm-view--goto-path '(root 0))
    (unless emacs-hmm--details
      (setq-local emacs-hmm--details (make-hash-table :test 'equal)))
    (puthash '("Root" "Alpha") "Alpha's detailed note." emacs-hmm--details)
    (let ((kill-ring nil))
      (emacs-hmm-view-copy-node)
      (should (equal "Alpha" (current-kill 0))))
    (let ((kill-ring nil))
      (emacs-hmm-view-copy-node '(4))
      (should (equal "Alpha\nAlpha's detailed note." (current-kill 0))))
    (emacs-hmm-view--goto-path '(root 1))
    (let ((kill-ring nil))
      (emacs-hmm-view-copy-node '(4))
      (should (equal "Beta" (current-kill 0))))))

(ert-deftest emacs-hmm-view-copy-code-node-yanks-body ()
  (emacs-hmm-view-test-with-view
      "Root\n  Code: bash\n    | echo hi\n    | echo bye\n  Beta\n"
    (emacs-hmm-view--goto-path '(root 0))
    (let ((kill-ring nil))
      (emacs-hmm-view-copy-node)
      (should (equal "echo hi\necho bye" (current-kill 0))))
    (let ((kill-ring nil))
      (emacs-hmm-view-copy-node '(4))
      (should (equal "echo hi\necho bye" (current-kill 0))))
    (unless emacs-hmm--details
      (setq-local emacs-hmm--details (make-hash-table :test 'equal)))
    (puthash '("Root" "Code: bash") "Code note." emacs-hmm--details)
    (let ((kill-ring nil))
      (emacs-hmm-view-copy-node '(4))
      (should (equal "echo hi\necho bye\nCode note." (current-kill 0))))))

(ert-deftest emacs-hmm-view-yank-list-as-children ()
  (emacs-hmm-view-test-with-view
      "Root\n  Alpha\n  Beta\n"
    (emacs-hmm-view--goto-path '(root 0))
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
      (emacs-hmm-view-test--labels (progn (emacs-hmm-save-pending-buffers) (emacs-hmm-parse-file file)))))
    (should (equal '(root 0) emacs-hmm-view--active))
    (should (= 4 (length (emacs-hmm-node-children
                          (emacs-hmm--node-at '(root 0))))))))

(ert-deftest emacs-hmm-view-yank-list-item-types-and-nesting ()
  (emacs-hmm-view-test-with-view
      "Root\n  Alpha\n  Beta\n"
    (emacs-hmm-view--goto-path '(root 0))
    (let ((kill-ring
           (list (concat
                  "  1. First item\n"
                  "     ◦ Nested bullet\n"
                  "     • Another nested\n"
                  "  2) Second item\n"
                  "  - [x] Checked task\n"
                  "  ☐ Open task\n"
                  "  (a) Lettered\n"))))
      (emacs-hmm-view-yank))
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
      (emacs-hmm-view-test--labels (progn (emacs-hmm-save-pending-buffers) (emacs-hmm-parse-file file)))))
    (let ((first (emacs-hmm--node-at '(root 0 0))))
      (should (equal "First item" (emacs-hmm-node-label first)))
      (should (equal '("Nested bullet" "Another nested")
                     (mapcar #'emacs-hmm-node-label
                             (emacs-hmm-node-children first)))))))

(ert-deftest emacs-hmm-view-yank-rejects-non-list ()
  (emacs-hmm-view-test-with-view
      "Root\n  Alpha\n"
    (emacs-hmm-view--goto-path '(root 0))
    (let ((kill-ring (list "just some plain text\n")))
      (should-error (emacs-hmm-view-yank) :type 'user-error))
    (should (equal '("Root" ("Alpha"))
                   (emacs-hmm-view-test--labels (progn (emacs-hmm-save-pending-buffers) (emacs-hmm-parse-file file)))))))

(ert-deftest emacs-hmm-view-desktop-registered ()
  (should (eq (cdr (assq 'emacs-hmm-view-mode desktop-buffer-mode-handlers))
              #'emacs-hmm-view--desktop-restore))
  (emacs-hmm-view-test-with-view
      "Root\n  Alpha\n  Beta\n"
    (should (eq desktop-save-buffer #'emacs-hmm-view--desktop-save))
    (should (desktop-save-buffer-p nil (buffer-name)
                                   'emacs-hmm-view-mode))))

(ert-deftest emacs-hmm-view-desktop-roundtrip ()
  (let* ((dir (make-temp-file "emacs-hmm-view-desktop-" t))
         (file (expand-file-name "map.org" dir))
         (source nil)
         (view nil)
         (emacs-hmm-view-auto-expand-child nil))
    (write-region
     (emacs-hmm-view-test--org-map
      "Root\n  Alpha\n    A1\n  Beta\n    B1\n  Gamma\n    G1\n")
     nil file nil 'silent)
    (unwind-protect
        (progn
          (setq source (find-file-noselect file)
                view (emacs-hmm-view source t))
          (let (state restored)
            (with-current-buffer view
              (emacs-hmm-view--goto-path '(root 1))
              (emacs-hmm-view-toggle-mark)
              (emacs-hmm-view--goto-path '(root 1))
              (setq emacs-hmm--collapsed (make-hash-table :test 'equal))
              (puthash '(root 1) t emacs-hmm--collapsed)
              (puthash '(root 2) t emacs-hmm--collapsed)
              (setq-local emacs-hmm-view-detail-view nil)
              (setq-local emacs-hmm-view-detail-current-only nil)
              (setq emacs-hmm--nav-history '(("Root" "Alpha")
                                               ("Root" "Beta"))
                    emacs-hmm--nav-index 1)
              (emacs-hmm-view-toggle-freeform)
              (let ((desktop-dirname dir)
                    (desktop-file-name-format 'absolute))
                (setq state (emacs-hmm-view--desktop-save dir))))
            (should (equal (plist-get state :file) file))
            (should (equal (plist-get state :active) '("Root" "Beta")))
            (should (plist-get state :freeform))
            (should (equal (plist-get state :nav-history)
                           '(("Root" "Alpha") ("Root" "Beta"))))
            (should (= (plist-get state :nav-index) 1))
            (kill-buffer view)
            (setq view nil)
            (setq restored (emacs-hmm-view--desktop-restore
                            nil "*Emacs-HMM View: map.org*" state))
            (should (buffer-live-p restored))
            (with-current-buffer restored
              (should (derived-mode-p 'emacs-hmm-view-mode))
              (should (equal emacs-hmm--file file))
              (should (equal emacs-hmm-view--active '(root 1)))
              (should (gethash '(root 1) emacs-hmm--collapsed))
              (should (gethash '(root 2) emacs-hmm--collapsed))
              (should emacs-hmm-view--freeform)
              (should (gethash '(root 1) emacs-hmm--marked))
              (should (gethash '(root 1 0) emacs-hmm--marked))
              (should-not emacs-hmm-view-detail-view)
              (should-not emacs-hmm-view-detail-current-only)
              (should (equal emacs-hmm--nav-history
                             '(("Root" "Alpha") ("Root" "Beta"))))
              (should (= emacs-hmm--nav-index 1))
              (should (string-match-p "Beta" (buffer-string)))
              (should-not (string-match-p "Alpha" (buffer-string))))
            (setq view restored)))
      (when (buffer-live-p view) (kill-buffer view))
      (when (buffer-live-p source) (kill-buffer source))
      (delete-directory dir t))))

(ert-deftest emacs-hmm-view-desktop-preserves-link-view ()
  (let* ((dir (make-temp-file "emacs-hmm-view-desktop-link-" t))
         (file (expand-file-name "map.org" dir))
         (source nil)
         (view nil)
         (emacs-hmm-view-auto-expand-child nil))
    (write-region (emacs-hmm-view-test--org-map
                   "Root\n  Alpha\n  Beta\n  Gamma\n")
                  nil file nil 'silent)
    (emacs-hmm--add-link file '("Root" "Alpha") '("Root" "Beta"))
    (emacs-hmm--add-link file '("Root" "Alpha") '("Root" "Gamma"))
    (unwind-protect
        (progn
          (setq source (find-file-noselect file)
                view (emacs-hmm-view source t))
          (let (state restored)
            (with-current-buffer view
              (emacs-hmm-view--goto-path '(root 0))
              (emacs-hmm-view-toggle-links)
              (should (equal emacs-hmm-view--link-view '(root 0)))
              (let ((desktop-dirname dir)
                    (desktop-file-name-format 'absolute))
                (setq state (emacs-hmm-view--desktop-save dir))))
            (should (equal (plist-get state :active) '("Root" "Alpha")))
            (should (equal (plist-get state :link-view)
                           '("Root" "Alpha")))
            (kill-buffer view)
            (setq view nil)
            (setq restored (emacs-hmm-view--desktop-restore
                            nil "*Emacs-HMM View: map.org*" state))
            (with-current-buffer restored
              (should (equal emacs-hmm-view--link-view '(root 0)))
              (should (equal emacs-hmm-view--active '(root 0)))
              (should (string-match-p "Beta" (buffer-string)))
              (should (string-match-p "Gamma" (buffer-string))))
            (setq view restored)))
      (when (buffer-live-p view) (kill-buffer view))
      (when (buffer-live-p source) (kill-buffer source))
      (delete-directory dir t))))

(ert-deftest emacs-hmm-view-focus-skips-out-of-focus-subtrees ()
  (emacs-hmm-view-test-with-view
      "Root\n  Alpha\n    A1\n  Beta\n    B1\n"
    (emacs-hmm-view--goto-path '(root 0))
    (should (equal '(root 0) emacs-hmm-view--focus-canonical))
    ;; Even if the sibling branch is marked open, focus scope must keep
    ;; its descendants out of the layout.
    (remhash '(root 1) emacs-hmm--collapsed)
    (let ((built nil)
          (orig (symbol-function 'emacs-hmm-view--build)))
      (cl-letf (((symbol-function 'emacs-hmm-view--build)
                 (lambda (node path &optional no-children)
                   (push (copy-sequence path) built)
                   (funcall orig node path no-children))))
        (emacs-hmm-view--redraw '(root 0)))
      (should-not (member '(root 1 0) built))
      (should (string-match-p "Beta" (buffer-string)))
      (should-not (string-match-p "B1" (buffer-string))))))

(ert-deftest emacs-hmm-view-narrow-skips-outside-subtrees ()
  (emacs-hmm-view-test-with-view
      "Root\n  Alpha\n    A1\n  Beta\n    B1\n"
    (emacs-hmm-view--goto-path '(root 0))
    (emacs-hmm-view-narrow-to-subtree)
    (let ((built nil)
          (orig (symbol-function 'emacs-hmm-view--build)))
      (cl-letf (((symbol-function 'emacs-hmm-view--build)
                 (lambda (node path &optional no-children)
                   (push (copy-sequence path) built)
                   (funcall orig node path no-children))))
        (emacs-hmm-view--redraw '(root 0)))
      (should built)
      (should (cl-every (lambda (path)
                          (emacs-hmm--path-prefix-p '(root 0) path))
                        built))
      (should-not (string-match-p "Beta" (buffer-string)))
      (should-not (string-match-p "B1" (buffer-string))))))

(ert-deftest emacs-hmm-view-skips-source-scan-when-point-unchanged ()
  (let* ((dir (make-temp-file "emacs-hmm-view-source-skip-" t))
         (file (expand-file-name "map.org" dir))
         (source nil)
         (view nil)
         (scans 0))
    (write-region (concat "# -*- mode: emacs-hmm-org; -*-\n"
                          "* Root\n** Alpha\n** Beta\n")
                  nil file nil 'silent)
    (unwind-protect
        (progn
          (setq source (find-file-noselect file)
                view (emacs-hmm-view source t))
          (let ((orig (symbol-function 'emacs-hmm--org-point-path)))
            (cl-letf (((symbol-function 'emacs-hmm--org-point-path)
                       (lambda ()
                         (setq scans (1+ scans))
                         (funcall orig))))
              (with-current-buffer view
                (emacs-hmm-view--sync-from-source-point)
                (should (= scans 0))
                (with-current-buffer source
                  (goto-char (point-min))
                  (search-forward "** Alpha")
                  (beginning-of-line))
                (emacs-hmm-view--sync-from-source-point)
                (should (= scans 1))
                (emacs-hmm-view--sync-from-source-point)
                (should (= scans 1))))))
      (when (buffer-live-p view) (kill-buffer view))
      (when (buffer-live-p source) (kill-buffer source))
      (delete-directory dir t))))

(ert-deftest emacs-hmm-view-active-move-does-not-redraw-without-details ()
  (emacs-hmm-view-test-with-view
      "Root\n  Alpha\n  Beta\n"
    (emacs-hmm-view--goto-path '(root 0))
    (let ((redraws 0))
      (cl-letf (((symbol-function 'emacs-hmm-view--redraw)
                 (lambda (&rest _) (setq redraws (1+ redraws)))))
        (emacs-hmm-view--goto-path '(root 1))
        (should (= redraws 0))
        (should (equal '(root 1) emacs-hmm-view--active))
        (goto-char (car (gethash '(root 0) emacs-hmm-view--ranges)))
        (emacs-hmm-view--update-overlay)
        (should (= redraws 0))
        (should (equal '(root 0) emacs-hmm-view--active))))))

(ert-deftest emacs-hmm-view-parses-structured-annotations-once ()
  (let* ((dir (make-temp-file "emacs-hmm-view-parse-once-" t))
         (file (expand-file-name "map.org" dir))
         (source nil)
         (view nil)
         (annotation-reads 0)
         (parses 0))
    (write-region (concat "# -*- mode: emacs-hmm-org; -*-\n"
                          "* Root\n:PROPERTIES:\n:ID: r\n:END:\n"
                          "** Alpha :t1:\n:PROPERTIES:\n:ID: a\n"
                          ":END:\nAlpha detail\n")
                  nil file nil 'silent)
    (unwind-protect
        (progn
          (setq source (find-file-noselect file))
          (let ((orig-ann (symbol-function 'emacs-hmm--org-tree-annotations))
                (orig-parse (symbol-function 'emacs-hmm-parse-string)))
            (cl-letf (((symbol-function 'emacs-hmm--org-tree-annotations)
                       (lambda (f)
                         (setq annotation-reads (1+ annotation-reads))
                         (funcall orig-ann f)))
                      ((symbol-function 'emacs-hmm-parse-string)
                       (lambda (&rest args)
                         (setq parses (1+ parses))
                         (apply orig-parse args))))
              (setq view (emacs-hmm-view source t))
              (should (= 1 annotation-reads))
              (should (= 1 parses))
              (with-current-buffer view
                (should (equal "Alpha detail"
                               (gethash '("Root" "Alpha")
                                        emacs-hmm--details)))
                (should (equal '("t1")
                               (gethash '("Root" "Alpha")
                                        emacs-hmm--tags)))
                (emacs-hmm-view-refresh))
              (should (= 2 annotation-reads))
              (should (= 2 parses)))))
      (when (buffer-live-p view) (kill-buffer view))
      (when (buffer-live-p source) (kill-buffer source))
      (delete-directory dir t))))

(ert-deftest emacs-hmm-view-initial-render-respects-node-limit ()
  (let* ((lines (list "Root"))
         (text nil))
    (dotimes (i 500)
      (push (format "  Child %d" i) lines))
    (setq text (concat (mapconcat #'identity (nreverse lines) "\n") "\n"))
    (emacs-hmm-view-test-with-view
        text
      (should (<= (length emacs-hmm-view--nodes)
                  emacs-hmm-view-max-expanded-nodes))
      (should (<= emacs-hmm-view--visible-total
                  emacs-hmm-view-max-expanded-nodes)))))

(ert-deftest emacs-hmm-view-toggle-refuses-past-node-limit ()
  (let* ((lines (list "Root" "  Big")) text)
    (dotimes (i 500)
      (setq lines (append lines (list (format "    Leaf %d" i)))))
    (setq lines (append lines (list "  Small")))
    (setq text (concat (mapconcat #'identity lines "\n") "\n"))
    (emacs-hmm-view-test-with-view
        text
      (let ((emacs-hmm-view-auto-expand-child nil))
        (puthash '(root 0) t emacs-hmm--collapsed)
        (emacs-hmm-view--redraw '(root))
        (emacs-hmm-view--goto-path '(root 0))
        (should (gethash '(root 0) emacs-hmm--collapsed))
        (emacs-hmm-view-toggle-node)
        (should (gethash '(root 0) emacs-hmm--collapsed))
        (should (<= (length emacs-hmm-view--nodes)
                    emacs-hmm-view-max-expanded-nodes))))))

(ert-deftest emacs-hmm-view-expand-all-respects-node-limit ()
  (let* ((lines (list "Root" "  Big")) text)
    (dotimes (i 500)
      (setq lines (append lines (list (format "    Leaf %d" i)))))
    (setq text (concat (mapconcat #'identity lines "\n") "\n"))
    (emacs-hmm-view-test-with-view
        text
      (emacs-hmm-view-fold-all)
      (emacs-hmm-view-expand-all)
      (should (<= (length emacs-hmm-view--nodes)
                  emacs-hmm-view-max-expanded-nodes))
      (should (<= emacs-hmm-view--visible-total
                  emacs-hmm-view-max-expanded-nodes)))))

(ert-deftest emacs-hmm-view-expand-subtree-respects-node-limit ()
  (let* ((lines (list "Root" "  Big")) text)
    (dotimes (i 500)
      (setq lines (append lines (list (format "    Leaf %d" i)))))
    (setq text (concat (mapconcat #'identity lines "\n") "\n"))
    (emacs-hmm-view-test-with-view
        text
      (let ((emacs-hmm-view-auto-expand-child nil))
        (puthash '(root 0) t emacs-hmm--collapsed)
        (emacs-hmm-view--redraw '(root))
        (emacs-hmm-view--goto-path '(root 0))
        (emacs-hmm-view-expand-subtree)
        (should (<= (length emacs-hmm-view--nodes)
                    emacs-hmm-view-max-expanded-nodes))
        (should (<= emacs-hmm-view--visible-total
                    emacs-hmm-view-max-expanded-nodes))))))

(ert-deftest emacs-hmm-view-expand-refuses-at-exact-node-limit ()
  (let* ((make-text
          (lambda (leaf-count)
            (let ((lines (list "Root" "  Big")))
              (dotimes (i leaf-count)
                (setq lines (append lines (list (format "    Leaf %d" i)))))
              (concat (mapconcat #'identity lines "\n") "\n")))))
    ;; 1 root + 1 Big + 398 leaves = 400 visible nodes: refuse.
    (emacs-hmm-view-test-with-view
        (funcall make-text 398)
      (emacs-hmm-view-fold-all)
      (should (gethash '(root 0) emacs-hmm--collapsed))
      (emacs-hmm-view-expand-all)
      (should (gethash '(root 0) emacs-hmm--collapsed))
      (let ((emacs-hmm-view-auto-expand-child nil))
        (emacs-hmm-view--goto-path '(root 0))
        (emacs-hmm-view-expand-subtree)
        (should (gethash '(root 0) emacs-hmm--collapsed))
        (emacs-hmm-view-toggle-node)
        (should (gethash '(root 0) emacs-hmm--collapsed))))
    ;; 399 total nodes is below the refusal threshold.
    (emacs-hmm-view-test-with-view
        (funcall make-text 397)
      (emacs-hmm-view-fold-all)
      (emacs-hmm-view-expand-all)
      (should-not (gethash '(root 0) emacs-hmm--collapsed))
      (should (= 399 (length emacs-hmm-view--nodes))))))

(ert-deftest emacs-hmm-view-add-sibling-fails-before-prompt-at-root ()
  (emacs-hmm-view-test-with-view
      "Root\n  Alpha\n"
    (emacs-hmm-view--goto-path '(root))
    (let ((prompted nil))
      (cl-letf (((symbol-function 'read-string)
                 (lambda (&rest _)
                   (setq prompted t)
                   "Should not be read")))
        (should-error (call-interactively #'emacs-hmm-view-add-sibling)
                      :type 'user-error))
      (should-not prompted))))

(ert-deftest emacs-hmm-view-add-refuses-at-node-limit ()
  (let* ((lines (list "Root")))
    (dotimes (i 398)
      (setq lines (append lines (list (format "  Leaf %d" i)))))
    (emacs-hmm-view-test-with-view
        (mapconcat #'identity lines "\n")
      (emacs-hmm-view--goto-path '(root 0))
      (let ((before (emacs-hmm-count-nodes (progn (emacs-hmm-save-pending-buffers) (emacs-hmm-parse-file file)))))
        (should-error (emacs-hmm-view-add-child "Overflow")
                      :type 'user-error)
        (should (= before (emacs-hmm-count-nodes (progn (emacs-hmm-save-pending-buffers) (emacs-hmm-parse-file file)))))))))

(ert-deftest emacs-hmm-view-truncated-view-navigates-to-last-sibling ()
  (let* ((lines (list "Root")))
    (dotimes (i 405)
      (setq lines (append lines (list (format "  Leaf %d" i)))))
    (emacs-hmm-view-test-with-view
        (mapconcat #'identity lines "\n")
      (should emacs-hmm-view--truncated)
      (should (string-match-p "limited" header-line-format))
      (should (<= (length emacs-hmm-view--nodes)
                  emacs-hmm-view-max-expanded-nodes))
      (emacs-hmm-view--redraw '(root))
      (emacs-hmm-view--goto-path '(root 404))
      (should (equal '(root 404) emacs-hmm-view--active))
      (should (gethash '(root 404) emacs-hmm-view--ranges)))))

(ert-deftest emacs-hmm-view-detail-lines-are-capped ()
  (let ((lines nil))
    (dotimes (i 60)
      (push (format "Line %d" i) lines))
    (emacs-hmm-view-test-with-view
        "Root\n  Alpha\n"
      (emacs-hmm--set-detail file '("Root" "Alpha")
                              (mapconcat #'identity (nreverse lines) "\n"))
      (emacs-hmm-view-refresh)
      (emacs-hmm-view--goto-path '(root 0))
      (let* ((node (cl-find '(root 0) emacs-hmm-view--nodes
                            :key #'emacs-hmm-view-node-path
                            :test #'equal))
             (node-lines (emacs-hmm-view-node-lines node))
             (detail-lines (cl-remove-if-not
                            (lambda (line) (string-prefix-p "  " line))
                            node-lines)))
        (should (= (length detail-lines)
                   emacs-hmm-view-detail-max-lines))
        (should (equal "  …" (car (last detail-lines))))
        (let ((opened nil))
          (cl-letf (((symbol-function 'display-buffer)
                     (lambda (buffer &rest _) (setq opened buffer) buffer)))
            (emacs-hmm-show-detail))
          (should opened)
          (with-current-buffer opened
            (should (string-match-p "Line 59" (buffer-string)))
            (kill-buffer opened)))))))

(ert-deftest emacs-hmm-view-detail-and-code-view-remove-emoji ()
  (emacs-hmm-view-test-with-view
      "Root\n  Alpha\n  Code: bash\n    | echo 👾 hi\n"
    (emacs-hmm--set-detail file '("Root" "Alpha") "🎉 Party detail")
    (emacs-hmm-view-refresh)
    (emacs-hmm-view--goto-path '(root 0))
    (let (opened)
      (cl-letf (((symbol-function 'display-buffer)
                 (lambda (buffer &rest _) (setq opened buffer) buffer)))
        (emacs-hmm-show-detail))
      (should opened)
      (with-current-buffer opened
        (should-not (string-match-p "🎉" (buffer-string)))
        (should (string-match-p "Party detail" (buffer-string)))
        (kill-buffer opened)))
    (emacs-hmm-view--goto-path '(root 1))
    (let (opened)
      (cl-letf (((symbol-function 'display-buffer)
                 (lambda (buffer &rest _) (setq opened buffer) buffer)))
        (emacs-hmm-show-detail))
      (should opened)
      (with-current-buffer opened
        (should-not (string-match-p "👾" (buffer-string)))
        (should (string-match-p "echo hi" (buffer-string)))
        (kill-buffer opened)))))

(ert-deftest emacs-hmm-view-emoji-strip-preserves-face-properties ()
  (let ((stripped (emacs-hmm-view--strip-emoji
                   (propertize "👾 #tag" 'face 'emacs-hmm-tag))))
    (should (equal "#tag" stripped))
    (should (eq (get-text-property 0 'face stripped) 'emacs-hmm-tag))))

(ert-deftest emacs-hmm-view-expand-subtree-refuses-without-walking ()
  (let* ((lines (list "Root" "  Big")))
    (dotimes (i 500)
      (setq lines (append lines (list (format "    Leaf %d" i)))))
    (emacs-hmm-view-test-with-view
        (mapconcat #'identity lines "\n")
      (let ((emacs-hmm-view-auto-expand-child nil))
        (puthash '(root 0) t emacs-hmm--collapsed)
        (emacs-hmm-view--redraw '(root))
        (emacs-hmm-view--goto-path '(root 0))
        (let ((called 0)
              (orig (symbol-function 'emacs-hmm--subtree-paths)))
          (cl-letf (((symbol-function 'emacs-hmm--subtree-paths)
                     (lambda (&rest args)
                       (setq called (1+ called))
                       (apply orig args))))
            (emacs-hmm-view-expand-subtree))
          (should (= called 0))
          (should (gethash '(root 0) emacs-hmm--collapsed)))))))

(ert-deftest emacs-hmm-view-duplicate-labels-edit-correct-node ()
  (emacs-hmm-view-test-with-view
      "Root\n  Same\n  Same\n"
    (emacs-hmm-view--goto-path '(root 1))
    (cl-letf (((symbol-function 'read-string)
               (lambda (&rest _) "Second detail")))
      (emacs-hmm-edit-detail))
    (should (= 1 (how-many "Second detail")))
    (emacs-hmm-view--goto-path '(root 1))
    (emacs-hmm-view-todo-toggle)
    (emacs-hmm-view--goto-path '(root 1))
    (emacs-hmm-view-rename-node "Other")
    (let* ((tree (progn (emacs-hmm-save-pending-buffers) (emacs-hmm-parse-file file)))
           (children (emacs-hmm-node-children tree)))
      (should (equal '("Same" "Other")
                     (mapcar #'emacs-hmm-node-label children)))
      (should (null (emacs-hmm-node-detail (car children))))
      (should (equal "Second detail"
                     (emacs-hmm-node-detail (cadr children))))
      (should (null (emacs-hmm-node-todo (car children))))
      (should (equal "TODO" (emacs-hmm-node-todo (cadr children)))))))

(ert-deftest emacs-hmm-view-duplicate-labels-delete-correct-node ()
  (emacs-hmm-view-test-with-view
      "Root\n  Same\n  Same\n"
    (emacs-hmm-view--goto-path '(root 1))
    (let ((emacs-hmm-delete-confirm nil))
      (emacs-hmm-view-delete-node))
    (let* ((tree (progn (emacs-hmm-save-pending-buffers) (emacs-hmm-parse-file file)))
           (children (emacs-hmm-node-children tree)))
      (should (= 1 (length children)))
      (should (equal "Same" (emacs-hmm-node-label (car children)))))))

(ert-deftest emacs-hmm-view-edit-refuses-after-external-file-change ()
  (emacs-hmm-view-test-with-view
      "Root\n  Alpha\n"
    (with-temp-file file
      (insert (emacs-hmm-view-test--org-map "Root\n  Alpha\n  Beta\n")))
    (condition-case err
        (progn
          (emacs-hmm-view-add-child "Child")
          (ert-fail "Expected edit to be refused"))
      (user-error
       (should (string-match-p "revert" (error-message-string err)))))
    (emacs-hmm-view--goto-path '(root 0))
    (with-current-buffer source
      (revert-buffer t t t))
    (emacs-hmm-view--goto-path '(root 0))
    (emacs-hmm-view-add-child "Child")
    (should (equal '("Root" ("Alpha" ("Child")) ("Beta"))
                   (emacs-hmm-view-test--labels (progn (emacs-hmm-save-pending-buffers) (emacs-hmm-parse-file file)))))))

(ert-deftest emacs-hmm-view-edit-refuses-unsaved-source-buffer ()
  (emacs-hmm-view-test-with-view
      "Root\n  Alpha\n"
    (with-current-buffer source
      (goto-char (point-max))
      (insert "** Prompt change\\n"))
    (should-error (emacs-hmm-view-add-child "Child")
                  :type 'user-error)
    (should (equal '("Root" ("Alpha"))
                   (emacs-hmm-view-test--labels (progn (emacs-hmm-save-pending-buffers) (emacs-hmm-parse-file file)))))))

(provide 'emacs-hmm-view-test)
;;; emacs-hmm-view-test.el ends here
