;;; mindmapper-test.el --- Tests for mindmapper  -*- lexical-binding: t; -*-

;;; Commentary:

;; Run with:  make test

;;; Code:

(require 'ert)
(require 'mindmapper)


(defconst mindmapper-test-root
  (file-name-directory (locate-library "mindmapper"))
  "Directory containing the mindmapper sources.")

(defun mindmapper-test--face-contains-p (face symbol)
  "Return non-nil when FACE is SYMBOL or a face list containing SYMBOL."
  (or (eq face symbol)
      (and (listp face) (memq symbol face))))


(defmacro mindmapper-test-with-map (text &rest body)
  "Visit TEXT in a `mindmapper-mode' buffer and evaluate BODY."
  (declare (indent 1))
  `(with-temp-buffer
     (insert ,text)
     (mindmapper-mode)
     (goto-char (point-min))
     ,@body))

;;; Parsing

(ert-deftest mindmapper-parse-simple ()
  (let* ((tree (mindmapper-parse-string "Root\n  A\n    A1\n  B\n"))
         (children (mindmapper-node-children tree)))
    (should (equal "Root" (mindmapper-node-label tree)))
    (should (= 2 (length children)))
    (should (equal '("A" "B")
                   (mapcar #'mindmapper-node-label children)))
    (should (equal '("A1")
                   (mapcar #'mindmapper-node-label
                           (mindmapper-node-children (car children)))))
    (should (= 4 (mindmapper-count-nodes tree)))))

(ert-deftest mindmapper-parse-ignores-blank-lines ()
  (let ((tree (mindmapper-parse-string "\nRoot\n\n  A\n\n")))
    (should (= 2 (mindmapper-count-nodes tree)))
    (should (equal "Root" (mindmapper-node-label tree)))))

(ert-deftest mindmapper-parse-rejects-two-roots ()
  (should-error (mindmapper-parse-string "A\nB\n") :type 'user-error))

(ert-deftest mindmapper-parse-rejects-empty ()
  (should-error (mindmapper-parse-string "  \n\n") :type 'user-error))

(ert-deftest mindmapper-parse-rejects-tabs ()
  (should-error (mindmapper-parse-string "Root\n\tA\n") :type 'user-error))

(ert-deftest mindmapper-parse-deep-indentation ()
  (let* ((text "Root\n  A\n      A1\n        A2\n")
         (tree (mindmapper-parse-string text)))
    (should (= 4 (mindmapper-count-nodes tree)))
    (should (equal "A2"
                   (mindmapper-node-label
                    (car (mindmapper-node-children
                          (car (mindmapper-node-children
                                (car (mindmapper-node-children tree)))))))))))

;;; Source mode and folding

(ert-deftest mindmapper-mode-levels ()
  (mindmapper-test-with-map "Root\n  A\n    A1\n  B\n"
    (should (= 1 (mindmapper--outline-level)))
    (forward-line 1)
    (should (= 2 (mindmapper--outline-level)))
    (forward-line 1)
    (should (= 3 (mindmapper--outline-level)))
    (forward-line 1)
    (should (= 2 (mindmapper--outline-level)))))

(ert-deftest mindmapper-mode-binds-tab ()
  (mindmapper-test-with-map "Root\n  A\n"
    (should (eq 'outline-cycle (key-binding (kbd "TAB"))))
    (should (eq 'outline-cycle-buffer (key-binding (kbd "<backtab>"))))))

(ert-deftest mindmapper-mode-hides-subtree ()
  (mindmapper-test-with-map "Root\n  A\n    A1\n  B\n"
    (goto-char (point-min))
    (outline-hide-subtree)
    (goto-char (point-min))
    (should (search-forward "A1" nil t))
    (should (invisible-p (match-beginning 0)))
    (outline-show-all)
    (should-not (invisible-p (match-beginning 0)))))

(ert-deftest mindmapper-mode-derives-from-outline ()
  (mindmapper-test-with-map "Root\n"
    (should (derived-mode-p 'outline-mode))))

;;; Layout

(ert-deftest mindmapper-partition-is-contiguous ()
  (dolist (case '(((5 3 9 1) 2)
                  ((1 1 1) 3)
                  ((7) 1)
                  ((2 2 2 2 2) 2)))
    (let* ((heights (car case))
           (columns (cadr case))
           (ranges (mindmapper--partition heights columns)))
      (should (= (min columns (length heights)) (length ranges)))
      (should (= 0 (caar ranges)))
      (should (= (length heights) (cdr (car (last ranges)))))
      (let ((rest ranges))
        (while (cdr rest)
          (should (= (cdar rest) (caar (cdr rest))))
          (setq rest (cdr rest)))))))

(defun mindmapper-test-partition-height (heights ranges)
  "Return the tallest column produced by RANGES over HEIGHTS."
  (cl-loop for (start . end) in ranges
           maximize (+ (cl-loop for i from start below end
                                sum (nth i heights))
                       (1- (- end start)))))

(ert-deftest mindmapper-partition-balances ()
  ;; Ten one-line panels in two columns: 5 + 4 separators = 9 lines.
  (let* ((heights (make-list 10 1))
         (ranges (mindmapper--partition heights 2)))
    (should (= 9 (mindmapper-test-partition-height heights ranges))))
  ;; A tall panel may not be split, so 9 | 1 + 9 + 1 separator is optimal.
  (let* ((heights '(9 1 9))
         (ranges (mindmapper--partition heights 2)))
    (should (= 11 (mindmapper-test-partition-height heights ranges)))))

(ert-deftest mindmapper-render-counts-visible-nodes ()
  (let* ((tree (mindmapper-parse-string "Root\n  A\n    A1\n    A2\n  B\n"))
         (collapsed (make-hash-table :test 'equal)))
    (should (= 5 (mindmapper--visible-count tree '(root) collapsed)))
    (puthash '(root 0) t collapsed)
    (should (= 3 (mindmapper--visible-count tree '(root) collapsed)))
    (puthash '(root) t collapsed)
    (should (= 1 (mindmapper--visible-count tree '(root) collapsed)))))

(ert-deftest mindmapper-render-collapses-subtree ()
  (let* ((tree (mindmapper-parse-string "Root\n  A\n    A1\n  B\n"))
         (collapsed (make-hash-table :test 'equal))
         (text (mapconcat #'identity
                          (mindmapper-render-lines tree collapsed 2) "\n")))
    (should (string-match-p "A1" text))
    (puthash '(root 0) t collapsed)
    (setq text (mapconcat #'identity
                          (mindmapper-render-lines tree collapsed 2) "\n"))
    (should-not (string-match-p "A1" text))
    (should (string-match-p "A ▸" text))))

(ert-deftest mindmapper-render-root-only-when-collapsed ()
  (let* ((tree (mindmapper-parse-string "Root\n  A\n  B\n"))
         (collapsed (make-hash-table :test 'equal)))
    (puthash '(root) t collapsed)
    (should (= 1 (length (mindmapper-render-lines tree collapsed 3))))))

(ert-deftest mindmapper-wrap-text-splits-at-spaces ()
  (should (equal '("one two" "three four")
                 (mindmapper--wrap-text "one two three four" 10)))
  (should (equal '("abcd" "efgh")
                 (mindmapper--wrap-text "abcdefgh" 4)))
  (should (equal '("short") (mindmapper--wrap-text "short" 30)))
  (should (equal '("short") (mindmapper--wrap-text "short" nil))))

(ert-deftest mindmapper-render-wraps-long-labels ()
  (let* ((tree (mindmapper-parse-string
                "Root\n  A label that is definitely longer than thirty columns\n"))
         (collapsed (make-hash-table :test 'equal))
         (lines (mindmapper-render-lines tree collapsed 1))
         (text (mapconcat #'identity lines "\n")))
    (should (cl-every (lambda (line) (<= (length line) 30)) lines))
    (should (string-match-p "A label that is definitely" text))
    (should (string-match-p "longer than thirty columns" text))))

(ert-deftest mindmapper-render-wrap-width-is-configurable ()
  (let ((mindmapper-max-label-width 10))
    (let* ((tree (mindmapper-parse-string "Root\n  one two three four\n"))
           (lines (mindmapper-render-lines
                   tree (make-hash-table :test 'equal) 1)))
      (should (cl-some (lambda (line) (string-match-p "\\`one two\\'" line))
                       lines))
      (should (cl-some (lambda (line) (string-match-p "\\`three four\\'" line))
                       lines)))))

(ert-deftest mindmapper-render-wrapped-lines-keep-path ()
  (let* ((tree (mindmapper-parse-string
                "Root\n  A label that is definitely longer than thirty columns\n    Child\n"))
         (lines (mindmapper-render-lines
                 tree (make-hash-table :test 'equal) 1))
         (continuation (cl-find-if
                        (lambda (line)
                          (string-match-p "longer than thirty" line))
                        lines)))
    (should continuation)
    (should (equal '(root 0)
                   (get-text-property (string-match "longer" continuation)
                                      'mindmapper-path continuation)))))

(ert-deftest mindmapper-render-fontifies-label-key ()
  (let* ((text (mindmapper-render-string "Root\n  Key: Value\n" nil 1))
         (key-pos (string-match "Key" text))
         (value-pos (string-match "Value" text))
         (key-face (get-text-property key-pos 'face text))
         (value-face (get-text-property value-pos 'face text)))
    (should (memq 'mindmapper-label-key
                  (if (listp key-face) key-face (list key-face))))
    (should-not (memq 'mindmapper-label-key
                      (if (listp value-face) value-face (list value-face))))))

(ert-deftest mindmapper-render-keyed-nodes-keep-normal-face ()
  (let* ((text (mindmapper-render-string
                "Root\n  Node\n  Key:Value\n  Definition: Something\n" nil 1))
         (node-face (get-text-property (string-match "Node" text) 'face text))
         (key-face (get-text-property (string-match "Key" text) 'face text))
         (def-face (get-text-property (string-match "Definition" text) 'face text)))
    (should (memq 'mindmapper-node
                  (if (listp node-face) node-face (list node-face))))
    (should-not (memq 'mindmapper-node
                      (if (listp key-face) key-face (list key-face))))
    (should-not (memq 'mindmapper-node
                      (if (listp def-face) def-face (list def-face))))))

(ert-deftest mindmapper-render-keeps-panel-order ()
  (let* ((tree (mindmapper-parse-string "R\n  A\n  B\n  C\n  D\n"))
         (text (mapconcat #'identity
                          (mindmapper-render-lines
                           tree (make-hash-table :test 'equal) 2)
                          "\n"))
         (positions (mapcar (lambda (label) (string-match-p label text))
                            '("A" "B" "C" "D"))))
    (should (= 4 (length (delete-dups (copy-sequence positions)))))
    ;; Panels keep their relative order within and across columns.
    (should (< (nth 0 positions) (nth 1 positions)))
    (should (< (nth 2 positions) (nth 3 positions)))))

;;; The example maps

(ert-deftest mindmapper-example-web-vulnerabilities ()
  (let* ((file (expand-file-name "mindmaps/web-vulnerabilities.mindmap"
                                 mindmapper-test-root))
         (tree (mindmapper-parse-file file))
         (collapsed (make-hash-table :test 'equal))
         (lines (mindmapper-render-lines tree collapsed 3))
         (text (mapconcat #'identity lines "\n")))
    (let ((total (mindmapper-count-nodes tree)))
      ;; The agent integration grows this file, so only the floor is fixed.
      (should (>= total 75))
      (should (= total (mindmapper--visible-count tree '(root) collapsed))))
    (let ((case-fold-search nil))
      (dolist (label '("Injection" "Broken Access Control" "Client-side"
                       "Data & Transport" "Config & Supply Chain"))
        (should (= 1 (cl-count-if (lambda (line) (string-match-p label line))
                                  lines)))))
    (should (string-match-p "SQL injection" text))))

(ert-deftest mindmapper-example-side-project ()
  (let ((tree (mindmapper-parse-file
               (expand-file-name "mindmaps/side-project.mindmap"
                                 mindmapper-test-root))))
    (should (= 50 (mindmapper-count-nodes tree)))))

(ert-deftest mindmapper-map-toggle-round-trip ()
  (with-temp-buffer
    (insert "Root\n  A\n    A1\n  B\n")
    (let* ((source (current-buffer))
           (view (mindmapper--make-view-buffer source)))
      (unwind-protect
          (with-current-buffer view
            (should (derived-mode-p 'mindmapper-map-mode))
            (should (= 4 (mindmapper-count-nodes mindmapper--tree)))
            (should (string-match-p "A1" (buffer-string)))
            (goto-char (mindmapper--find-path '(root 0)))
            (mindmapper-toggle-node)
            (should (gethash '(root 0) mindmapper--collapsed))
            (should-not (string-match-p "A1" (buffer-string)))
            (goto-char (mindmapper--find-path '(root 0)))
            (mindmapper-toggle-node)
            (should-not (gethash '(root 0) mindmapper--collapsed))
            (should (string-match-p "A1" (buffer-string))))
        (kill-buffer view)))))

(ert-deftest mindmapper-focus-mode-dims-outside-subtree ()
  (with-temp-buffer
    (insert "Root\n  A\n    A1\n  B\n")
    (let* ((source (current-buffer))
           (view (mindmapper--make-view-buffer source)))
      (unwind-protect
          (with-current-buffer view
            (goto-char (mindmapper--find-path '(root 0)))
            (mindmapper-focus-mode 1)
            (should mindmapper-focus-mode)
            (should (equal '(root 0) mindmapper--focused-path))
            (should (mindmapper-test--face-contains-p
                         (get-text-property
                          (mindmapper--find-path '(root 0)) 'face)
                         'mindmapper-branch))
            (should (mindmapper-test--face-contains-p
                         (get-text-property
                          (mindmapper--find-path '(root 0 0)) 'face)
                         'mindmapper-branch))
            (should (eq (get-text-property
                         (mindmapper--find-path '(root 1)) 'face)
                        'mindmapper-dimmed))
            (should (eq (get-text-property
                         (mindmapper--find-path '(root)) 'face)
                        'mindmapper-dimmed))
            ;; Navigation redraws the map; focus must follow without
            ;; waiting for a post-command refresh.
            (mindmapper-next-node)
            (should (equal '(root 0 0) mindmapper--focused-path))
            (should (eq (get-text-property
                         (mindmapper--find-path '(root 0)) 'face)
                        'mindmapper-dimmed))
            (should (mindmapper-test--face-contains-p
                         (get-text-property
                          (mindmapper--find-path '(root 0 0)) 'face)
                         'mindmapper-branch))
            (goto-char (mindmapper--find-path '(root 1)))
            (mindmapper--focus-update)
            (should (equal '(root 1) mindmapper--focused-path))
            (should (eq (get-text-property
                         (mindmapper--find-path '(root 0)) 'face)
                        'mindmapper-dimmed))
            (mindmapper-focus-mode -1)
            (should-not mindmapper-focus-mode)
            (should (mindmapper-test--face-contains-p
                         (get-text-property
                          (mindmapper--find-path '(root)) 'face)
                         'mindmapper-root)))
        (kill-buffer view)))))

(ert-deftest mindmapper-focus-mode-auto-expands-after-navigation ()
  (with-temp-buffer
    (insert "Root\n  A\n    A1\n      A1a\n        A1b\n  B\n    B1\n")
    (let* ((source (current-buffer))
           (view (mindmapper--make-view-buffer source)))
      (unwind-protect
          (with-current-buffer view
            (goto-char (mindmapper--find-path '(root 0)))
            (mindmapper-focus-mode 1)
            (mindmapper-next-node)
            (run-hooks 'post-command-hook)
            (should (equal '(root 0 0) mindmapper--focused-path))
            ;; Auto-expand opens A1 one level and folds the rest.
            (should-not (gethash '(root 0 0) mindmapper--collapsed))
            (should (gethash '(root 0 0 0) mindmapper--collapsed))
            (should (gethash '(root 1) mindmapper--collapsed))
            (should (string-match-p "A1a" (buffer-string)))
            (should-not (string-match-p "A1b" (buffer-string)))
            (should-not (string-match-p "B1" (buffer-string)))
            (should (mindmapper-test--face-contains-p
                         (get-text-property
                          (mindmapper--find-path '(root 0 0)) 'face)
                         'mindmapper-branch))
            (should (eq (get-text-property
                         (mindmapper--find-path '(root 1)) 'face)
                        'mindmapper-dimmed)))
        (kill-buffer view)))))

(ert-deftest mindmapper-map-toggle-subtree ()
  (with-temp-buffer
    (insert "Root\n  A\n    A1\n      A1a\n  B\n    B1\n")
    (let* ((source (current-buffer))
           (view (mindmapper--make-view-buffer source)))
      (unwind-protect
          (with-current-buffer view
            (should (eq (lookup-key mindmapper-map-mode-map "_")
                        #'mindmapper-toggle-subtree))
            (puthash '(root 0) t mindmapper--collapsed)
            (puthash '(root 0 0) t mindmapper--collapsed)
            (mindmapper--redraw '(root 0))
            (should-not (string-match-p "A1a" (buffer-string)))
            (goto-char (mindmapper--find-path '(root 0)))
            (mindmapper-toggle-subtree)
            (should (string-match-p "A1a" (buffer-string)))
            (should-not (gethash '(root 0) mindmapper--collapsed))
            (should-not (gethash '(root 0 0) mindmapper--collapsed))
            (mindmapper-toggle-subtree)
            (should-not (string-match-p "A1a" (buffer-string)))
            (should (gethash '(root 0) mindmapper--collapsed))
            (should (gethash '(root 0 0) mindmapper--collapsed)))
        (kill-buffer view)))))

(ert-deftest mindmapper-map-toggle-all ()
  (with-temp-buffer
    (insert "Root\n  A\n    A1\n  B\n    B1\n")
    (let* ((source (current-buffer))
           (view (mindmapper--make-view-buffer source)))
      (unwind-protect
          (with-current-buffer view
            (mindmapper-toggle-all)
            (should (= 2 (hash-table-count mindmapper--collapsed)))
            (should-not (string-match-p "A1" (buffer-string)))
            (mindmapper-toggle-all)
            (should (= 0 (hash-table-count mindmapper--collapsed)))
            (should (string-match-p "A1" (buffer-string))))
        (kill-buffer view)))))

(ert-deftest mindmapper-map-expand-focuses-one-level ()
  "Opening a node shows its direct children and folds everything else."
  (with-temp-buffer
    (insert "Root\n  A\n    A1\n      A1a\n  B\n    B1\n")
    (let* ((source (current-buffer))
           (view (mindmapper--make-view-buffer source)))
      (unwind-protect
          (with-current-buffer view
            (goto-char (mindmapper--find-path '(root 0)))
            (mindmapper-toggle-node)          ; fold A
            (should (gethash '(root 0) mindmapper--collapsed))
            (goto-char (mindmapper--find-path '(root 0)))
            (mindmapper-toggle-node)          ; open A
            (should-not (gethash '(root 0) mindmapper--collapsed))
            (should (string-match-p "A1" (buffer-string)))
            (should-not (string-match-p "A1a" (buffer-string)))
            (should (gethash '(root 1) mindmapper--collapsed))
            (should-not (string-match-p "B1" (buffer-string)))
            (goto-char (mindmapper--find-path '(root 1)))
            (mindmapper-toggle-node)          ; open B
            (should (string-match-p "B1" (buffer-string)))
            (should-not (string-match-p "A1" (buffer-string))))
        (kill-buffer view)))))

(ert-deftest mindmapper-map-columns-change-shape ()
  (with-temp-buffer
    (insert "Root\n  A\n    A1\n  B\n    B1\n  C\n  D\n")
    (let* ((source (current-buffer))
           (view (mindmapper--make-view-buffer source)))
      (unwind-protect
          (with-current-buffer view
            (should (= 3 (mindmapper--column-count)))
            (mindmapper-more-columns)
            (should (= 4 (mindmapper--column-count)))
            (mindmapper-fewer-columns)
            (mindmapper-fewer-columns)
            (should (= 2 (mindmapper--column-count))))
        (kill-buffer view)))))

(ert-deftest mindmapper-node-alist-shows-full-paths ()
  (with-temp-buffer
    (insert "Root\n  A\n    A1\n  B\n")
    (let* ((source (current-buffer))
           (view (mindmapper--make-view-buffer source)))
      (unwind-protect
          (with-current-buffer view
            (let ((alist (mindmapper--node-alist)))
              (should (= 4 (length alist)))
              (should (equal '(root 0 0)
                             (append (cdr (assoc "Root › A › A1" alist)) nil)))
              (should (assoc "Root › B" alist))))
        (kill-buffer view)))))

(ert-deftest mindmapper-jump-to-node-focuses-target ()
  (with-temp-buffer
    (insert "Root\n  A\n    A1\n      A1a\n  B\n    B1\n")
    (let* ((source (current-buffer))
           (view (mindmapper--make-view-buffer source)))
      (unwind-protect
          (with-current-buffer view
            (should (eq (lookup-key mindmapper-map-mode-map "j")
                        #'mindmapper-jump-to-node))
            (mindmapper-toggle-all)          ; hide every branch
            (should-not (string-match-p "A1a" (buffer-string)))
            (cl-letf (((symbol-function 'imenu--completion-buffer)
                       (lambda (&rest _)
                         (cons "Root › A › A1" (vconcat '(root 0 0))))))
              (mindmapper-jump-to-node))
            (should (equal '(root 0 0) (mindmapper--path-at-point)))
            (should (string-match-p "A1a" (buffer-string)))
            (should-not (string-match-p "B1" (buffer-string))))
        (kill-buffer view)))))

(ert-deftest mindmapper-jump-uses-imenu-full-paths ()
  (with-temp-buffer
    (insert "Root\n  A\n    A1\n  B\n")
    (let* ((source (current-buffer))
           (view (mindmapper--make-view-buffer source)))
      (unwind-protect
          (with-current-buffer view
            (let (candidates)
              (cl-letf (((symbol-function 'completing-read)
                         (lambda (_prompt collection &rest _)
                           (setq candidates (all-completions "" collection))
                           "Root › A › A1")))
                (mindmapper-jump-to-node))
              (should (member "Root › A › A1" candidates))
              (should (member "Root › B" candidates))
              (should (equal '(root 0 0) (mindmapper--path-at-point)))))
        (kill-buffer view)))))

(ert-deftest mindmapper-dig-opens-one-generation ()
  (with-temp-buffer
    (insert "Root\n  A\n    A1\n      A1a\n    A2\n      A2a\n  B\n    B1\n")
    (let* ((source (current-buffer))
           (view (mindmapper--make-view-buffer source)))
      (unwind-protect
          (with-current-buffer view
            (should (eq (lookup-key mindmapper-map-mode-map "d")
                        #'mindmapper-dig-node))
            (goto-char (mindmapper--find-path '(root 0)))
            (mindmapper-toggle-node)      ; fold A
            (should-not (string-match-p "A1" (buffer-string)))
            (mindmapper-dig-node)         ; open A only
            (should (string-match-p "A1" (buffer-string)))
            (should (string-match-p "A2" (buffer-string)))
            (should-not (string-match-p "A1a" (buffer-string)))
            (should-not (string-match-p "A2a" (buffer-string)))
            (should (string-match-p "B1" (buffer-string)))
            (mindmapper-dig-node)         ; open A's children
            (should (string-match-p "A1a" (buffer-string)))
            (should (string-match-p "A2a" (buffer-string)))
            (mindmapper-dig-node)         ; nothing left
            (should (string-match-p "A1a" (buffer-string))))
        (kill-buffer view)))))

(ert-deftest mindmapper-width-keys-adjust-the-view ()
  (with-temp-buffer
    (insert "Root\n  A label that is definitely longer than thirty columns\n")
    (let* ((source (current-buffer))
           (view (mindmapper--make-view-buffer source)))
      (unwind-protect
          (with-current-buffer view
            (should (eq (lookup-key mindmapper-map-mode-map "+")
                        #'mindmapper-increase-width))
            (should (eq (lookup-key mindmapper-map-mode-map "-")
                        #'mindmapper-decrease-width))
            (should (eq (lookup-key mindmapper-map-mode-map ">")
                        #'mindmapper-more-columns))
            (mindmapper-increase-width)
            (should (= 40 mindmapper--label-width))
            (mindmapper-decrease-width)
            (should (= 30 mindmapper--label-width))
            (let ((mindmapper-width-increment 5))
              (mindmapper-increase-width))
            (should (= 35 mindmapper--label-width)))
        (kill-buffer view)))))

(ert-deftest mindmapper-width-override-wraps-rendering ()
  (with-temp-buffer
    (insert "Root\n  A label that is definitely longer than thirty columns\n")
    (let* ((source (current-buffer))
           (view (mindmapper--make-view-buffer source)))
      (unwind-protect
          (with-current-buffer view
            (setq-local mindmapper--label-width 10)
            (mindmapper--redraw '(root 0))
            (should (cl-every (lambda (line) (<= (length line) 10))
                              (split-string (buffer-string) "\n"))))
        (kill-buffer view)))))

(ert-deftest mindmapper-map-navigation ()
  (with-temp-buffer
    (insert "Root\n  A\n    A1\n    A2\n  B\n    B1\n  C\n")
    (let* ((source (current-buffer))
           (view (mindmapper--make-view-buffer source)))
      (unwind-protect
          (with-current-buffer view
            (should (eq (lookup-key mindmapper-map-mode-map "u")
                        #'mindmapper-up-to-parent))
            (should (eq (lookup-key mindmapper-map-mode-map (kbd "C-f"))
                        #'mindmapper-next-sibling))
            (should (eq (lookup-key mindmapper-map-mode-map (kbd "C-b"))
                        #'mindmapper-previous-sibling))
            (goto-char (mindmapper--find-path '(root 0)))
            (mindmapper-next-node)
            (should (equal '(root 0 0) (mindmapper--path-at-point)))
            (mindmapper-next-node)
            (should (equal '(root 0 1) (mindmapper--path-at-point)))
            (mindmapper-next-node)
            (should (equal '(root 1) (mindmapper--path-at-point)))
            (mindmapper-previous-node)
            (should (equal '(root 0 1) (mindmapper--path-at-point)))
            ;; u: the actual parent node.
            (goto-char (mindmapper--find-path '(root 0 0)))
            (mindmapper-up-to-parent)
            (should (equal '(root 0) (mindmapper--path-at-point)))
            (mindmapper-up-to-parent)
            (should (equal '(root) (mindmapper--path-at-point)))
            (should-error (mindmapper-up-to-parent) :type 'user-error)
            (goto-char (mindmapper--find-path '(root 0)))
            (mindmapper-next-sibling)
            (should (equal '(root 1) (mindmapper--path-at-point)))
            (mindmapper-previous-sibling)
            (should (equal '(root 0) (mindmapper--path-at-point)))
            (should-error (mindmapper-previous-sibling) :type 'user-error)
            ;; A folded branch hides its children from n/p.
            (mindmapper-toggle-node)
            (goto-char (mindmapper--find-path '(root 0)))
            (mindmapper-next-node)
            (should (equal '(root 1) (mindmapper--path-at-point))))
        (kill-buffer view)))))

(ert-deftest mindmapper-auto-expand-focuses-node-at-point ()
  (with-temp-buffer
    (insert "Root\n  A\n    A1\n      A1a\n  B\n    B1\n")
    (let* ((source (current-buffer))
           (view (mindmapper--make-view-buffer source)))
      (unwind-protect
          (with-current-buffer view
            (goto-char (mindmapper--find-path '(root 0 0)))
            (let ((mindmapper-auto-expand-node t))
              (mindmapper--auto-expand-at-point))
            (should (equal '(root 0 0) (mindmapper--path-at-point)))
            (should (string-match-p "A1a" (buffer-string)))
            (should-not (string-match-p "B1" (buffer-string)))
            (should (gethash '(root 1) mindmapper--collapsed)))
        (kill-buffer view)))))

(ert-deftest mindmapper-auto-expand-can-be-disabled ()
  (with-temp-buffer
    (insert "Root\n  A\n    A1\n      A1a\n  B\n    B1\n")
    (let* ((source (current-buffer))
           (view (mindmapper--make-view-buffer source)))
      (unwind-protect
          (with-current-buffer view
            (goto-char (mindmapper--find-path '(root 0 0)))
            (let ((mindmapper-auto-expand-node nil))
              (mindmapper--auto-expand-at-point))
            (should (string-match-p "B1" (buffer-string)))
            (should-not (gethash '(root 1) mindmapper--collapsed)))
        (kill-buffer view)))))

(ert-deftest mindmapper-search-restricts-to-parent-branch ()
  (with-temp-buffer
    (insert "Root\n  A\n    A1\n    A2\n  B\n    B1\n    B2\n")
    (let* ((source (current-buffer))
           (view (mindmapper--make-view-buffer source)))
      (unwind-protect
          (with-current-buffer view
            (should (eq (lookup-key mindmapper-map-mode-map (kbd "C-s"))
                        #'mindmapper-search))
            (should (equal '(root 0) (mindmapper--search-scope '(root 0 0))))
            (should (equal '(root 0) (mindmapper--search-scope '(root 0))))
            (should (equal '(root 1) (mindmapper--search-scope '(root 1 0))))
            (should (equal '(root) (mindmapper--search-scope '(root))))
            (let ((a1 (mindmapper--find-path '(root 0 0)))
                  (b1 (mindmapper--find-path '(root 1 0))))
              (should (mindmapper--search-accepts-p '(root 0) a1 (1+ a1)))
              (should-not (mindmapper--search-accepts-p '(root 0) b1 (1+ b1)))
              (should (mindmapper--search-accepts-p '(root) a1 (1+ a1))))
            (let (predicate)
              (goto-char (mindmapper--find-path '(root 0 0)))
              (cl-letf (((symbol-function 'isearch-forward)
                         (lambda ()
                           (setq predicate isearch-filter-predicate))))
                (mindmapper-search '(4)))
              (let ((a1 (mindmapper--find-path '(root 0 0)))
                    (b1 (mindmapper--find-path '(root 1 0))))
                (should (funcall predicate a1 (1+ a1)))
                (should-not (funcall predicate b1 (1+ b1)))))
            (let (predicate)
              (goto-char (mindmapper--find-path '(root 1 0)))
              (cl-letf (((symbol-function 'isearch-forward)
                         (lambda ()
                           (setq predicate isearch-filter-predicate))))
                (mindmapper-search '(4)))
              (let ((a1 (mindmapper--find-path '(root 0 0)))
                    (b1 (mindmapper--find-path '(root 1 0))))
                (should (funcall predicate b1 (1+ b1)))
                (should-not (funcall predicate a1 (1+ a1))))))
        (kill-buffer view)))))

(ert-deftest mindmapper-search-only-matches-node-text ()
  (with-temp-buffer
    (insert "Root\n  A\n    A1\n  B\n    B1\n")
    (let* ((source (current-buffer))
           (view (mindmapper--make-view-buffer source)))
      (unwind-protect
          (with-current-buffer view
            (let (predicate)
              (goto-char (mindmapper--find-path '(root 0 0)))
              (cl-letf (((symbol-function 'isearch-forward)
                         (lambda ()
                           (setq predicate isearch-filter-predicate))))
                (mindmapper-search nil))
              (let ((a1 (mindmapper--find-path '(root 0 0)))
                    (b1 (mindmapper--find-path '(root 1 0)))
                    (rule (1+ (string-match "─" (buffer-string))))
                    (header-space (1+ (string-match "  +" (buffer-string)))))
                (should (funcall predicate a1 (1+ a1)))
                (should (funcall predicate b1 (1+ b1)))
                (should rule)
                (should-not (funcall predicate rule (1+ rule)))
                (should header-space)
                (should-not (funcall predicate
                                      header-space (1+ header-space))))))
        (kill-buffer view)))))

(ert-deftest mindmapper-snap-point-to-nearest-node ()
  (with-temp-buffer
    (insert "Root\n  A\n    A1\n  B\n    B1\n")
    (let* ((source (current-buffer))
           (view (mindmapper--make-view-buffer source)))
      (unwind-protect
          (with-current-buffer view
            (should (memq #'mindmapper--snap-point-to-node
                          post-command-hook))
            (let* ((a1 (mindmapper--find-path '(root 0 0)))
                   (before (1- a1)))
              (goto-char before)
              (should-not (mindmapper--path-at-point))
              (mindmapper--snap-point-to-node)
              (should (equal '(root 0 0)
                             (mindmapper--path-at-point)))
              (should (= a1 (point)))
              (mindmapper--snap-point-to-node)
              (should (= a1 (point)))))
        (kill-buffer view)))))

(ert-deftest mindmapper-mark-toggle-shows-star ()
  (with-temp-buffer
    (insert "Root\n  A\n    A1\n  B\n")
    (let* ((source (current-buffer))
           (view (mindmapper--make-view-buffer source)))
      (unwind-protect
          (with-current-buffer view
            (should (eq (lookup-key mindmapper-map-mode-map "m")
                        #'mindmapper-toggle-mark))
            (goto-char (mindmapper--find-path '(root 0 0)))
            (mindmapper-toggle-mark)
            (should (gethash '(root 0 0) mindmapper--marked))
            (should (string-match-p "\\* A1" (buffer-string)))
            (mindmapper-toggle-mark)
            (should-not (gethash '(root 0 0) mindmapper--marked))
            (should-not (string-match-p "\\* A1" (buffer-string))))
        (kill-buffer view)))))

(ert-deftest mindmapper-mark-marks-subtree ()
  (with-temp-buffer
    (insert "Root\n  A\n    A1\n      A1a\n    A2\n  B\n")
    (let* ((source (current-buffer))
           (view (mindmapper--make-view-buffer source)))
      (unwind-protect
          (with-current-buffer view
            (goto-char (mindmapper--find-path '(root 0)))
            (mindmapper-toggle-mark)
            (should (= 4 (hash-table-count mindmapper--marked)))
            (should (gethash '(root 0 0 0) mindmapper--marked))
            (should (string-match-p "\\* A1" (buffer-string)))
            (should (string-match-p "\\* A1a" (buffer-string)))
            (should (string-match-p "\\* A2" (buffer-string)))
            (should-not (string-match-p "\\* B" (buffer-string)))
            (mindmapper-toggle-mark)
            (should (= 0 (hash-table-count mindmapper--marked)))
            (should-not (string-match-p "\\* A1" (buffer-string))))
        (kill-buffer view)))))

(ert-deftest mindmapper-move-marked-nodes-updates-file ()
  (let* ((dir (make-temp-file "mindmapper-move-" t))
         (file (expand-file-name "map.mindmap" dir))
         (source nil))
    (write-region "Root\n  A\n    A1\n    A2\n  B\n    B1\n  C\n"
                  nil file nil 'silent)
    (unwind-protect
        (progn
          (setq source (find-file-noselect file))
          (let ((view (mindmapper--make-view-buffer source)))
            (unwind-protect
                (with-current-buffer view
                  (goto-char (mindmapper--find-path '(root 0 0)))
                  (mindmapper-toggle-mark)
                  (goto-char (mindmapper--find-path '(root 1 0)))
                  (mindmapper-toggle-mark)
                  (let (seen)
                    (cl-letf (((symbol-function 'imenu--completion-buffer)
                               (lambda (alist _prompt)
                                 (setq seen alist)
                                 (cons "Root › C" (vconcat '(root 2))))))
                      (mindmapper-move-marked-nodes))
                    (should-not (assoc "Root › A › A1" seen))
                    (should-not (assoc "Root › B › B1" seen))
                    (should (assoc "Root › C" seen)))
                  (with-temp-buffer
                    (insert-file-contents file)
                    (should (equal "Root\n  A\n    A2\n  B\n  C\n    A1\n    B1\n"
                                   (buffer-string))))
                  (should-not mindmapper--marked)
                  (should (equal '(root 2) (mindmapper--path-at-point))))
              (kill-buffer view))))
      (when (buffer-live-p source)
        (kill-buffer source))
      (delete-directory dir t))))

(ert-deftest mindmapper-move-marked-subtree-reindents ()
  (let* ((dir (make-temp-file "mindmapper-move-sub-" t))
         (file (expand-file-name "map.mindmap" dir))
         (source nil))
    (write-region "Root\n  A\n    A1\n      A1a\n  B\n    B1\n"
                  nil file nil 'silent)
    (unwind-protect
        (progn
          (setq source (find-file-noselect file))
          (let ((view (mindmapper--make-view-buffer source)))
            (unwind-protect
                (with-current-buffer view
                  (mindmapper--set-detail file '("Root" "A" "A1")
                                          "A1 detail")
                  (puthash '("Root" "A" "A1") "A1 detail"
                           mindmapper--details)
                  (goto-char (mindmapper--find-path '(root 0)))
                  (mindmapper-toggle-mark)
                  (cl-letf (((symbol-function 'imenu--completion-buffer)
                             (lambda (&rest _)
                               (cons "Root › B" (vconcat '(root 1))))))
                    (mindmapper-move-marked-nodes))
                  (should (equal "A1 detail"
                                 (gethash '("Root" "B" "A" "A1")
                                          mindmapper--details)))
                  (with-temp-buffer
                    (insert-file-contents file)
                    (should (equal "Root\n  B\n    B1\n    A\n      A1\n        A1a\n"
                                   (buffer-string)))))
              (kill-buffer view))))
      (when (buffer-live-p source)
        (kill-buffer source))
      (delete-directory dir t))))

(ert-deftest mindmapper-markdown-to-tree ()
  (should
   (equal (mindmapper--markdown-to-tree
           "# One\nfirst paragraph\n## Two\n- bullet\n- second\n### Three\nbody\n```\nx = 1\n```\n")
          '(("One" ("first paragraph")
             ("Two" ("bullet") ("second")
              ("Three" ("body") ("Code" ("x = 1")))))))))

(ert-deftest mindmapper-code-nodes-show-c-marker ()
  (with-temp-buffer
    (insert "Root\n  Code\n    x = 1\n  Code: python\n    print(1)\n  Coder\n")
    (let* ((source (current-buffer))
           (view (mindmapper--make-view-buffer source)))
      (unwind-protect
          (with-current-buffer view
            (should (string-match-p "Code C" (buffer-string)))
            (should (string-match-p "Code: python C" (buffer-string)))
            (should-not (string-match-p "Coder C" (buffer-string))))
        (kill-buffer view)))))

(ert-deftest mindmapper-code-block-is-fontified ()
  (let* ((text (mindmapper-render-string
                "Root\n  Code: python\n    | def f(x):\n    |     return x + 1\n"
                nil 1))
         (def-face (get-text-property (string-match "def f" text) 'face text))
         (return-face (get-text-property (string-match "return x" text)
                                         'face text)))
    (should (mindmapper-test--face-contains-p
             def-face 'mindmapper-code-block))
    (should (mindmapper-test--face-contains-p
             def-face 'font-lock-keyword-face))
    (should (mindmapper-test--face-contains-p
             return-face 'mindmapper-code-block))
    (should (string-match-p "    return x \\+ 1" text))))

(ert-deftest mindmapper-markdown-code-fence-language ()
  (should
   (equal '(("Code: python" ("x = 1")))
          (mindmapper--markdown-to-tree "```python\nx = 1\n```\n"))))

(ert-deftest mindmapper-tag-node-and-jump ()
  (let* ((dir (make-temp-file "mindmapper-tags-" t))
         (file (expand-file-name "map.mindmap" dir))
         (source nil))
    (write-region "Root\n  A\n  B\n" nil file nil 'silent)
    (unwind-protect
        (progn
          (setq source (find-file-noselect file))
          (let ((view (mindmapper--make-view-buffer source)))
            (unwind-protect
                (with-current-buffer view
                  (should (eq (lookup-key mindmapper-map-mode-map "t")
                              #'mindmapper-tag-node))
                  (should (eq (lookup-key mindmapper-map-mode-map (kbd "M-g i"))
                              #'mindmapper-imenu-or-tag-jump))
                  (goto-char (mindmapper--find-path '(root 0)))
                  (mindmapper-tag-node "security")
                  (should (equal '("security")
                                 (gethash '("Root" "A") mindmapper--tags)))
                  (should (equal '("security")
                                 (gethash '("Root" "A")
                                          (mindmapper--read-tags file))))
                  ;; One match: jump straight there.
                  (cl-letf (((symbol-function 'completing-read)
                             (lambda (&rest _) "security")))
                    (mindmapper-tag-jump))
                  (should (equal '(root 0) (mindmapper--path-at-point)))
                  ;; Two matches: imenu picks the node.
                  (goto-char (mindmapper--find-path '(root 1)))
                  (mindmapper-tag-node "security")
                  (cl-letf (((symbol-function 'completing-read)
                             (lambda (&rest _) "security"))
                            ((symbol-function 'imenu--completion-buffer)
                             (lambda (&rest _)
                               (cons "Root › B" (vconcat '(root 1))))))
                    (mindmapper-tag-jump))
                  (should (equal '(root 1) (mindmapper--path-at-point))))
              (kill-buffer view))))
      (when (buffer-live-p source)
        (kill-buffer source))
      (delete-directory dir t))))

(ert-deftest mindmapper-imenu-restricts-to-subtree ()
  (with-temp-buffer
    (insert "Root\n  A\n    A1\n    A2\n  B\n    B1\n")
    (let* ((source (current-buffer))
           (view (mindmapper--make-view-buffer source)))
      (unwind-protect
          (with-current-buffer view
            (goto-char (mindmapper--find-path '(root 0)))
            (let (candidates)
              (cl-letf (((symbol-function 'imenu--completion-buffer)
                         (lambda (alist &rest _)
                           (setq candidates alist)
                           (cons "Root › A › A1"
                                 (vconcat '(root 0 0))))))
                (mindmapper-imenu-or-tag-jump '(4)))
              (should (= 3 (length candidates)))
              (should (cl-every
                       (lambda (entry)
                         (string-prefix-p "Root › A" (car entry)))
                       candidates))
              (should (equal '(root 0 0) (mindmapper--path-at-point)))))
        (kill-buffer view)))))

(ert-deftest mindmapper-tag-moves-with-rename ()
  (let* ((dir (make-temp-file "mindmapper-tags-rename-" t))
         (file (expand-file-name "map.mindmap" dir))
         (source nil))
    (write-region "Root\n  A\n" nil file nil 'silent)
    (unwind-protect
        (progn
          (setq source (find-file-noselect file))
          (let ((view (mindmapper--make-view-buffer source)))
            (unwind-protect
                (with-current-buffer view
                  (goto-char (mindmapper--find-path '(root 0)))
                  (mindmapper-tag-node "old")
                  (mindmapper-edit-node "Renamed")
                  (should (equal '("old")
                                 (gethash '("Root" "Renamed")
                                          mindmapper--tags)))
                  (should-not (gethash '("Root" "A") mindmapper--tags))
                  (should (equal '("old")
                                 (gethash '("Root" "Renamed")
                                          (mindmapper--read-tags file)))))
              (kill-buffer view))))
      (when (buffer-live-p source)
        (kill-buffer source))
      (delete-directory dir t))))

(ert-deftest mindmapper-mindmap-to-tree-formats ()
  (should (equal (mindmapper--mindmap-to-tree
                  "XSS\n  Injection\n    SQL\n  Access\n")
                 '(("XSS" ("Injection" ("SQL")) ("Access")))))
  (should (equal (mindmapper--mindmap-to-tree
                  "- XSS\n  - Injection\n")
                 '(("XSS" ("Injection")))))
  (should (equal (mindmapper--mindmap-to-tree
                  "```\nXSS\n  Injection\n```\n")
                 '(("XSS" ("Injection"))))))

(ert-deftest mindmapper-detail-survives-rename ()
  (let* ((dir (make-temp-file "mindmapper-detail-rename-" t))
         (file (expand-file-name "map.mindmap" dir))
         (source nil))
    (write-region "Root\n  A\n" nil file nil 'silent)
    (unwind-protect
        (progn
          (setq source (find-file-noselect file))
          (let ((view (mindmapper--make-view-buffer source)))
            (unwind-protect
                (with-current-buffer view
                  (mindmapper--set-detail file '("Root" "A") "Detail A")
                  (puthash '("Root" "A") "Detail A" mindmapper--details)
                  (mindmapper--redraw '(root 0))
                  (goto-char (mindmapper--find-path '(root 0)))
                  (mindmapper-edit-node "Renamed")
                  (should (equal "Detail A"
                                 (gethash '("Root" "Renamed")
                                          mindmapper--details)))
                  (should-not (gethash '("Root" "A")
                                       mindmapper--details))
                  (should (string-match-p "Renamed D" (buffer-string)))
                  (let ((table (mindmapper--read-details file)))
                    (should (equal "Detail A"
                                   (gethash '("Root" "Renamed") table)))
                    (should-not (gethash '("Root" "A") table))))
              (kill-buffer view))))
      (when (buffer-live-p source)
        (kill-buffer source))
      (delete-directory dir t))))

(ert-deftest mindmapper-detail-marker-viewer-and-persistence ()
  (let* ((dir (make-temp-file "mindmapper-detail-" t))
         (file (expand-file-name "map.mindmap" dir))
         (source nil)
         (detail-buffer "*Mindmap Detail: Root › A*"))
    (write-region "Root\n  A\n    A1\n" nil file nil 'silent)
    (unwind-protect
        (progn
          (setq source (find-file-noselect file))
          (let ((view (mindmapper--make-view-buffer source)))
            (unwind-protect
                (with-current-buffer view
                  (should (eq (lookup-key mindmapper-map-mode-map "o")
                              #'mindmapper-show-detail))
                  (mindmapper--set-detail file '("Root" "A")
                                          "Stored detail text.")
                  (should (equal "Stored detail text."
                                 (gethash '("Root" "A")
                                          (mindmapper--read-details file))))
                  (puthash '("Root" "A") "Stored detail text."
                           mindmapper--details)
                  (mindmapper--redraw '(root 0))
                  (should (string-match-p "A D" (buffer-string)))
                  (goto-char (mindmapper--find-path '(root 0)))
                  (should (eq mindmapper-detail-display 'popup))
                  (require 'mindmapper-agent)
                  (let (called)
                    (cl-letf (((symbol-function 'mindmapper-agent--show-answer)
                               (lambda (text title &rest _)
                                 (setq called (list text title)))))
                      (mindmapper-show-detail))
                    (should (equal "Stored detail text." (car called)))
                    (should (string-match-p "detail" (cadr called))))
                  (let ((mindmapper-detail-display 'buffer))
                    (mindmapper-show-detail))
                  (with-current-buffer detail-buffer
                    (should (string-match-p "Stored detail text"
                                            (buffer-string)))))
              (kill-buffer view)))
          ;; A fresh view loads the sidecar and shows the marker.
          (let ((view (mindmapper--make-view-buffer source)))
            (unwind-protect
                (with-current-buffer view
                  (should (string-match-p "A D" (buffer-string))))
              (kill-buffer view))))
      (when (get-buffer detail-buffer)
        (kill-buffer detail-buffer))
      (when (buffer-live-p source)
        (kill-buffer source))
      (delete-directory dir t))))

(ert-deftest mindmapper-save-writes-source-from-view ()
  (let* ((dir (make-temp-file "mindmapper-save-" t))
         (file (expand-file-name "map.mindmap" dir))
         (source nil))
    (write-region "Root\n  A\n" nil file nil 'silent)
    (unwind-protect
        (progn
          (setq source (find-file-noselect file))
          (let ((view (mindmapper--make-view-buffer source)))
            (unwind-protect
                (progn
                  (with-current-buffer source
                    (goto-char (point-max))
                    (insert "  B\n"))
                  (with-current-buffer view
                    (should (eq (lookup-key mindmapper-map-mode-map
                                            (kbd "C-x C-s"))
                                #'mindmapper-save))
                    (mindmapper-save)
                    (should (string-match-p "B" (buffer-string)))))
              (kill-buffer view))))
      (when (buffer-live-p source)
        (kill-buffer source))
      (delete-directory dir t))))

(ert-deftest mindmapper-add-node-inserts-child ()
  (let* ((dir (make-temp-file "mindmapper-add-" t))
         (file (expand-file-name "map.mindmap" dir))
         (source nil))
    (write-region "Root\n  A\n    A1\n  B\n" nil file nil 'silent)
    (unwind-protect
        (progn
          (setq source (find-file-noselect file))
          (let ((view (mindmapper--make-view-buffer source)))
            (unwind-protect
                (with-current-buffer view
                  (goto-char (mindmapper--find-path '(root 0 0)))
                  (cl-letf (((symbol-function 'read-string)
                             (lambda (&rest _) "New child")))
                    (mindmapper-add-node))
                  (with-temp-buffer
                    (insert-file-contents file)
                    (should (equal "Root\n  A\n    A1\n  B\n  New child\n"
                                   (buffer-string))))
                  (should (equal '(root 2) (mindmapper--path-at-point))))
              (kill-buffer view))))
      (when (buffer-live-p source)
        (kill-buffer source))
      (delete-directory dir t))))

(ert-deftest mindmapper-add-child-node-inserts-under-point ()
  (let* ((dir (make-temp-file "mindmapper-add-c-" t))
         (file (expand-file-name "map.mindmap" dir))
         (source nil))
    (write-region "Root\n  A\n    A1\n  B\n" nil file nil 'silent)
    (unwind-protect
        (progn
          (setq source (find-file-noselect file))
          (let ((view (mindmapper--make-view-buffer source)))
            (unwind-protect
                (with-current-buffer view
                  (should (eq (lookup-key mindmapper-map-mode-map "c")
                              #'mindmapper-add-child-node))
                  (goto-char (mindmapper--find-path '(root 0 0)))
                  (mindmapper-add-child-node "Child")
                  (with-temp-buffer
                    (insert-file-contents file)
                    (should (equal "Root\n  A\n    A1\n      Child\n  B\n"
                                   (buffer-string))))
                  (should (equal '(root 0 0 0) (mindmapper--path-at-point))))
              (kill-buffer view))))
      (when (buffer-live-p source)
        (kill-buffer source))
      (delete-directory dir t))))

(ert-deftest mindmapper-code-edit-finish-collects-text ()
  (with-temp-buffer
    (insert "def f():\n    return 1\n")
    (mindmapper-code-edit-mode)
    (cl-letf (((symbol-function 'exit-recursive-edit) #'ignore))
      (mindmapper-code-edit-finish))
    (should (equal "def f():\n    return 1"
                   mindmapper-code-edit--result))))

(ert-deftest mindmapper-add-code-block-as-top-level ()
  (let* ((dir (make-temp-file "mindmapper-add-code-" t))
         (file (expand-file-name "map.mindmap" dir))
         (source nil))
    (write-region "Root\n  A\n" nil file nil 'silent)
    (unwind-protect
        (progn
          (setq source (find-file-noselect file))
          (let ((view (mindmapper--make-view-buffer source)))
            (unwind-protect
                (with-current-buffer view
                  (cl-letf (((symbol-function 'read-string)
                             (lambda (&rest _) "Function"))
                            ((symbol-function 'completing-read)
                             (lambda (&rest _) "python"))
                            ((symbol-function 'mindmapper--read-code-block)
                             (lambda (&rest _)
                               "def f(x):\n    return x + 1")))
                    (mindmapper-add-node '(4)))
                  (with-temp-buffer
                    (insert-file-contents file)
                    (should (equal "Root\n  A\n  Function\n"
                                   (buffer-string))))
                  (should (equal '(root 1) (mindmapper--path-at-point)))
                  (should (string-match-p "Function C" (buffer-string)))
                  (should-not (string-match-p "def f" (buffer-string)))
                  (let ((entry (gethash '("Root" "Function")
                                        (mindmapper--read-code-blocks file))))
                    (should (equal "python" (plist-get entry :language)))
                    (should (equal "def f(x):\n    return x + 1"
                                   (plist-get entry :text)))))
              (kill-buffer view))))
      (when (buffer-live-p source)
        (kill-buffer source))
      (delete-directory dir t))))

(ert-deftest mindmapper-add-child-code-block ()
  (let* ((dir (make-temp-file "mindmapper-add-child-code-" t))
         (file (expand-file-name "map.mindmap" dir))
         (source nil))
    (write-region "Root\n  A\n    A1\n  B\n" nil file nil 'silent)
    (unwind-protect
        (progn
          (setq source (find-file-noselect file))
          (let ((view (mindmapper--make-view-buffer source)))
            (unwind-protect
                (with-current-buffer view
                  (goto-char (mindmapper--find-path '(root 0)))
                  (cl-letf (((symbol-function 'read-string)
                             (lambda (&rest _) "Shell snippet"))
                            ((symbol-function 'completing-read)
                             (lambda (&rest _) "bash"))
                            ((symbol-function 'mindmapper--read-code-block)
                             (lambda (&rest _)
                               "echo hi\n  echo there")))
                    (mindmapper-add-child-node '(4)))
                  (with-temp-buffer
                    (insert-file-contents file)
                    (should (equal
                             "Root\n  A\n    A1\n    Shell snippet\n  B\n"
                             (buffer-string))))
                  (should (equal '(root 0 1) (mindmapper--path-at-point)))
                  (should (string-match-p "Shell snippet C" (buffer-string)))
                  (should-not (string-match-p "echo hi" (buffer-string)))
                  (let ((entry (gethash '("Root" "A" "Shell snippet")
                                        (mindmapper--read-code-blocks file))))
                    (should (equal "bash" (plist-get entry :language)))
                    (should (equal "echo hi\n  echo there"
                                   (plist-get entry :text)))))
              (kill-buffer view))))
      (when (buffer-live-p source)
        (kill-buffer source))
      (delete-directory dir t))))

(ert-deftest mindmapper-code-block-prompts-default-empty ()
  (cl-letf (((symbol-function 'read-string) (lambda (&rest _) ""))
            ((symbol-function 'completing-read) (lambda (&rest _) "")))
    (should (equal "Code" (mindmapper--read-code-block-name)))
    (should (equal "text" (mindmapper--read-code-language)))))

(ert-deftest mindmapper-code-block-hover-uses-delay ()
  (should (= 2 mindmapper-code-block-hover-delay))
  (let* ((dir (make-temp-file "mindmapper-code-hover-delay-" t))
         (file (expand-file-name "map.mindmap" dir))
         (source nil)
         (view nil)
         (scheduled nil))
    (write-region "Root\n  Example\n" nil file nil 'silent)
    (mindmapper--set-code-block file '("Root" "Example") "text" "line")
    (unwind-protect
        (progn
          (setq source (find-file-noselect file))
          (setq view (mindmapper--make-view-buffer source))
          (with-current-buffer view
            (set-window-buffer (selected-window) view)
            (cl-letf (((symbol-function 'run-at-time)
                       (lambda (delay _repeat _function &rest args)
                         (setq scheduled (cons delay args))
                         nil)))
              (mindmapper--code-block-help-echo
               (selected-window) view (mindmapper--find-path '(root 0))))
            (should (equal 2 (car scheduled)))
            (should (equal '(root 0) (car (cdr (cdr scheduled)))))))
      (mindmapper--code-block-hover-cancel t)
      (when (buffer-live-p view)
        (kill-buffer view))
      (when (buffer-live-p source)
        (kill-buffer source))
      (delete-directory dir t))))

(ert-deftest mindmapper-code-block-hover-shows-hidden-code ()
  (require 'mindmapper-agent)
  (let* ((dir (make-temp-file "mindmapper-code-hover-" t))
         (file (expand-file-name "map.mindmap" dir))
         (source nil)
         (view nil)
         (shown nil))
    (write-region "Root\n  Example\n" nil file nil 'silent)
    (mindmapper--set-code-block file '("Root" "Example") "python"
                                "def f():\n    return 1")
    (unwind-protect
        (progn
          (setq source (find-file-noselect file))
          (setq view (mindmapper--make-view-buffer source))
          (with-current-buffer view
            (set-window-buffer (selected-window) view)
            (should (string-match-p "Example C" (buffer-string)))
            (should-not (string-match-p "def f" (buffer-string)))
            (cl-letf (((symbol-function 'mindmapper-agent--show-answer)
                       (lambda (text title &rest _)
                         (setq shown (cons text title)))))
              (mindmapper--code-block-hover-show
               (selected-window) '(root 0)))
            (should shown)
            (should (string-match-p "Example — python code" (cdr shown)))
            (should (string-match-p "def f" (car shown)))
            (let ((face (get-text-property
                         (string-match "def f" (car shown))
                         'face (car shown))))
              (should (mindmapper-test--face-contains-p
                       face 'mindmapper-code-block)))))
      (setq mindmapper--code-block-hover-popup nil)
      (mindmapper--code-block-hover-cancel t)
      (when (buffer-live-p view)
        (kill-buffer view))
      (when (buffer-live-p source)
        (kill-buffer source))
      (delete-directory dir t))))

(ert-deftest mindmapper-show-detail-on-code-block-shows-code ()
  (require 'mindmapper-agent)
  (let* ((dir (make-temp-file "mindmapper-code-o-" t))
         (file (expand-file-name "map.mindmap" dir))
         (source nil)
         (view nil)
         (shown nil))
    (write-region "Root\n  Example\n" nil file nil 'silent)
    (mindmapper--set-code-block file '("Root" "Example") "python"
                                "def f():\n    return 1")
    (unwind-protect
        (progn
          (setq source (find-file-noselect file))
          (setq view (mindmapper--make-view-buffer source))
          (with-current-buffer view
            (goto-char (mindmapper--find-path '(root 0)))
            (setq mindmapper--code-block-hover-popup nil)
            (cl-letf (((symbol-function 'mindmapper-agent--show-answer)
                       (lambda (text title &rest _)
                         (setq shown (cons text title)))))
              (mindmapper-show-detail))
            (should shown)
            (should (string-match-p "Example — python code" (cdr shown)))
            (should (string-match-p "def f" (car shown)))
            (should-not mindmapper--code-block-hover-popup)))
      (when (buffer-live-p view)
        (kill-buffer view))
      (when (buffer-live-p source)
        (kill-buffer source))
      (delete-directory dir t))))

(ert-deftest mindmapper-code-block-survives-rename ()
  (let* ((dir (make-temp-file "mindmapper-code-rename-" t))
         (file (expand-file-name "map.mindmap" dir))
         (source nil)
         (view nil))
    (write-region "Root\n  A\n" nil file nil 'silent)
    (mindmapper--set-code-block file '("Root" "A") "python" "x = 1")
    (unwind-protect
        (progn
          (setq source (find-file-noselect file))
          (setq view (mindmapper--make-view-buffer source))
          (with-current-buffer view
            (goto-char (mindmapper--find-path '(root 0)))
            (mindmapper-edit-node "Renamed")
            (should (string-match-p "Renamed C" (buffer-string))))
          (let ((table (mindmapper--read-code-blocks file)))
            (should (equal "python"
                           (plist-get (gethash '("Root" "Renamed") table)
                                      :language)))
            (should-not (gethash '("Root" "A") table))))
      (when (buffer-live-p view)
        (kill-buffer view))
      (when (buffer-live-p source)
        (kill-buffer source))
      (delete-directory dir t))))

(ert-deftest mindmapper-code-block-removed-with-node ()
  (let* ((dir (make-temp-file "mindmapper-code-delete-" t))
         (file (expand-file-name "map.mindmap" dir))
         (source nil)
         (view nil))
    (write-region "Root\n  A\n  B\n" nil file nil 'silent)
    (mindmapper--set-code-block file '("Root" "A") "python" "x = 1")
    (unwind-protect
        (progn
          (setq source (find-file-noselect file))
          (setq view (mindmapper--make-view-buffer source))
          (with-current-buffer view
            (goto-char (mindmapper--find-path '(root 0)))
            (let ((mindmapper-delete-confirm nil))
              (mindmapper-delete-node))
            (should (= 0 (hash-table-count
                          (mindmapper--read-code-blocks file))))))
      (when (buffer-live-p view)
        (kill-buffer view))
      (when (buffer-live-p source)
        (kill-buffer source))
      (delete-directory dir t))))

(ert-deftest mindmapper-add-sibling-node-inserts-after-subtree ()
  (let* ((dir (make-temp-file "mindmapper-add-s-" t))
         (file (expand-file-name "map.mindmap" dir))
         (source nil))
    (write-region "Root\n  A\n    A1\n  B\n" nil file nil 'silent)
    (unwind-protect
        (progn
          (setq source (find-file-noselect file))
          (let ((view (mindmapper--make-view-buffer source)))
            (unwind-protect
                (with-current-buffer view
                  (goto-char (mindmapper--find-path '(root 0)))
                  (mindmapper-add-sibling-node "Sibling")
                  (with-temp-buffer
                    (insert-file-contents file)
                    (should (equal "Root\n  A\n    A1\n  Sibling\n  B\n"
                                   (buffer-string))))
                  (should (equal '(root 1) (mindmapper--path-at-point))))
              (kill-buffer view))))
      (when (buffer-live-p source)
        (kill-buffer source))
      (delete-directory dir t))))

(ert-deftest mindmapper-edit-node-renames-in-place ()
  (let* ((dir (make-temp-file "mindmapper-edit-" t))
         (file (expand-file-name "map.mindmap" dir))
         (source nil))
    (write-region "Root\n  A\n    A1\n      A1a\n  B\n"
                  nil file nil 'silent)
    (unwind-protect
        (progn
          (setq source (find-file-noselect file))
          (let ((view (mindmapper--make-view-buffer source)))
            (unwind-protect
                (with-current-buffer view
                  (goto-char (mindmapper--find-path '(root 0 0)))
                  (mindmapper-edit-node "A1 renamed")
                  (with-temp-buffer
                    (insert-file-contents file)
                    (should (equal "Root\n  A\n    A1 renamed\n      A1a\n  B\n"
                                   (buffer-string))))
                  (should (equal '(root 0 0) (mindmapper--path-at-point))))
              (kill-buffer view))))
      (when (buffer-live-p source)
        (kill-buffer source))
      (delete-directory dir t))))

(ert-deftest mindmapper-rename-processing-node-keeps-face ()
  "Renaming the node being processed keeps the processing face."
  (let* ((dir (make-temp-file "mindmapper-processing-rename-" t))
         (file (expand-file-name "map.mindmap" dir))
         (source nil))
    (write-region "Root\n  A\n    A1\n  B\n" nil file nil 'silent)
    (unwind-protect
        (progn
          (setq source (find-file-noselect file))
          (let ((view (mindmapper--make-view-buffer source)))
            (unwind-protect
                (with-current-buffer view
                  (setq-local mindmapper--processing-label "A1")
                  (goto-char (mindmapper--find-path '(root 0 0)))
                  (mindmapper-edit-node "A1 renamed")
                  (should (equal "A1 renamed"
                                 mindmapper--processing-label))
                  (let* ((text (buffer-substring (point-min) (point-max)))
                         (pos (string-match "A1 renamed" text))
                         (face (get-text-property pos 'face text)))
                    (should (memq 'mindmapper-processing
                                  (if (listp face) face (list face))))))
              (kill-buffer view))))
      (when (buffer-live-p source)
        (kill-buffer source))
      (delete-directory dir t))))

(ert-deftest mindmapper-delete-node-updates-file ()
  (let* ((dir (make-temp-file "mindmapper-delete-" t))
         (file (expand-file-name "map.mindmap" dir))
         (source nil))
    (write-region "Root\n  A\n    A1\n      A1x\n    A2\n  B\n    B1\n"
                  nil file nil 'silent)
    (unwind-protect
        (progn
          (setq source (find-file-noselect file))
          (let ((view (mindmapper--make-view-buffer source)))
            (unwind-protect
                (with-current-buffer view
                  (should (eq (lookup-key mindmapper-map-mode-map "x")
                              #'mindmapper-delete-node))
                  (should-not (eq (lookup-key mindmapper-map-mode-map "d")
                                  #'mindmapper-delete-node))
                  (let ((mindmapper-delete-confirm nil))
                    (goto-char (mindmapper--find-path '(root 0 0)))
                    (mindmapper-delete-node))
                  (with-temp-buffer
                    (insert-file-contents file)
                    (should (string-match-p "  A\n" (buffer-string)))
                    (should-not (string-match-p "A1" (buffer-string)))
                    (should (string-match-p "A2" (buffer-string)))
                    (should (string-match-p "B1" (buffer-string))))
                  (should (equal '(root 0) (mindmapper--path-at-point)))
                  (should-not (ignore-errors
                                (mindmapper--path-for-labels
                                 '("Root" "A" "A1"))))
                  (goto-char (mindmapper--find-path '(root)))
                  (should-error (mindmapper-delete-node) :type 'user-error))
              (kill-buffer view))))
      (when (buffer-live-p source)
        (kill-buffer source))
      (delete-directory dir t))))

(ert-deftest mindmapper-bookmark-node-toggles-and-persists ()
  (let* ((dir (make-temp-file "mindmapper-bookmark-" t))
         (file (expand-file-name "map.mindmap" dir))
         (source nil))
    (write-region "Root\n  A\n  B\n" nil file nil 'silent)
    (unwind-protect
        (progn
          (setq source (find-file-noselect file))
          (let ((view (mindmapper--make-view-buffer source)))
            (unwind-protect
                (with-current-buffer view
                  (should (eq (lookup-key mindmapper-map-mode-map "b")
                              #'mindmapper-bookmark-node))
                  (should (eq (keymap-lookup mindmapper-map-mode-map "M-g b")
                              #'mindmapper-bookmark-jump))
                  (goto-char (mindmapper--find-path '(root 0)))
                  (mindmapper-bookmark-node)
                  (should (gethash '("Root" "A") mindmapper--bookmarks))
                  (should (gethash '("Root" "A")
                                   (mindmapper--read-bookmarks file)))
                  (let ((face (get-text-property
                               (mindmapper--find-path '(root 0)) 'face)))
                    (should (memq 'mindmapper-bookmark
                                  (if (listp face) face (list face)))))
                  (mindmapper-bookmark-node)
                  (should-not (gethash '("Root" "A") mindmapper--bookmarks))
                  (should (= 0 (hash-table-count
                                (mindmapper--read-bookmarks file)))))
              (kill-buffer view))))
      (when (buffer-live-p source)
        (kill-buffer source))
      (delete-directory dir t))))

(ert-deftest mindmapper-bookmark-jump-and-prefix ()
  (let* ((dir (make-temp-file "mindmapper-bookmark-jump-" t))
         (file (expand-file-name "map.mindmap" dir))
         (source nil))
    (write-region "Root\n  A\n  B\n" nil file nil 'silent)
    (unwind-protect
        (progn
          (setq source (find-file-noselect file))
          (let ((view (mindmapper--make-view-buffer source)))
            (unwind-protect
                (with-current-buffer view
                  (goto-char (mindmapper--find-path '(root 0)))
                  (mindmapper-bookmark-node)
                  (goto-char (mindmapper--find-path '(root)))
                  (mindmapper-imenu-or-tag-jump '(16))
                  (should (equal '(root 0) (mindmapper--path-at-point))))
              (kill-buffer view))))
      (when (buffer-live-p source)
        (kill-buffer source))
      (delete-directory dir t))))

(ert-deftest mindmapper-bookmark-jump-prefix-restricts-to-branch ()
  (let* ((dir (make-temp-file "mindmapper-bookmark-branch-" t))
         (file (expand-file-name "map.mindmap" dir))
         (source nil))
    (write-region
     "Root\n  bgp\n    a\n      b\n    c\n  ospf\n    d\n  no-bm\n    e\n"
     nil file nil 'silent)
    (unwind-protect
        (progn
          (setq source (find-file-noselect file))
          (let ((view (mindmapper--make-view-buffer source)))
            (unwind-protect
                (with-current-buffer view
                  (dolist (path '((root 0 0 0) (root 1 0)))
                    (goto-char (mindmapper--find-path path))
                    (mindmapper-bookmark-node))
                  (goto-char (mindmapper--find-path '(root 0 0)))
                  (mindmapper-bookmark-jump '(4))
                  (should (equal '(root 0 0 0)
                                 (mindmapper--path-at-point)))
                  (mindmapper--focus-path '(root 1 0))
                  (mindmapper--redraw '(root 1 0))
                  (goto-char (mindmapper--find-path '(root 1 0)))
                  (mindmapper-bookmark-jump '(4))
                  (should (equal '(root 1 0)
                                 (mindmapper--path-at-point)))
                  (mindmapper--focus-path '(root 2 0))
                  (mindmapper--redraw '(root 2 0))
                  (goto-char (mindmapper--find-path '(root 2 0)))
                  (should-error (mindmapper-bookmark-jump '(4))
                                :type 'user-error))
              (kill-buffer view))))
      (when (buffer-live-p source)
        (kill-buffer source))
      (delete-directory dir t))))

(ert-deftest mindmapper-render-processing-face ()
  (let* ((mindmapper--processing-label "A")
         (text (mindmapper-render-string "Root\n  A\n" nil 1))
         (face (get-text-property (string-match "A" text) 'face text)))
    (should (memq 'mindmapper-processing
                  (if (listp face) face (list face))))))

(provide 'mindmapper-test)
;;; mindmapper-test.el ends here
