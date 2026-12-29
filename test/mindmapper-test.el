;;; mindmapper-test.el --- Tests for mindmapper  -*- lexical-binding: t; -*-

;;; Commentary:

;; Run with:  make test

;;; Code:

(require 'ert)
(require 'mindmapper)

(defun mindmapper-test--write-org (file text)
  "Write indented fixture TEXT as an Org map to FILE."
  (write-region (mindmapper-test--org-map text) nil file nil 'silent))

(defun mindmapper-test--make-view (source)
  "Open an horizontal view for SOURCE showing the whole map."
  (let ((mindmapper-view-auto-expand-child nil))
    (mindmapper-view source t)))

(defun mindmapper-test--org-map (text)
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
                                      (format ":ID: test-%d" counter)
                                      ":END:")))
              (setq counter (1+ counter)))
            (push indent stack)))))
    (concat (mapconcat #'identity out "\n") "\n")))

(defmacro mindmapper-test-with-view (text &rest body)
  "Visit TEXT in a temp Org file, open its view, and evaluate BODY.
BODY runs in the view buffer; `file', `source' and `view' are bound."
  (declare (indent 1))
  `(let* ((dir (make-temp-file "mindmapper-test-" t))
          (file (expand-file-name "map.org" dir))
          (source nil)
          (view nil))
     (write-region (mindmapper-test--org-map ,text) nil file nil 'silent)
     (unwind-protect
         (progn
           (setq source (find-file-noselect file)
                 view (mindmapper-test--make-view source))
           (with-current-buffer view
             (setq mindmapper-view--focus-canonical nil)
             (clrhash mindmapper--collapsed)
             (mindmapper-view--redraw mindmapper-view--active)
             ,@body))
       (when (buffer-live-p view) (kill-buffer view))
       (when (buffer-live-p source) (kill-buffer source))
       (delete-directory dir t))))

;;; Parsing

(ert-deftest mindmapper-parse-rejects-indented-format ()
  (should-error
   (mindmapper-parse-string "Root\n  Child\n")
   :type 'user-error))

(ert-deftest mindmapper-wrap-text-splits-at-spaces ()
  (should (equal '("one two" "three four")
                 (mindmapper--wrap-text "one two three four" 10)))
  (should (equal '("abcd" "efgh")
                 (mindmapper--wrap-text "abcdefgh" 4)))
  (should (equal '("short") (mindmapper--wrap-text "short" 30)))
  (should (equal '("short") (mindmapper--wrap-text "short" nil))))


;;; The example maps


(ert-deftest mindmapper-node-alist-shows-full-paths ()
  (mindmapper-test-with-view "Root\n  A\n    A1\n  B\n"
    (let ((alist (mindmapper--node-alist)))
      (should (= 4 (length alist)))
      (should (equal '(root 0 0)
                     (append (cdr (assoc "Root › A › A1" alist)) nil)))
      (should (assoc "Root › B" alist)))))


(ert-deftest mindmapper-jump-uses-imenu-full-paths ()
  (mindmapper-test-with-view "Root\n  A\n    A1\n  B\n"
    (let (candidates)
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (_prompt collection &rest _)
                   (setq candidates (all-completions "" collection))
                   "A1 ‹ A ‹ Root")))
        (mindmapper-view-imenu))
      (should (member "A1 ‹ A ‹ Root" candidates))
      (should (member "B ‹ Root" candidates))
      (should (equal '(root 0 0) (mindmapper--path-at-point))))))

(ert-deftest mindmapper-jump-cache-is-built-and-used ()
  (mindmapper-test-with-view "Root\n  A\n    A1\n  B\n"
    (should (timerp mindmapper--jump-cache-timer))
    (let ((entries (mindmapper--jump-index)))
      (should (= 4 (length entries)))
      (should (assoc "A1 ‹ A ‹ Root" entries)))
    ;; A jump must use the cache, not rebuild the alist.
    (cl-letf (((symbol-function 'mindmapper--node-alist)
               (lambda (&rest _) (error "uncached index used")))
              ((symbol-function 'completing-read)
               (lambda (&rest _) "A1 ‹ A ‹ Root")))
      (mindmapper-view-imenu))
    (should (equal '(root 0 0) (mindmapper--path-at-point)))))

(ert-deftest mindmapper-jump-cache-invalidates-on-rename ()
  (let* ((dir (make-temp-file "mindmapper-jump-cache-rename-" t))
         (file (expand-file-name "map.org" dir))
         (source nil))
    (mindmapper-test--write-org file "Root\n  A\n  B\n")
    (unwind-protect
        (progn
          (setq source (find-file-noselect file))
          (let ((view (mindmapper-test--make-view source)))
            (unwind-protect
                (with-current-buffer view
                  (mindmapper--jump-index)
                  (should mindmapper--jump-cache)
                  (goto-char (mindmapper--find-path '(root 0)))
                  (mindmapper-view-rename-node "Renamed")
                  (should-not mindmapper--jump-cache)
                  (should (assoc "Renamed ‹ Root" (mindmapper--jump-index)))
                  (should-not (assoc "A ‹ Root" mindmapper--jump-cache)))
              (kill-buffer view))))
      (when (buffer-live-p source)
        (kill-buffer source))
      (delete-directory dir t))))

(ert-deftest mindmapper-jump-cache-holds-tags ()
  (let* ((dir (make-temp-file "mindmapper-jump-tags-cache-" t))
         (file (expand-file-name "map.org" dir))
         (source nil))
    (mindmapper-test--write-org file "Root\n  A :security:\n")
    (unwind-protect
        (progn
          (setq source (find-file-noselect file))
          (let ((view (mindmapper-test--make-view source)))
            (unwind-protect
                (with-current-buffer view
                  (mindmapper--jump-index)
                  (should (equal '("security")
                                 (gethash "A ‹ Root"
                                          mindmapper--jump-cache-tag-map)))
                  (should (member "security"
                                  mindmapper--jump-cache-all-tags)))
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


(ert-deftest mindmapper-markdown-code-fence-language ()
  (should
   (equal '(("Code: python" ("x = 1")))
          (mindmapper--markdown-to-tree "```python\nx = 1\n```\n"))))


(ert-deftest mindmapper-tag-moves-with-rename ()
  (let* ((dir (make-temp-file "mindmapper-tags-rename-" t))
         (file (expand-file-name "map.org" dir))
         (source nil))
    (mindmapper-test--write-org file "Root\n  A\n")
    (unwind-protect
        (progn
          (setq source (find-file-noselect file))
          (let ((view (mindmapper-test--make-view source)))
            (unwind-protect
                (with-current-buffer view
                  (goto-char (mindmapper--find-path '(root 0)))
                  (mindmapper-tag-node "old")
                  (mindmapper-view-rename-node "Renamed")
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

(ert-deftest mindmapper-detail-survives-rename ()
  (let* ((dir (make-temp-file "mindmapper-detail-rename-" t))
         (file (expand-file-name "map.org" dir))
         (source nil))
    (mindmapper-test--write-org file "Root\n  A\n")
    (unwind-protect
        (progn
          (setq source (find-file-noselect file))
          (let ((view (mindmapper-test--make-view source)))
            (unwind-protect
                (with-current-buffer view
                  (mindmapper--set-detail file '("Root" "A") "Detail A")
                  (puthash '("Root" "A") "Detail A" mindmapper--details)
                  (mindmapper-view--redraw '(root 0))
                  (goto-char (mindmapper--find-path '(root 0)))
                  (mindmapper-view-rename-node "Renamed")
                  (should (equal "Detail A"
                                 (gethash '("Root" "Renamed")
                                          mindmapper--details)))
                  (should-not (gethash '("Root" "A")
                                       mindmapper--details))
                  (should (string-match-p "Renamed" (buffer-string)))
                  (should (string-match-p "Detail A" (buffer-string)))
                  (let ((table (mindmapper--read-details file)))
                    (should (equal "Detail A"
                                   (gethash '("Root" "Renamed") table)))
                    (should-not (gethash '("Root" "A") table))))
              (kill-buffer view))))
      (when (buffer-live-p source)
        (kill-buffer source))
      (delete-directory dir t))))


(ert-deftest mindmapper-edit-detail-command ()
  (let* ((dir (make-temp-file "mindmapper-edit-detail-" t))
         (file (expand-file-name "map.org" dir))
         (source nil))
    (mindmapper-test--write-org file "Root\n  A\n")
    (unwind-protect
        (progn
          (setq source (find-file-noselect file))
          (let ((view (mindmapper-test--make-view source)))
            (unwind-protect
                (with-current-buffer view
                  (should (eq (lookup-key mindmapper-view-mode-map "d")
                              #'mindmapper-edit-detail))
                  (goto-char (mindmapper--find-path '(root 0)))
                  (cl-letf (((symbol-function 'read-string)
                             (lambda (&rest _) "Commentary under A.")))
                    (mindmapper-edit-detail))
                  (should (equal "Commentary under A."
                                 (gethash '("Root" "A")
                                          (mindmapper--read-details file))))
                  (should (string-match-p "A" (buffer-string)))
                  (should (string-match-p "Commentary under A."
                                          (buffer-string)))
                  (should-not (string-match-p "A: Commentary"
                                              (buffer-string)))
                  (with-temp-buffer
                    (insert-file-contents file)
                    (should (string-match-p "Commentary"
                                            (buffer-string))))
                  (cl-letf (((symbol-function 'read-string)
                             (lambda (&rest _) "")))
                    (mindmapper-edit-detail))
                  (should-not (string-match-p "Commentary"
                                              (buffer-string)))
                  (should-not (gethash '("Root" "A")
                                       (mindmapper--read-details file))))
              (kill-buffer view))))
      (when (buffer-live-p source)
        (kill-buffer source))
      (delete-directory dir t))))


(ert-deftest mindmapper-show-detail-on-code-block-shows-code ()
  (let* ((dir (make-temp-file "mindmapper-code-o-" t))
         (file (expand-file-name "map.org" dir))
         (source nil)
         (view nil)
         (detail-buffer nil))
    (mindmapper-test--write-org
     file "Root\n  Code: python\n    def f():\n      return 1\n")
    (unwind-protect
        (progn
          (setq source (find-file-noselect file))
          (setq view (mindmapper-test--make-view source))
          (with-current-buffer view
            (goto-char (mindmapper--find-path '(root 0)))
            (mindmapper-show-detail)
            (setq detail-buffer
                  (get-buffer
                   "*Mindmap Detail: Root › Code: python — python code*"))
            (should detail-buffer)
            (with-current-buffer detail-buffer
              (should (derived-mode-p 'mindmapper-detail-mode))
              (should (string-match-p "Code: python — python code"
                                      header-line-format))
              (should (string-match-p "def f" (buffer-string))))))
      (when (buffer-live-p detail-buffer)
        (kill-buffer detail-buffer))
      (when (buffer-live-p view)
        (kill-buffer view))
      (when (buffer-live-p source)
        (kill-buffer source))
      (delete-directory dir t))))

(ert-deftest mindmapper-tag-node-shows-inline-tag ()
  (let* ((dir (make-temp-file "mindmapper-tag-inline-" t))
         (file (expand-file-name "map.org" dir))
         (source nil))
    (mindmapper-test--write-org file "Root\n  A\n")
    (unwind-protect
        (progn
          (setq source (find-file-noselect file))
          (let ((view (mindmapper-test--make-view source)))
            (unwind-protect
                (with-current-buffer view
                  (goto-char (mindmapper--find-path '(root 0)))
                  (mindmapper-tag-node "foo")
                  (mindmapper-tag-node "bar")
                  (should (string-match-p "#foo #bar" (buffer-string)))
                  (should (equal (gethash '("Root" "A")
                                          (mindmapper--read-tags file))
                                 '("foo" "bar")))
                  (mindmapper-tag-node '("foo") nil)
                  (should (equal (gethash '("Root" "A")
                                          (mindmapper--read-tags file))
                                 '("bar")))
                  (should-not (string-match-p "#foo" (buffer-string)))
                  (mindmapper-tag-node nil t)
                  (should-not (gethash '("Root" "A")
                                       (mindmapper--read-tags file)))
                  (should (= 0 (hash-table-count
                                (mindmapper--read-tags file))))
                  (should-not (string-match-p "#bar" (buffer-string))))
              (kill-buffer view))))
      (when (buffer-live-p source)
        (kill-buffer source))
      (delete-directory dir t))))

(ert-deftest mindmapper-tag-prefix-removals ()
  (let* ((dir (make-temp-file "mindmapper-tag-remove-" t))
         (file (expand-file-name "map.org" dir))
         (source nil))
    (mindmapper-test--write-org file "Root\n  A\n")
    (unwind-protect
        (progn
          (setq source (find-file-noselect file))
          (let ((view (mindmapper-test--make-view source)))
            (unwind-protect
                (with-current-buffer view
                  (goto-char (mindmapper--find-path '(root 0)))
                  (mindmapper-tag-node "foo")
                  (mindmapper-tag-node "bar")
                  (cl-letf (((symbol-function 'completing-read-multiple)
                             (lambda (&rest _) '("foo"))))
                    (let ((current-prefix-arg '(4)))
                      (call-interactively #'mindmapper-tag-node)))
                  (should (equal (gethash '("Root" "A")
                                          (mindmapper--read-tags file))
                                 '("bar")))
                  (let ((current-prefix-arg '(16)))
                    (call-interactively #'mindmapper-tag-node))
                  (should-not (gethash '("Root" "A")
                                       (mindmapper--read-tags file)))
                  (should (= 0 (hash-table-count
                                (mindmapper--read-tags file)))))
              (kill-buffer view))))
      (when (buffer-live-p source)
        (kill-buffer source))
      (delete-directory dir t))))

(ert-deftest mindmapper-tag-display-limit-ellipsis ()
  (let ((mindmapper-tag-display-limit 30))
    (let ((suffix (mindmapper--tag-suffix
                   '("alpha" "beta" "gamma" "delta" "epsilon") '(root 0))))
      (should (string-prefix-p " #alpha #beta" suffix))
      (should (string-suffix-p "…" suffix))
      (should (= 30 (length (substring-no-properties suffix 1)))))))

(ert-deftest mindmapper-tag-display-limit-disabled ()
  (let ((mindmapper-tag-display-limit nil))
    (should (string-match-p
             "#epsilon"
             (mindmapper--tag-suffix
              '("alpha" "beta" "gamma" "delta" "epsilon") '(root 0))))))

(ert-deftest mindmapper-jump-tag-completion-loop ()
  (let* ((dir (make-temp-file "mindmapper-jump-tag-loop-" t))
         (file (expand-file-name "map.org" dir))
         (source nil)
         (calls 0))
    (mindmapper-test--write-org file "Root\n  A\n  B\n")
    (unwind-protect
        (progn
          (setq source (find-file-noselect file))
          (let ((view (mindmapper-test--make-view source)))
            (unwind-protect
                (with-current-buffer view
                  (unless mindmapper--tags
                    (setq-local mindmapper--tags (make-hash-table :test 'equal)))
                  (puthash '("Root" "A") '("foo") mindmapper--tags)
                  (cl-letf (((symbol-function 'completing-read)
                             (lambda (_prompt _collection &rest _)
                               (setq calls (1+ calls))
                               (cond
                                ((= calls 1) "t:foo,")
                                ((= calls 2) "t:foo,")
                                (t (mindmapper--breadcrumb-reverse '(root 0)))))))
                    (mindmapper-view-imenu)
                    (should (equal '(root 0) (mindmapper--path-at-point)))
                    (should (= 3 calls))))
              (kill-buffer view))))
      (when (buffer-live-p source)
        (kill-buffer source))
      (delete-directory dir t))))

(ert-deftest mindmapper-jump-tag-filter-matches-all-tags ()
  (let* ((dir (make-temp-file "mindmapper-jump-tags-" t))
         (file (expand-file-name "map.org" dir))
         (source nil))
    (mindmapper-test--write-org file "Root\n  A\n  B\n")
    (unwind-protect
        (progn
          (setq source (find-file-noselect file))
          (let ((view (mindmapper-test--make-view source)))
            (unwind-protect
                (with-current-buffer view
                  (unless mindmapper--tags
                    (setq-local mindmapper--tags (make-hash-table :test 'equal)))
                  (puthash '("Root" "A") '("foo" "bar") mindmapper--tags)
                  (puthash '("Root" "B") '("foo") mindmapper--tags)
                  (let* ((candidates (mindmapper--node-alist))
                         (tag-map (mindmapper--jump-tag-map candidates))
                         (all-tags (mindmapper--all-tags))
                         (tag-collection (mindmapper--jump-collection
                                          candidates tag-map all-tags nil))
                         (node-collection (mindmapper--jump-collection
                                           candidates tag-map all-tags t))
                         (a (mindmapper--breadcrumb '(root 0)))
                         (b (mindmapper--breadcrumb '(root 1))))
                    ;; `t:' is the tag-completion phase.
                    (should (equal (funcall tag-collection "t:" nil t)
                                   '("t:bar," "t:foo," "t:")))
                    (should (equal (funcall tag-collection "t:f" nil t)
                                   '("t:foo," "t:f")))
                    (should (equal (funcall tag-collection "t:foo," nil t)
                                   '("t:foo,bar," "t:foo,")))
                    ;; Once tag entry is finished, nodes are filtered.
                    (should (equal (funcall node-collection "t:foo" nil t)
                                   (list a b)))
                    (should (equal (funcall node-collection "t:bar" nil t)
                                   (list a)))
                    (should (equal (funcall node-collection "t:foo,bar" nil t)
                                   (list a)))
                    (should (equal (funcall node-collection "t:bar,foo" nil t)
                                   (list a)))
                    (should-not (funcall node-collection "t:baz" nil t))
                    ;; Completion runs with the minibuffer current; both
                    ;; node filtering and the tag table must not depend on
                    ;; buffer-local state.
                    (with-temp-buffer
                      (should (equal (funcall node-collection "t:foo" nil t)
                                     (list a b)))
                      (should (equal (funcall tag-collection "t:" nil t)
                                     '("t:bar," "t:foo," "t:"))))))
              (kill-buffer view))))
      (when (buffer-live-p source)
        (kill-buffer source))
      (delete-directory dir t))))

(provide 'mindmapper-test)
;;; mindmapper-test.el ends here
