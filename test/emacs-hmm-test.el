;;; emacs-hmm-test.el --- Tests for emacs-hmm  -*- lexical-binding: t; -*-

;;; Commentary:

;; Run with:  make test

;;; Code:

(require 'ert)
(require 'emacs-hmm)

(defun emacs-hmm-test--write-org (file text)
  "Write indented fixture TEXT as an Org map to FILE."
  (write-region (emacs-hmm-test--org-map text) nil file nil 'silent))

(defun emacs-hmm-test--make-view (source)
  "Open an horizontal view for SOURCE showing the whole map."
  (let ((emacs-hmm-view-auto-expand-child nil))
    (emacs-hmm-view source t)))

(defun emacs-hmm-test--org-map (text)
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
                                      (format ":ID: test-%d" counter)
                                      ":END:")))
              (setq counter (1+ counter)))
            (push indent stack)))))
    (concat (mapconcat #'identity out "\n") "\n")))

(defmacro emacs-hmm-test-with-view (text &rest body)
  "Visit TEXT in a temp Org file, open its view, and evaluate BODY.
BODY runs in the view buffer; `file', `source' and `view' are bound."
  (declare (indent 1))
  `(let* ((dir (make-temp-file "emacs-hmm-test-" t))
          (file (expand-file-name "map.org" dir))
          (source nil)
          (view nil))
     (write-region (emacs-hmm-test--org-map ,text) nil file nil 'silent)
     (unwind-protect
         (progn
           (setq source (find-file-noselect file)
                 view (emacs-hmm-test--make-view source))
           (with-current-buffer view
             (setq emacs-hmm-view--focus-canonical nil)
             (clrhash emacs-hmm--collapsed)
             (emacs-hmm-view--redraw emacs-hmm-view--active)
             ,@body))
       (when (buffer-live-p view) (kill-buffer view))
       (when (buffer-live-p source) (kill-buffer source))
       (delete-directory dir t))))

;;; Parsing

(ert-deftest emacs-hmm-parse-rejects-indented-format ()
  (should-error
   (emacs-hmm-parse-string "Root\n  Child\n")
   :type 'user-error))

(ert-deftest emacs-hmm-wrap-text-splits-at-spaces ()
  (should (equal '("one two" "three four")
                 (emacs-hmm--wrap-text "one two three four" 10)))
  (should (equal '("abcd" "efgh")
                 (emacs-hmm--wrap-text "abcdefgh" 4)))
  (should (equal '("short") (emacs-hmm--wrap-text "short" 30)))
  (should (equal '("short") (emacs-hmm--wrap-text "short" nil))))


;;; The example maps


(ert-deftest emacs-hmm-node-alist-shows-full-paths ()
  (emacs-hmm-test-with-view "Root\n  A\n    A1\n  B\n"
    (let ((alist (emacs-hmm--node-alist)))
      (should (= 4 (length alist)))
      (should (equal '(root 0 0)
                     (append (cdr (assoc "Root › A › A1" alist)) nil)))
      (should (assoc "Root › B" alist)))))


(ert-deftest emacs-hmm-jump-uses-imenu-full-paths ()
  (emacs-hmm-test-with-view "Root\n  A\n    A1\n  B\n"
    (let (candidates)
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (_prompt collection &rest _)
                   (setq candidates (all-completions "" collection))
                   "A1 ‹ A ‹ Root")))
        (emacs-hmm-view-imenu))
      (should (member "A1 ‹ A ‹ Root" candidates))
      (should (member "B ‹ Root" candidates))
      (should (equal '(root 0 0) (emacs-hmm--path-at-point))))))

(ert-deftest emacs-hmm-jump-cache-is-built-and-used ()
  (emacs-hmm-test-with-view "Root\n  A\n    A1\n  B\n"
    (should (timerp emacs-hmm--jump-cache-timer))
    (let ((entries (emacs-hmm--jump-index)))
      (should (= 4 (length entries)))
      (should (assoc "A1 ‹ A ‹ Root" entries)))
    ;; A jump must use the cache, not rebuild the alist.
    (cl-letf (((symbol-function 'emacs-hmm--node-alist)
               (lambda (&rest _) (error "uncached index used")))
              ((symbol-function 'completing-read)
               (lambda (&rest _) "A1 ‹ A ‹ Root")))
      (emacs-hmm-view-imenu))
    (should (equal '(root 0 0) (emacs-hmm--path-at-point)))))

(ert-deftest emacs-hmm-jump-cache-invalidates-on-rename ()
  (let* ((dir (make-temp-file "emacs-hmm-jump-cache-rename-" t))
         (file (expand-file-name "map.org" dir))
         (source nil))
    (emacs-hmm-test--write-org file "Root\n  A\n  B\n")
    (unwind-protect
        (progn
          (setq source (find-file-noselect file))
          (let ((view (emacs-hmm-test--make-view source)))
            (unwind-protect
                (with-current-buffer view
                  (emacs-hmm--jump-index)
                  (should emacs-hmm--jump-cache)
                  (goto-char (emacs-hmm--find-path '(root 0)))
                  (emacs-hmm-view-rename-node "Renamed")
                  (should-not emacs-hmm--jump-cache)
                  (should (assoc "Renamed ‹ Root" (emacs-hmm--jump-index)))
                  (should-not (assoc "A ‹ Root" emacs-hmm--jump-cache)))
              (kill-buffer view))))
      (when (buffer-live-p source)
        (kill-buffer source))
      (delete-directory dir t))))

(ert-deftest emacs-hmm-jump-cache-holds-tags ()
  (let* ((dir (make-temp-file "emacs-hmm-jump-tags-cache-" t))
         (file (expand-file-name "map.org" dir))
         (source nil))
    (emacs-hmm-test--write-org file "Root\n  A :security:\n")
    (unwind-protect
        (progn
          (setq source (find-file-noselect file))
          (let ((view (emacs-hmm-test--make-view source)))
            (unwind-protect
                (with-current-buffer view
                  (emacs-hmm--jump-index)
                  (should (equal '("security")
                                 (gethash "A ‹ Root"
                                          emacs-hmm--jump-cache-tag-map)))
                  (should (member "security"
                                  emacs-hmm--jump-cache-all-tags)))
              (kill-buffer view))))
      (when (buffer-live-p source)
        (kill-buffer source))
      (delete-directory dir t))))


(ert-deftest emacs-hmm-markdown-to-tree ()
  (should
   (equal (emacs-hmm--markdown-to-tree
           "# One\nfirst paragraph\n## Two\n- bullet\n- second\n### Three\nbody\n```\nx = 1\n```\n")
          '(("One" ("first paragraph")
             ("Two" ("bullet") ("second")
              ("Three" ("body") ("Code" ("x = 1")))))))))


(ert-deftest emacs-hmm-markdown-code-fence-language ()
  (should
   (equal '(("Code: python" ("x = 1")))
          (emacs-hmm--markdown-to-tree "```python\nx = 1\n```\n"))))


(ert-deftest emacs-hmm-tag-moves-with-rename ()
  (let* ((dir (make-temp-file "emacs-hmm-tags-rename-" t))
         (file (expand-file-name "map.org" dir))
         (source nil))
    (emacs-hmm-test--write-org file "Root\n  A\n")
    (unwind-protect
        (progn
          (setq source (find-file-noselect file))
          (let ((view (emacs-hmm-test--make-view source)))
            (unwind-protect
                (with-current-buffer view
                  (goto-char (emacs-hmm--find-path '(root 0)))
                  (emacs-hmm-tag-node "old")
                  (emacs-hmm-view-rename-node "Renamed")
                  (should (equal '("old")
                                 (gethash '("Root" "Renamed")
                                          emacs-hmm--tags)))
                  (should-not (gethash '("Root" "A") emacs-hmm--tags))
                  (should (equal '("old")
                                 (gethash '("Root" "Renamed")
                                          (emacs-hmm--read-tags file)))))
              (kill-buffer view))))
      (when (buffer-live-p source)
        (kill-buffer source))
      (delete-directory dir t))))

(ert-deftest emacs-hmm-detail-survives-rename ()
  (let* ((dir (make-temp-file "emacs-hmm-detail-rename-" t))
         (file (expand-file-name "map.org" dir))
         (source nil))
    (emacs-hmm-test--write-org file "Root\n  A\n")
    (unwind-protect
        (progn
          (setq source (find-file-noselect file))
          (let ((view (emacs-hmm-test--make-view source)))
            (unwind-protect
                (with-current-buffer view
                  (emacs-hmm--set-detail file '("Root" "A") "Detail A")
                  (puthash '("Root" "A") "Detail A" emacs-hmm--details)
                  (emacs-hmm-view--redraw '(root 0))
                  (goto-char (emacs-hmm--find-path '(root 0)))
                  (emacs-hmm-view-rename-node "Renamed")
                  (should (equal "Detail A"
                                 (gethash '("Root" "Renamed")
                                          emacs-hmm--details)))
                  (should-not (gethash '("Root" "A")
                                       emacs-hmm--details))
                  (should (string-match-p "Renamed" (buffer-string)))
                  (should (string-match-p "Detail A" (buffer-string)))
                  (let ((table (emacs-hmm--read-details file)))
                    (should (equal "Detail A"
                                   (gethash '("Root" "Renamed") table)))
                    (should-not (gethash '("Root" "A") table))))
              (kill-buffer view))))
      (when (buffer-live-p source)
        (kill-buffer source))
      (delete-directory dir t))))


(ert-deftest emacs-hmm-edit-detail-command ()
  (let* ((dir (make-temp-file "emacs-hmm-edit-detail-" t))
         (file (expand-file-name "map.org" dir))
         (source nil))
    (emacs-hmm-test--write-org file "Root\n  A\n")
    (unwind-protect
        (progn
          (setq source (find-file-noselect file))
          (let ((view (emacs-hmm-test--make-view source)))
            (unwind-protect
                (with-current-buffer view
                  (should (eq (lookup-key emacs-hmm-view-mode-map "d")
                              #'emacs-hmm-edit-detail))
                  (goto-char (emacs-hmm--find-path '(root 0)))
                  (cl-letf (((symbol-function 'read-string)
                             (lambda (&rest _) "Commentary under A.")))
                    (emacs-hmm-edit-detail))
                  (should (equal "Commentary under A."
                                 (gethash '("Root" "A")
                                          (emacs-hmm--read-details file))))
                  (should (string-match-p "A" (buffer-string)))
                  (should (string-match-p "Commentary under A."
                                          (buffer-string)))
                  (should-not (string-match-p "A: Commentary"
                                              (buffer-string)))
                  (with-temp-buffer
                    (progn (emacs-hmm-save-pending-buffers) (insert-file-contents file))
                    (should (string-match-p "Commentary"
                                            (buffer-string))))
                  (cl-letf (((symbol-function 'read-string)
                             (lambda (&rest _) "")))
                    (emacs-hmm-edit-detail))
                  (should-not (string-match-p "Commentary"
                                              (buffer-string)))
                  (should-not (gethash '("Root" "A")
                                       (emacs-hmm--read-details file))))
              (kill-buffer view))))
      (when (buffer-live-p source)
        (kill-buffer source))
      (delete-directory dir t))))


(ert-deftest emacs-hmm-show-detail-on-code-block-shows-code ()
  (let* ((dir (make-temp-file "emacs-hmm-code-o-" t))
         (file (expand-file-name "map.org" dir))
         (source nil)
         (view nil)
         (detail-buffer nil))
    (emacs-hmm-test--write-org
     file "Root\n  Code: python\n    def f():\n      return 1\n")
    (unwind-protect
        (progn
          (setq source (find-file-noselect file))
          (setq view (emacs-hmm-test--make-view source))
          (with-current-buffer view
            (goto-char (emacs-hmm--find-path '(root 0)))
            (emacs-hmm-show-detail)
            (setq detail-buffer
                  (get-buffer
                   "*Emacs-HMM Detail: Root › Code: python — python code*"))
            (should detail-buffer)
            (with-current-buffer detail-buffer
              (should (derived-mode-p 'emacs-hmm-detail-mode))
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

(ert-deftest emacs-hmm-tag-node-shows-inline-tag ()
  (let* ((dir (make-temp-file "emacs-hmm-tag-inline-" t))
         (file (expand-file-name "map.org" dir))
         (source nil))
    (emacs-hmm-test--write-org file "Root\n  A\n")
    (unwind-protect
        (progn
          (setq source (find-file-noselect file))
          (let ((view (emacs-hmm-test--make-view source)))
            (unwind-protect
                (with-current-buffer view
                  (goto-char (emacs-hmm--find-path '(root 0)))
                  (emacs-hmm-tag-node "foo")
                  (emacs-hmm-tag-node "bar")
                  (should (string-match-p "#foo #bar" (buffer-string)))
                  (should (equal (gethash '("Root" "A")
                                          (emacs-hmm--read-tags file))
                                 '("foo" "bar")))
                  (emacs-hmm-tag-node '("foo") nil)
                  (should (equal (gethash '("Root" "A")
                                          (emacs-hmm--read-tags file))
                                 '("bar")))
                  (should-not (string-match-p "#foo" (buffer-string)))
                  (emacs-hmm-tag-node nil t)
                  (should-not (gethash '("Root" "A")
                                       (emacs-hmm--read-tags file)))
                  (should (= 0 (hash-table-count
                                (emacs-hmm--read-tags file))))
                  (should-not (string-match-p "#bar" (buffer-string))))
              (kill-buffer view))))
      (when (buffer-live-p source)
        (kill-buffer source))
      (delete-directory dir t))))

(ert-deftest emacs-hmm-tag-prefix-removals ()
  (let* ((dir (make-temp-file "emacs-hmm-tag-remove-" t))
         (file (expand-file-name "map.org" dir))
         (source nil))
    (emacs-hmm-test--write-org file "Root\n  A\n")
    (unwind-protect
        (progn
          (setq source (find-file-noselect file))
          (let ((view (emacs-hmm-test--make-view source)))
            (unwind-protect
                (with-current-buffer view
                  (goto-char (emacs-hmm--find-path '(root 0)))
                  (emacs-hmm-tag-node "foo")
                  (emacs-hmm-tag-node "bar")
                  (cl-letf (((symbol-function 'completing-read-multiple)
                             (lambda (&rest _) '("foo"))))
                    (let ((current-prefix-arg '(4)))
                      (call-interactively #'emacs-hmm-tag-node)))
                  (should (equal (gethash '("Root" "A")
                                          (emacs-hmm--read-tags file))
                                 '("bar")))
                  (let ((current-prefix-arg '(16)))
                    (call-interactively #'emacs-hmm-tag-node))
                  (should-not (gethash '("Root" "A")
                                       (emacs-hmm--read-tags file)))
                  (should (= 0 (hash-table-count
                                (emacs-hmm--read-tags file)))))
              (kill-buffer view))))
      (when (buffer-live-p source)
        (kill-buffer source))
      (delete-directory dir t))))

(ert-deftest emacs-hmm-tag-display-limit-ellipsis ()
  (let ((emacs-hmm-tag-display-limit 30))
    (let ((suffix (emacs-hmm--tag-suffix
                   '("alpha" "beta" "gamma" "delta" "epsilon") '(root 0))))
      (should (string-prefix-p " #alpha #beta" suffix))
      (should (string-suffix-p "…" suffix))
      (should (= 30 (length (substring-no-properties suffix 1)))))))

(ert-deftest emacs-hmm-tag-display-limit-disabled ()
  (let ((emacs-hmm-tag-display-limit nil))
    (should (string-match-p
             "#epsilon"
             (emacs-hmm--tag-suffix
              '("alpha" "beta" "gamma" "delta" "epsilon") '(root 0))))))

(ert-deftest emacs-hmm-jump-tag-completion-loop ()
  (let* ((dir (make-temp-file "emacs-hmm-jump-tag-loop-" t))
         (file (expand-file-name "map.org" dir))
         (source nil)
         (calls 0))
    (emacs-hmm-test--write-org file "Root\n  A\n  B\n")
    (unwind-protect
        (progn
          (setq source (find-file-noselect file))
          (let ((view (emacs-hmm-test--make-view source)))
            (unwind-protect
                (with-current-buffer view
                  (unless emacs-hmm--tags
                    (setq-local emacs-hmm--tags (make-hash-table :test 'equal)))
                  (puthash '("Root" "A") '("foo") emacs-hmm--tags)
                  (cl-letf (((symbol-function 'completing-read)
                             (lambda (_prompt _collection &rest _)
                               (setq calls (1+ calls))
                               (cond
                                ((= calls 1) "t:foo,")
                                ((= calls 2) "t:foo,")
                                (t (emacs-hmm--breadcrumb-reverse '(root 0)))))))
                    (emacs-hmm-view-imenu)
                    (should (equal '(root 0) (emacs-hmm--path-at-point)))
                    (should (= 3 calls))))
              (kill-buffer view))))
      (when (buffer-live-p source)
        (kill-buffer source))
      (delete-directory dir t))))

(ert-deftest emacs-hmm-jump-tag-filter-matches-all-tags ()
  (let* ((dir (make-temp-file "emacs-hmm-jump-tags-" t))
         (file (expand-file-name "map.org" dir))
         (source nil))
    (emacs-hmm-test--write-org file "Root\n  A\n  B\n")
    (unwind-protect
        (progn
          (setq source (find-file-noselect file))
          (let ((view (emacs-hmm-test--make-view source)))
            (unwind-protect
                (with-current-buffer view
                  (unless emacs-hmm--tags
                    (setq-local emacs-hmm--tags (make-hash-table :test 'equal)))
                  (puthash '("Root" "A") '("foo" "bar") emacs-hmm--tags)
                  (puthash '("Root" "B") '("foo") emacs-hmm--tags)
                  (let* ((candidates (emacs-hmm--node-alist))
                         (tag-map (emacs-hmm--jump-tag-map candidates))
                         (all-tags (emacs-hmm--all-tags))
                         (tag-collection (emacs-hmm--jump-collection
                                          candidates tag-map all-tags nil))
                         (node-collection (emacs-hmm--jump-collection
                                           candidates tag-map all-tags t))
                         (a (emacs-hmm--breadcrumb '(root 0)))
                         (b (emacs-hmm--breadcrumb '(root 1))))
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

(provide 'emacs-hmm-test)
;;; emacs-hmm-test.el ends here
