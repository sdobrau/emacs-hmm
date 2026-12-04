;;; mindmapper-agent-test.el --- Tests for mindmapper-agent  -*- lexical-binding: t; -*-

;;; Commentary:

;; Run with:  make test

;;; Code:

(require 'ert)
(require 'mindmapper)
(require 'mindmapper-agent)

;;; Test doubles for the agent-shell transport

(defvar mindmapper-agent-test-callbacks nil)
(defvar mindmapper-agent-test-sent nil)
(defvar mindmapper-agent-test-popup nil)
(defvar mindmapper-agent-test-popup-args nil)
(defvar mindmapper-agent-test-busy-p nil)

(defun mindmapper-agent-test-subscribe (&rest args)
  (puthash (plist-get args :event) (plist-get args :on-event)
           mindmapper-agent-test-callbacks)
  (plist-get args :event))

(defun mindmapper-agent-test-unsubscribe (&rest _)
  nil)

(defun mindmapper-agent-test-busy ()
  mindmapper-agent-test-busy-p)

(defun mindmapper-agent-test-insert (&rest args)
  (push (plist-get args :text) mindmapper-agent-test-sent))

(defun mindmapper-agent-test-new-shell (&rest _)
  (get-buffer-create
   (funcall agent-shell-buffer-name-format "Agent" "Project")))

(defun mindmapper-agent-test-configs ()
  (list '((:identifier . deepseek))))

(defun mindmapper-agent-test-display-buffer (&rest _)
  nil)

(defun mindmapper-agent-test-show-answer (text title &rest args)
  (setq mindmapper-agent-test-popup (cons text title))
  (setq mindmapper-agent-test-popup-args args))

(defun mindmapper-agent-test-fire (event &optional data)
  "Fire EVENT with DATA through the stubbed subscription table."
  (let ((callback (gethash event mindmapper-agent-test-callbacks)))
    (unless callback
      (error "No subscription for %S" event))
    (funcall callback (list (cons :event event) (cons :data data)))))

(defmacro mindmapper-agent-test-with-stubs (&rest body)
  "Run BODY with agent-shell replaced by test doubles."
  (declare (indent 0))
  `(let ((mindmapper-agent-test-callbacks (make-hash-table))
         (mindmapper-agent-test-sent nil)
         (mindmapper-agent-test-popup nil)
         (mindmapper-agent-test-popup-args nil))
     (cl-letf (((symbol-function 'agent-shell-subscribe-to)
                #'mindmapper-agent-test-subscribe)
               ((symbol-function 'agent-shell-unsubscribe)
                #'mindmapper-agent-test-unsubscribe)
               ((symbol-function 'shell-maker-busy)
                #'mindmapper-agent-test-busy)
               ((symbol-function 'agent-shell-insert)
                #'mindmapper-agent-test-insert)
               ((symbol-function 'agent-shell--new-shell)
                #'mindmapper-agent-test-new-shell)
               ((symbol-function 'agent-shell--resolved-agent-configs)
                #'mindmapper-agent-test-configs)
               ((symbol-function 'display-buffer)
                #'mindmapper-agent-test-display-buffer)
               ((symbol-function 'mindmapper-agent--show-answer)
                #'mindmapper-agent-test-show-answer))
       ,@body)))

;;; Temp mind maps

(defun mindmapper-agent-test-cleanup (dir)
  "Kill agent buffers, reset the registry and remove DIR."
  (dolist (buffer (buffer-list))
    (when (string-prefix-p "*Mindmap Agent" (buffer-name buffer))
      (kill-buffer buffer)))
  (clrhash mindmapper-agent--buffers)
  (when (file-directory-p dir)
    (delete-directory dir t)))

(defmacro mindmapper-agent-test-with-file (content &rest body)
  "Visit CONTENT as a mind map in a temp file and evaluate BODY.
BODY runs in the rendered map buffer; `file', `source' and `view' are
bound."
  (declare (indent 1))
  `(let* ((dir (make-temp-file "mindmapper-agent-test-" t))
          (file (expand-file-name "map.mindmap" dir)))
     (write-region ,content nil file nil 'silent)
     (unwind-protect
         (let ((source (find-file-noselect file)))
           (unwind-protect
               (let ((view (mindmapper--make-view-buffer source)))
                 (unwind-protect
                     (with-current-buffer view
                       ,@body)
                   (when (buffer-live-p view)
                     (kill-buffer view))))
             (when (buffer-live-p source)
               (kill-buffer source))))
       (mindmapper-agent-test-cleanup dir))))

;;; Context

(ert-deftest mindmapper-agent-context-from-map ()
  (mindmapper-agent-test-with-file "Root\n  A\n    A1\n      A1x\n    A2\n"
    (goto-char (mindmapper--find-path '(root 0 0)))
    (let ((context (mindmapper-agent--context)))
      (should (equal '("Root" "A" "A1") (plist-get context :path)))
      (should (equal "A1" (plist-get context :label)))
      (should (= 4 (plist-get context :indent)))
      (should (equal '("A1x") (plist-get context :children)))
      (should (equal '("A2") (plist-get context :siblings)))
      (should (equal file (plist-get context :file)))
      (should (= mindmapper-agent-count (plist-get context :count))))))

(ert-deftest mindmapper-agent-context-sees-new-child ()
  (mindmapper-agent-test-with-file "Root\n  A\n"
    (goto-char (mindmapper--find-path '(root 0)))
    (mindmapper-add-child-node "Child")
    (goto-char (mindmapper--find-path '(root 0)))
    (should (member "Child"
                    (plist-get (mindmapper-agent--context) :children)))
    (should (mindmapper--path-for-labels
             '("Root" "A" "Child")))))

(ert-deftest mindmapper-agent-context-from-source ()
  (with-temp-buffer
    (insert "Root\n  A\n    A1\n      A1x\n    A2\n")
    (mindmapper-mode)
    (goto-char (point-min))
    (forward-line 2)
    (let ((context (mindmapper-agent--context)))
      (should (equal '("Root" "A" "A1") (plist-get context :path)))
      (should (= 4 (plist-get context :indent)))
      (should (equal '("A1x") (plist-get context :children))))))

(ert-deftest mindmapper-agent-context-errors-on-prose ()
  (with-temp-buffer
    (insert "Root\n  A\n")
    (mindmapper-mode)
    (goto-char (point-max))
    (should-error (mindmapper-agent--context) :type 'user-error)))

;;; Expansion prompt

(ert-deftest mindmapper-agent-refreshes-view-after-file-change ()
  (mindmapper-agent-test-with-file "Root\n  A\n"
    (should-not (string-match-p "  B" (buffer-string)))
    (write-region "Root\n  A\n  B\n" nil file nil 'silent)
    (with-current-buffer source
      (revert-buffer t t t))
    (should (string-match-p "  B" (buffer-string)))))

;;; Question prompts

(ert-deftest mindmapper-agent-question-prompt-includes-context ()
  (mindmapper-agent-test-with-file "Root\n  A\n    A1\n      A1x\n    A2\n"
    (goto-char (mindmapper--find-path '(root 0 0)))
    (let* ((context (mindmapper-agent--context))
           (prompt (mindmapper-agent--default-question-prompt
                    context "Why does this matter?")))
      (should (string-match-p (regexp-quote "Root › A › A1") prompt))
      (should (string-match-p (regexp-quote "Why does this matter?") prompt))
      (should (string-match-p "A1x" prompt))
      (should (string-match-p "A2" prompt))
      (should (string-match-p "Answer the question" prompt))
      (should (string-match-p "Do not modify any file" prompt)))))

(ert-deftest mindmapper-agent-question-styles-add-instructions ()
  (mindmapper-agent-test-with-file "Root\n  A\n"
    (goto-char (mindmapper--find-path '(root 0)))
    (let* ((context (mindmapper-agent--context))
           (brief (mindmapper-agent--question-prompt context "Why?" 'brief))
           (detailed (mindmapper-agent--question-prompt context "Why?" 'detailed)))
      (should (string-match-p "Answer briefly" brief))
      (should (string-match-p "Answer in detail" detailed)))))

;;; Asking, capturing the answer, showing popups

(ert-deftest mindmapper-agent-explain-saves-detail ()
  (mindmapper-agent-test-with-file "Root\n  A\n    A1\n"
    (mindmapper-agent-test-with-stubs
      (goto-char (mindmapper--find-path '(root 0)))
      (mindmapper-agent-explain-node nil)
      (should (string-match-p "Root › A" (car mindmapper-agent-test-sent)))
      (should (string-match-p "Parent nodes" (car mindmapper-agent-test-sent)))
      (mindmapper-agent-test-fire
       'agent-message-chunk
       '((:text-chunk . "Detailed answer.")))
      (mindmapper-agent-test-fire 'turn-complete)
      (should (equal "Detailed answer."
                     (gethash '("Root" "A") mindmapper--details)))
      (should (string-match-p "A D" (buffer-string)))
      (should (file-readable-p (concat file ".details"))))))

(ert-deftest mindmapper-agent-explain-custom-question ()
  (mindmapper-agent-test-with-file "Root\n  A\n"
    (mindmapper-agent-test-with-stubs
      (goto-char (mindmapper--find-path '(root 0)))
      (cl-letf (((symbol-function 'read-string)
                 (lambda (&rest _) "Why exactly?")))
        (mindmapper-agent-explain-node '(4)))
      (should (string-match-p "Why exactly?"
                              (car mindmapper-agent-test-sent)))
      (mindmapper-agent-test-fire
       'agent-message-chunk
       '((:text-chunk . "Because.")))
      (mindmapper-agent-test-fire 'turn-complete)
      (should (equal "Because."
                     (gethash '("Root" "A") mindmapper--details))))))

;; The child-frame path is not covered here; see TODO.md.
(ert-deftest mindmapper-popup-scrolls-normal-window ()
  (let ((buffer (get-buffer-create "*Mindmap Answer*")))
    (unwind-protect
        (progn
          (with-current-buffer buffer
            (dotimes (i 100)
              (insert (format "line %d\n" i)))
            (goto-char (point-min)))
          (set-window-buffer (selected-window) buffer)
          (set-window-start (selected-window) (point-min))
          (should (eq (lookup-key mindmapper-map-mode-map (kbd "M-n"))
                      #'mindmapper-popup-scroll-down))
          (should (eq (lookup-key mindmapper-answer-mode-map (kbd "M-n"))
                      #'mindmapper-popup-scroll-down))
          (mindmapper-popup-scroll-down)
          (should (> (window-start) (point-min)))
          (mindmapper-popup-scroll-up)
          (should (= (window-start) (point-min))))
      (kill-buffer buffer))))

(ert-deftest mindmapper-agent-parses-bullets-and-nesting ()
  (let* ((text "```\n- A\n  - A1\n    - A1a\n- B\n```\n")
         (nodes (mindmapper-agent--parse-node-list text)))
    (should (= 2 (length nodes)))
    (should (equal "A" (car (nth 0 nodes))))
    (should (equal "B" (car (nth 1 nodes))))
    (let ((children (cdr (nth 0 nodes))))
      (should (= 1 (length children)))
      (should (equal "A1" (car (car children))))
      (should (equal '("A1a") (mapcar #'car (cdr (car children))))))))

(ert-deftest mindmapper-agent-parses-numbered-lists ()
  (let* ((text "1. First\n2. Second\n")
         (nodes (mindmapper-agent--parse-node-list text)))
    (should (equal '("First" "Second") (mapcar #'car nodes)))))

(ert-deftest mindmapper-agent-insert-answer-nodes ()
  (mindmapper-agent-test-with-file "Root\n  A\n"
    (goto-char (mindmapper--find-path '(root 0)))
    (let ((context (mindmapper-agent--context)))
      (mindmapper-agent--insert-answer-nodes
       context "- Causes\n  - Missing validation\n  - String concatenation\n")
      (with-temp-buffer
        (insert-file-contents file)
        (should (string-match-p
                 "  A\n    Causes\n      Missing validation\n      String concatenation"
                 (buffer-string)))))))

(ert-deftest mindmapper-agent-insert-answer-stores-explanations ()
  "The generic answer inserter stores Explanation leaves as details."
  (mindmapper-agent-test-with-file "Root\n  A\n"
    (goto-char (mindmapper--find-path '(root 0)))
    (let ((context (mindmapper-agent--context)))
      (mindmapper-agent--insert-answer-nodes
       context "- Causes\n  - Explanation: Reasons behind the failure.\n  - Missing validation\n    - Explanation: Trusts unchecked input.\n")
      (with-temp-buffer
        (insert-file-contents file)
        (should (equal "Root\n  A\n    Causes\n      Missing validation\n"
                       (buffer-string))))
      (let ((details (mindmapper--read-details file)))
        (should (equal "Reasons behind the failure."
                       (gethash '("Root" "A" "Causes") details)))
        (should (equal "Trusts unchecked input."
                       (gethash '("Root" "A" "Causes" "Missing validation")
                                details)))))))

(ert-deftest mindmapper-agent-insert-answer-strips-echoed-node ()
  "An answer that starts with the node's own label must not nest it."
  (mindmapper-agent-test-with-file "Root\n  A\n    Existing\n"
    (goto-char (mindmapper--find-path '(root 0)))
    (let ((context (mindmapper-agent--context)))
      (mindmapper-agent--insert-answer-nodes
       context "A\n  New child\n    Detail\n")
      (with-temp-buffer
        (insert-file-contents file)
        (should (= 1 (how-many "^  A$")))
        (should (= 0 (how-many "^    A$")))
        (should (string-match-p "    New child\n      Detail"
                                (buffer-string)))))))

(ert-deftest mindmapper-agent-insert-answer-merges-existing-child ()
  "A repeated child is merged into, not added twice."
  (mindmapper-agent-test-with-file
      "Root\n  A\n    Causes\n      Old cause\n"
    (goto-char (mindmapper--find-path '(root 0)))
    (let ((context (mindmapper-agent--context)))
      (mindmapper-agent--insert-answer-nodes
       context "A\n  Causes\n    New cause\n  Extra\n")
      (with-temp-buffer
        (insert-file-contents file)
        (should (= 1 (how-many "^    Causes$")))
        (should (string-match-p
                 "      Old cause\n      New cause\n    Extra"
                 (buffer-string)))))))

(ert-deftest mindmapper-agent-repair-splices-echoed-child ()
  "A child that repeats its parent's label is folded back into the parent."
  (mindmapper-agent-test-with-file "Root\n  A\n    A1\n"
    (with-current-buffer source
      (goto-char (point-max))
      (insert "    A\n      A1\n      A2\n")
      (save-buffer))
    (mindmapper-agent--repair-echoed-node
     (list :file file :path '("Root" "A") :label "A" :indent 2))
    (with-temp-buffer
      (insert-file-contents file)
      (should (= 1 (how-many "^  A$")))
      (should (= 0 (how-many "^    A$")))
      (should (= 1 (how-many "^    A1$")))
      (should (string-match-p "    A1\n    A2" (buffer-string))))))

(ert-deftest mindmapper-create-map-writes-new-file ()
  (let* ((dir (make-temp-file "mindmapper-newmap-" t))
         (file (expand-file-name "tech.mindmap" dir))
         (source nil))
    (unwind-protect
        (mindmapper-agent-test-with-stubs
          (mindmapper-create-map "topics: RHEL, Docker" "Tech" file)
          (should (string-match-p "RHEL, Docker"
                                  (car mindmapper-agent-test-sent)))
          (should (string-match-p "Use \"Tech\" as the root node"
                                  (car mindmapper-agent-test-sent)))
          (should (string-match-p "It should cover everything"
                                  (car mindmapper-agent-test-sent)))
          (mindmapper-agent-test-fire
           'agent-message-chunk
           '((:text-chunk . "Tech\n  Explanation: Tech covers RHEL and Docker.\n  RHEL\n    Explanation: RHEL is a Linux distribution.\n    Packages\n      Explanation: Package collections.\n  Docker\n    Explanation: Docker runs containers.\n    Images\n      Explanation: Container templates.\n")))
          (mindmapper-agent-test-fire 'turn-complete)
          (with-temp-buffer
            (insert-file-contents file)
            (should (equal "Tech\n  RHEL\n    Packages\n  Docker\n    Images\n"
                           (buffer-string))))
          (let ((details (mindmapper--read-details file)))
            (should (equal "Tech covers RHEL and Docker."
                           (gethash '("Tech") details)))
            (should (equal "RHEL is a Linux distribution."
                           (gethash '("Tech" "RHEL") details)))
            (should (equal "Package collections."
                           (gethash '("Tech" "RHEL" "Packages") details)))
            (should (equal "Docker runs containers."
                           (gethash '("Tech" "Docker") details)))
            (should (equal "Container templates."
                           (gethash '("Tech" "Docker" "Images") details))))
          (setq source (get-file-buffer file))
          (should (get-buffer "*Mindmap: tech.mindmap*")))
      (when (buffer-live-p source)
        (kill-buffer source))
      (when (get-buffer "*Mindmap: tech.mindmap*")
        (kill-buffer "*Mindmap: tech.mindmap*"))
      (delete-directory dir t))))

(ert-deftest mindmapper-agent-expert-prompt-still-used-by-detail-and-follow-up ()
  (let ((context '(:path ("Root" "A") :children ("B"))))
    (dolist (prompt (list (mindmapper-agent--follow-up-prompt context "A" nil)
                          (mindmapper-agent--detail-child-prompt context "A")))
      (should (string-match-p "You are an expert in Root › A" prompt))
      (should (string-match-p "as complete as possible" prompt)))))

(ert-deftest mindmapper-agent-super-explain-uses-structured-prompt ()
  (let* ((context '(:path ("Root" "A")))
         (prompt (mindmapper-agent--super-explain-prompt context "A")))
    (should (string-match-p "Build a clean, navigable mindmap of A" prompt))
    (should (string-match-p "first line must be exactly A" prompt))
    (should (string-match-p "Overview" prompt))
    (should (string-match-p "Operations and failure modes" prompt))
    (should-not (string-match-p "{NODE}" prompt))
    (should-not (string-match-p "You are an expert" prompt))))

(ert-deftest mindmapper-agent-child-prompt-is-compact ()
  (let* ((context '(:path ("Root" "A")))
         (prompt (mindmapper-agent--child-prompt context "A")))
    (should (string-match-p "Build a compact, navigable mindmap of A" prompt))
    (should (string-match-p "Definition:" prompt))
    (should (string-match-p "at most 2 levels" prompt))
    (should-not (string-match-p "{NODE}" prompt))))

(ert-deftest mindmapper-agent-detail-child-stores-detail ()
  (mindmapper-agent-test-with-file "Root\n  A\n    A1\n"
    (mindmapper-agent-test-with-stubs
      (should (eq (lookup-key mindmapper-map-mode-map "D")
                  #'mindmapper-agent-detail-child))
      (goto-char (mindmapper--find-path '(root 0)))
      (mindmapper-agent-detail-child)
      (should (string-match-p "You are an expert in Root › A"
                              (car mindmapper-agent-test-sent)))
      (should (string-match-p "as complete as possible"
                              (car mindmapper-agent-test-sent)))
      (mindmapper-agent-test-fire
       'agent-message-chunk
       '((:text-chunk . "A is the service. Example: systemctl status a.\n")))
      (mindmapper-agent-test-fire 'turn-complete)
      (with-temp-buffer
        (insert-file-contents file)
        (should (equal "Root\n  A\n    A1\n" (buffer-string))))
      (should (equal "A is the service. Example: systemctl status a."
                     (gethash '("Root" "A")
                              (mindmapper--read-details file))))
      (should (string-match-p "A D" (buffer-string))))))

(ert-deftest mindmapper-agent-super-explain-summaries-and-details ()
  (mindmapper-agent-test-with-file "Root\n  A\n"
    (mindmapper-agent-test-with-stubs
      (should (eq (lookup-key mindmapper-map-mode-map "X")
                  #'mindmapper-agent-super-explain))
      (goto-char (mindmapper--find-path '(root 0)))
      (mindmapper-agent-super-explain)
      (should (string-match-p "Build a clean, navigable mindmap of A"
                              (car mindmapper-agent-test-sent)))
      (should (string-match-p "first line must be exactly A"
                              (car mindmapper-agent-test-sent)))
      (should (string-match-p "Operations and failure modes"
                              (car mindmapper-agent-test-sent)))
      (mindmapper-agent-test-fire
       'agent-message-chunk
       '((:text-chunk . "A: Summary for A.\n  Detail: Detailed A.\n  B: Summary for B.\n    Detail: Detailed B.\n    C: Summary for C.\n      Detail: Detailed C.\n")))
      (mindmapper-agent-test-fire 'turn-complete)
      (with-temp-buffer
        (insert-file-contents file)
        (should (equal "Root\n  A: Summary for A.\n    B: Summary for B.\n      C: Summary for C.\n"
                       (buffer-string))))
      (let ((details (mindmapper--read-details file)))
        (should (= 3 (hash-table-count details)))
        (should (equal "Detailed A."
                       (gethash '("Root" "A: Summary for A.") details)))
        (should (equal "Detailed B."
                       (gethash '("Root" "A: Summary for A."
                                  "B: Summary for B.")
                                details)))))))

(ert-deftest mindmapper-agent-super-explain-refuses-unsaved-source ()
  (mindmapper-agent-test-with-file "Root\n  A\n"
    (mindmapper-agent-test-with-stubs
      (with-current-buffer source
        (goto-char (point-max))
        (insert "  B\n")
        (set-buffer-modified-p t))
      (goto-char (mindmapper--find-path '(root 0)))
      (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) nil)))
        (should-error (mindmapper-agent-super-explain) :type 'user-error))
      (should (= 0 (length mindmapper-agent-test-sent)))
      (with-current-buffer source
        (should (buffer-modified-p))))))

(ert-deftest mindmapper-agent-super-explain-saves-unsaved-source ()
  (mindmapper-agent-test-with-file "Root\n  A\n"
    (mindmapper-agent-test-with-stubs
      (with-current-buffer source
        (goto-char (point-max))
        (insert "  B\n")
        (set-buffer-modified-p t))
      (goto-char (mindmapper--find-path '(root 0)))
      (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t)))
        (mindmapper-agent-super-explain))
      (should (= 1 (length mindmapper-agent-test-sent)))
      (with-current-buffer source
        (should-not (buffer-modified-p)))
      (with-temp-buffer
        (insert-file-contents file)
        (should (string-match-p "  B" (buffer-string)))))))

(ert-deftest mindmapper-agent-super-explain-aslr-summaries ()
  "Explaining ASLR stores summaries inline and full text as D details."
  (mindmapper-agent-test-with-file "ASLR\n  seed\n"
    (mindmapper-agent-test-with-stubs
      (goto-char (mindmapper--find-path '(root)))
      (mindmapper-agent-super-explain)
      (should (string-match-p "Build a clean, navigable mindmap of ASLR"
                              (car mindmapper-agent-test-sent)))
      (mindmapper-agent-test-fire
       'agent-message-chunk
       '((:text-chunk . "ASLR: Randomizes memory layout to hinder exploits.\n  Detail: Detailed ASLR text.\n  Entropy: Number of random bits per mapping.\n    Detail: Detailed entropy text.\n  PIE: Loads executable at a random base.\n    Detail: Detailed PIE text.\n")))
      (mindmapper-agent-test-fire 'turn-complete)
      (with-temp-buffer
        (insert-file-contents file)
        (should (equal "ASLR: Randomizes memory layout to hinder exploits.\n  seed\n  Entropy: Number of random bits per mapping.\n  PIE: Loads executable at a random base.\n"
                       (buffer-string))))
      (let ((details (mindmapper--read-details file)))
        (should (= 3 (hash-table-count details)))
        (should (equal "Detailed ASLR text."
                       (gethash '("ASLR: Randomizes memory layout to hinder exploits.")
                                details)))))))

(ert-deftest mindmapper-agent-append-explanation-updates-label ()
  (mindmapper-agent-test-with-file "Root\n  A\n"
    (mindmapper-agent-test-with-stubs
      (should (eq (lookup-key mindmapper-map-mode-map "?")
                  #'mindmapper-agent-append-explanation))
      (goto-char (mindmapper--find-path '(root 0)))
      (mindmapper-agent-append-explanation)
      (should (string-match-p "What is Root › A?" (car mindmapper-agent-test-sent)))
      (should (string-match-p "10–20 words" (car mindmapper-agent-test-sent)))
      (mindmapper-agent-test-fire
       'agent-message-chunk
       '((:text-chunk . "A short concrete explanation of the node.")))
      (mindmapper-agent-test-fire 'turn-complete)
      (with-temp-buffer
        (insert-file-contents file)
        (should (equal "Root\n  A: A short concrete explanation of the node.\n"
                       (buffer-string))))
      (should (mindmapper--path-for-labels
               '("Root" "A: A short concrete explanation of the node."))))))

(ert-deftest mindmapper-agent-prefix-question-expands-two-levels ()
  "C-u ? asks for a simple mindmap and expands it at most two levels deep."
  (mindmapper-agent-test-with-file "Root\n  A\n"
    (mindmapper-agent-test-with-stubs
      (goto-char (mindmapper--find-path '(root 0)))
      (mindmapper-agent-append-explanation '(4))
      (should (string-match-p "Build a compact, navigable mindmap of A"
                              (car mindmapper-agent-test-sent)))
      (should (string-match-p "Definition:"
                              (car mindmapper-agent-test-sent)))
      (should (string-match-p "at most 2 levels"
                              (car mindmapper-agent-test-sent)))
      (should-not (string-match-p "{NODE}"
                                  (car mindmapper-agent-test-sent)))
      (mindmapper-agent-test-fire
       'agent-message-chunk
       '((:text-chunk . "A\n  L1\n    L2\n      L3\n        L4\n          L5\n            L6\n")))
      (mindmapper-agent-test-fire 'turn-complete)
      (with-temp-buffer
        (insert-file-contents file)
        (should (equal "Root\n  A\n    L1\n      L2\n"
                       (buffer-string)))))))

(ert-deftest mindmapper-agent-add-example-inserts-child ()
  (mindmapper-agent-test-with-file "Root\n  A\n"
    (mindmapper-agent-test-with-stubs
      (goto-char (mindmapper--find-path '(root 0)))
      (mindmapper-agent-add-example)
      (should (string-match-p "Give one concrete example of A"
                              (car mindmapper-agent-test-sent)))
      (should (string-match-p "one to three example child nodes"
                              (car mindmapper-agent-test-sent)))
      (mindmapper-agent-test-fire
       'agent-message-chunk
       '((:text-chunk . "A\n  Example one: A concrete case.\n    Detail: Longer example detail.\n  Example two: Another case.\n")))
      (mindmapper-agent-test-fire 'turn-complete)
      (with-temp-buffer
        (insert-file-contents file)
        (should (equal "Root\n  A\n    Example one: A concrete case.\n    Example two: Another case.\n"
                       (buffer-string))))
      (let ((details (mindmapper--read-details file)))
        (should (= 1 (hash-table-count details)))
        (should (equal "Longer example detail."
                       (gethash '("Root" "A"
                                  "Example one: A concrete case.")
                                details)))))))

(ert-deftest mindmapper-agent-follow-up-node-adds-two-levels ()
  (mindmapper-agent-test-with-file "Root\n  A\n"
    (mindmapper-agent-test-with-stubs
      (should (eq (lookup-key mindmapper-map-mode-map "i")
                  #'mindmapper-agent-follow-up-node))
      (goto-char (mindmapper--find-path '(root 0)))
      (cl-letf (((symbol-function 'read-string)
                 (lambda (&rest _) "")))
        (mindmapper-agent-follow-up-node nil))
      (should (string-match-p "mindmap of A, as complete as possible" (car mindmapper-agent-test-sent)))
      (should (string-match-p "mindmap of A, as complete as possible" (car mindmapper-agent-test-sent)))
      (should (string-match-p "as complete as possible"
                              (car mindmapper-agent-test-sent)))
      (mindmapper-agent-test-fire
       'agent-message-chunk
       '((:text-chunk . "A\n  B: New detail.\n    C: Deeper detail.\n")))
      (mindmapper-agent-test-fire 'turn-complete)
      (with-temp-buffer
        (insert-file-contents file)
        (should (equal "Root\n  A\n    B: New detail.\n      C: Deeper detail.\n"
                       (buffer-string)))))))

(ert-deftest mindmapper-agent-follow-up-node-custom-prompts ()
  (mindmapper-agent-test-with-file "Root\n  A\n"
    (mindmapper-agent-test-with-stubs
      (goto-char (mindmapper--find-path '(root 0)))
      (let ((answers '("" "Add one concrete command.")))
        (cl-letf (((symbol-function 'read-string)
                   (lambda (&rest _) (pop answers))))
          (mindmapper-agent-follow-up-node '(4))))
      (should (string-match-p "Additional instructions" (car mindmapper-agent-test-sent)))
      (should (string-match-p "Add one concrete command"
                              (car mindmapper-agent-test-sent))))))

(ert-deftest mindmapper-agent-follow-up-node-prefix-empty-targets-point ()
  "C-u i with an empty child answer inserts below the node at point."
  (mindmapper-agent-test-with-file "Root\n  A\n"
    (mindmapper-agent-test-with-stubs
      (goto-char (mindmapper--find-path '(root 0)))
      (let ((answers '("" "Add one concrete command.")))
        (cl-letf (((symbol-function 'read-string)
                   (lambda (&rest _) (pop answers))))
          (mindmapper-agent-follow-up-node '(4))))
      (should (string-match-p "mindmap of A, as complete as possible" (car mindmapper-agent-test-sent)))
      (mindmapper-agent-test-fire
       'agent-message-chunk
       '((:text-chunk . "A\n  B: New detail.\n")))
      (mindmapper-agent-test-fire 'turn-complete)
      (with-temp-buffer
        (insert-file-contents file)
        (should (equal "Root\n  A\n    B: New detail.\n"
                       (buffer-string)))))))

(ert-deftest mindmapper-agent-follow-up-node-strips-echoed-child ()
  "An answer that repeats the target inside itself does not clone the target."
  (mindmapper-agent-test-with-file "Root\n  A\n"
    (mindmapper-agent-test-with-stubs
      (goto-char (mindmapper--find-path '(root 0)))
      (cl-letf (((symbol-function 'read-string)
                 (lambda (&rest _) "")))
        (mindmapper-agent-follow-up-node nil))
      (mindmapper-agent-test-fire
       'agent-message-chunk
       '((:text-chunk . "A\n  A\n    B: New detail.\n")))
      (mindmapper-agent-test-fire 'turn-complete)
      (with-temp-buffer
        (insert-file-contents file)
        (should (equal "Root\n  A\n    B: New detail.\n"
                       (buffer-string)))))))

(ert-deftest mindmapper-agent-follow-up-node-strips-multiple-echoed-roots ()
  "A second top-level echo of the target is spliced instead of cloned."
  (mindmapper-agent-test-with-file "Root\n  A\n"
    (mindmapper-agent-test-with-stubs
      (goto-char (mindmapper--find-path '(root 0)))
      (cl-letf (((symbol-function 'read-string)
                 (lambda (&rest _) "")))
        (mindmapper-agent-follow-up-node nil))
      (mindmapper-agent-test-fire
       'agent-message-chunk
       '((:text-chunk . "A: Summary.\nB: New detail.\n")))
      (mindmapper-agent-test-fire 'turn-complete)
      (with-temp-buffer
        (insert-file-contents file)
        (should (equal "Root\n  A\n    B: New detail.\n"
                       (buffer-string)))))))

(ert-deftest mindmapper-agent-follow-up-node-targets-child ()
  (mindmapper-agent-test-with-file "Root\n  A\n    B\n"
    (mindmapper-agent-test-with-stubs
      (goto-char (mindmapper--find-path '(root 0)))
      (cl-letf (((symbol-function 'read-string)
                 (lambda (&rest _) "B")))
        (mindmapper-agent-follow-up-node nil))
      (should (string-match-p "mindmap of B, as complete as possible" (car mindmapper-agent-test-sent)))
      (should (string-match-p "You are an expert in Root › A › B"
                              (car mindmapper-agent-test-sent)))
      (mindmapper-agent-test-fire
       'agent-message-chunk
       '((:text-chunk . "B\n  C: New detail.\n")))
      (mindmapper-agent-test-fire 'turn-complete)
      (with-temp-buffer
        (insert-file-contents file)
        (should (equal "Root\n  A\n    B\n      C: New detail.\n"
                       (buffer-string)))))))

(ert-deftest mindmapper-agent-super-explain-depth-prefix ()
  (mindmapper-agent-test-with-file "Root\n  A\n"
    (mindmapper-agent-test-with-stubs
      (goto-char (mindmapper--find-path '(root 0)))
      (mindmapper-agent-super-explain 3)
      (should (= 1 (length mindmapper-agent-test-sent)))
      (should-not (string-match-p "Depth:" (car mindmapper-agent-test-sent)))
      (mindmapper-agent-test-fire
       'agent-message-chunk
       '((:text-chunk . "A\n  B\n    C\n      D\n        E\n")))
      (mindmapper-agent-test-fire 'turn-complete)
      (with-temp-buffer
        (insert-file-contents file)
        (should (equal "Root\n  A\n    B\n      C\n        D\n"
                       (buffer-string)))))))

(ert-deftest mindmapper-agent-super-explain-empty-answer-is-reported ()
  (mindmapper-agent-test-with-file "Root\n  A\n"
    (mindmapper-agent-test-with-stubs
      (goto-char (mindmapper--find-path '(root 0)))
      (mindmapper-agent-super-explain)
      (let ((messages nil))
        (cl-letf (((symbol-function 'message)
                   (lambda (fmt &rest args)
                     (push (apply #'format fmt args) messages))))
          (mindmapper-agent-test-fire
           'agent-message-chunk '((:text-chunk . "")))
          (mindmapper-agent-test-fire 'turn-complete))
        (should (seq-some (lambda (msg)
                            (string-match-p "no parseable mind map" msg))
                          messages))
        (should-not (seq-some (lambda (msg)
                                (string-match-p "wrong-type" msg))
                              messages))))))

(ert-deftest mindmapper-agent-super-explain-minibuffer-shows-depth ()
  (mindmapper-agent-test-with-file "Root\n  A\n"
    (mindmapper-agent-test-with-stubs
      (goto-char (mindmapper--find-path '(root 0)))
      (let ((answers '("B" ""))
            (prompts nil))
        (cl-letf (((symbol-function 'read-string)
                   (lambda (prompt &rest _)
                     (push prompt prompts)
                     (pop answers))))
          (mindmapper-agent-super-explain '(4)))
        (should (string-match-p "depth: unbounded"
                                (car (last prompts))))))))

(ert-deftest mindmapper-agent-super-explain-many ()
  (mindmapper-agent-test-with-file "Root\n  A\n"
    (mindmapper-agent-test-with-stubs
      (goto-char (mindmapper--find-path '(root 0)))
      (let ((answers '("B" "C" "")))
        (cl-letf (((symbol-function 'read-string)
                   (lambda (&rest _) (pop answers))))
          (mindmapper-agent-super-explain '(4))))
      (should (= 1 (length mindmapper-agent-test-sent)))
      (should (string-match-p "Build a clean, navigable mindmap of B"
                              (car mindmapper-agent-test-sent)))
      (let ((line (car-safe (buffer-local-value 'mode-line-process view))))
        (should (string-match-p "Queued: C"
                                (get-text-property 0 'help-echo line))))
      (mindmapper-agent-test-fire
       'agent-message-chunk
       '((:text-chunk . "B\n  B leaf\n")))
      (mindmapper-agent-test-fire 'turn-complete)
      (should (= 2 (length mindmapper-agent-test-sent)))
      (should (string-match-p "Build a clean, navigable mindmap of C"
                              (car mindmapper-agent-test-sent)))
      (mindmapper-agent-test-fire
       'agent-message-chunk
       '((:text-chunk . "C\n  C leaf\n")))
      (mindmapper-agent-test-fire 'turn-complete)
      (with-temp-buffer
        (insert-file-contents file)
        (should (equal "Root\n  A\n    B\n      B leaf\n    C\n      C leaf\n"
                       (buffer-string))))
      (should (= 0 (hash-table-count (mindmapper--read-details file)))))))

(ert-deftest mindmapper-agent-super-explain-root ()
  (mindmapper-agent-test-with-file "Root\n  A\n    A1\n"
    (mindmapper-agent-test-with-stubs
      (goto-char (mindmapper--find-path '(root 0 0)))
      (let ((answers '("B" "")))
        (cl-letf (((symbol-function 'read-string)
                   (lambda (&rest _) (pop answers))))
          (mindmapper-agent-super-explain '(16))))
      (should (string-match-p "Build a clean, navigable mindmap of B"
                              (car mindmapper-agent-test-sent)))
      (should-not (string-match-p "Root › A"
                                  (car mindmapper-agent-test-sent)))
      (mindmapper-agent-test-fire
       'agent-message-chunk
       '((:text-chunk . "B\n  B leaf\n")))
      (mindmapper-agent-test-fire 'turn-complete)
      (with-temp-buffer
        (insert-file-contents file)
        (should (equal "Root\n  A\n    A1\n  B\n    B leaf\n"
                       (buffer-string))))
      (should (= 0 (hash-table-count (mindmapper--read-details file)))))))

(ert-deftest mindmapper-agent-super-explain-from-file ()
  (let ((listfile (make-temp-file "mindmapper-nodes-" nil ".txt")))
    (unwind-protect
        (progn
          (write-region "B\nC\n\n# comment\nB\n" nil listfile nil 'silent)
          (mindmapper-agent-test-with-file "Root\n  A\n    A1\n"
            (mindmapper-agent-test-with-stubs
              (should (eq (lookup-key mindmapper-map-mode-map (kbd "C-c C-x"))
                          #'mindmapper-agent-super-explain-from-file))
              (goto-char (mindmapper--find-path '(root 0 0)))
              (mindmapper-agent-super-explain-from-file listfile)
              (should (= 1 (length mindmapper-agent-test-sent)))
              (should (string-match-p "Build a clean, navigable mindmap of B"
                                      (car mindmapper-agent-test-sent)))
              (mindmapper-agent-test-fire
               'agent-message-chunk
               '((:text-chunk . "B\n  B leaf\n")))
              (mindmapper-agent-test-fire 'turn-complete)
              (should (= 2 (length mindmapper-agent-test-sent)))
              (should (string-match-p "Build a clean, navigable mindmap of C"
                                      (car mindmapper-agent-test-sent)))
              (mindmapper-agent-test-fire
               'agent-message-chunk
               '((:text-chunk . "C\n  C leaf\n")))
              (mindmapper-agent-test-fire 'turn-complete)
              (with-temp-buffer
                (insert-file-contents file)
                (should (equal "Root\n  A\n    A1\n  B\n    B leaf\n  C\n    C leaf\n"
                               (buffer-string))))
              (should (= 0 (hash-table-count
                            (mindmapper--read-details file)))))))
      (delete-file listfile))))

(ert-deftest mindmapper-agent-queues-with-hover-help ()
  (mindmapper-agent-test-with-file "Root\n  A\n  B\n"
    (mindmapper-agent-test-with-stubs
      (goto-char (mindmapper--find-path '(root 0)))
      (mindmapper-agent-detail-child)
      (let ((line (car-safe (buffer-local-value 'mode-line-process view))))
        (should (string-match-p "Expanding: A"
                                (get-text-property 0 'help-echo line))))
      (goto-char (mindmapper--find-path '(root 1)))
      (mindmapper-agent-detail-child)
      (should (= 1 (length mindmapper-agent-test-sent)))
      (let ((line (car-safe (buffer-local-value 'mode-line-process view))))
        (let ((help (get-text-property 0 'help-echo line)))
          (should (string-match-p "Expanding: A" help))
          (should (string-match-p "Queued: B" help))
          (should-not (string-match-p "\n" help))))
      (mindmapper-agent-test-fire
       'agent-message-chunk
       '((:text-chunk . "A is the A service. Example: a.")))
      (mindmapper-agent-test-fire 'turn-complete)
      (should (= 2 (length mindmapper-agent-test-sent)))
      (should (string-match-p "mindmap of B, as complete as possible"
                              (car mindmapper-agent-test-sent)))
      (let ((line (car-safe (buffer-local-value 'mode-line-process view))))
        (should (string-match-p "Expanding: B"
                                (get-text-property 0 'help-echo line))))
      (mindmapper-agent-test-fire
       'agent-message-chunk
       '((:text-chunk . "B is the B service. Example: b.")))
      (mindmapper-agent-test-fire 'turn-complete)
      (with-temp-buffer
        (insert-file-contents file)
        (should (equal "Root\n  A\n  B\n" (buffer-string))))
      (let ((details (mindmapper--read-details file)))
        (should (equal "A is the A service. Example: a."
                       (gethash '("Root" "A") details)))
        (should (equal "B is the B service. Example: b."
                       (gethash '("Root" "B") details)))))))

(provide 'mindmapper-agent-test)
;;; mindmapper-agent-test.el ends here
