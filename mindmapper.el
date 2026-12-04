;;; mindmapper.el --- Browse and fold text mind maps  -*- lexical-binding: t; -*-

;; Author: Serban Dobrau
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1"))
;; Keywords: outlines, tools
;; URL: https://example.invalid/mindmapper

;;; Commentary:

;; A mind map is a plain text outline indented with spaces:
;;
;;     Common Web Vulnerabilities
;;       Injection
;;         SQL injection
;;           Types
;;             Union-based (in-band)
;;
;; `mindmapper-mode' visits such files.  It derives from `outline-mode',
;; so `TAB' folds and unfolds branches and `S-TAB' cycles the whole map.
;;
;; `C-c C-v' renders the same map into a separate buffer in
;; `mindmapper-map-mode': a compact, multi-column, box-drawing view.  In
;; that buffer `TAB' collapses and expands the node at point and the
;; columns are re-balanced after every change, so folded maps stay
;; short and wide instead of growing tall.

;;; Code:

(require 'button)
(require 'cl-lib)
(require 'imenu)
(require 'outline)
(require 'subr-x)
(require 'text-property-search)

(defgroup mindmapper nil
  "Browse and fold text mind maps."
  :group 'tools
  :prefix "mindmapper-")

(defcustom mindmapper-indent 2
  "Indentation step, in columns, of mind map outlines."
  :type 'integer
  :safe #'integerp)

(defcustom mindmapper-columns 3
  "Default number of panels in the rendered map."
  :type 'integer
  :safe #'integerp)

(defcustom mindmapper-column-gap 4
  "Number of blank columns between rendered panels."
  :type 'integer
  :safe #'integerp)

(defcustom mindmapper-max-label-width 30
  "Maximum width of a node label before it wraps, in columns.
Long labels continue on the following lines.  Set to nil to let labels
span the full width."
  :type '(choice (const :tag "No wrapping" nil) integer)
  :safe (lambda (value) (or (null value) (integerp value))))

(defcustom mindmapper-width-increment 10
  "Columns added or removed by `mindmapper-increase-width' and `-decrease-width'."
  :type 'integer
  :safe #'integerp)

(defcustom mindmapper-detail-display 'popup
  "How `mindmapper-show-detail' presents detail data.
`popup' reuses the agent answer popup child frame; `buffer' opens a
read-only buffer instead."
  :type '(choice (const :tag "Popup" popup)
                 (const :tag "Buffer" buffer))
  :group 'mindmapper)

(defcustom mindmapper-delete-confirm t
  "Whether `mindmapper-delete-node' asks for confirmation.
The deletion edits the mind map file immediately, so confirmation is on
by default."
  :type 'boolean
  :safe #'booleanp)

(defcustom mindmapper-auto-expand-node t
  "Whether moving point to a different node expands it automatically.
When non-nil, switching to another node folds every other branch and
opens the new node one level, the same way `mindmapper-toggle-node'
does when it expands a branch."
  :type 'boolean
  :safe #'booleanp)

(defcustom mindmapper-code-block-languages
  '(("text" . fundamental-mode)
    ("emacs-lisp" . emacs-lisp-mode)
    ("python" . python-mode)
    ("bash" . sh-mode)
    ("shell" . sh-mode)
    ("sh" . sh-mode)
    ("c" . c-mode)
    ("c++" . c++-mode)
    ("javascript" . js-mode)
    ("js" . js-mode)
    ("typescript" . typescript-mode)
    ("json" . js-json-mode)
    ("yaml" . yaml-mode)
    ("sql" . sql-mode)
    ("html" . html-mode)
    ("css" . css-mode)
    ("ruby" . ruby-mode)
    ("go" . go-mode)
    ("rust" . rust-mode)
    ("java" . java-mode)
    ("markdown" . markdown-mode)
    ("diff" . diff-mode))
  "Languages offered when adding a code block.
Each entry maps a language name to the major mode used to fontify its
code.  Unknown names fall back to `fundamental-mode'."
  :type '(alist :key-type string :value-type symbol)
  :group 'mindmapper)

(defcustom mindmapper-code-block-tab-width 4
  "Number of spaces used when expanding tabs in a code block."
  :type 'integer
  :safe #'integerp
  :group 'mindmapper)

(defcustom mindmapper-code-block-hover-delay 2
  "Seconds to hover over a code block before showing its popup."
  :type 'number
  :group 'mindmapper)

(defface mindmapper-root
  '((t :inherit bold :foreground "goldenrod"))
  "Face for the root node."
  :group 'mindmapper)

(defface mindmapper-branch
  '((t :inherit default))
  "Face for nodes in the rendered map."
  :group 'mindmapper)

(defface mindmapper-node
  '((t :foreground "forest green"))
  "Face for unkeyed node labels in the rendered map."
  :group 'mindmapper)

(defface mindmapper-bookmark
  '((t :inherit bold :foreground "dodger blue" :underline t))
  "Face for bookmarked nodes in the rendered map."
  :group 'mindmapper)

(defface mindmapper-processing
  '((t :inherit bold :foreground "black" :background "gold"))
  "Face for nodes with an agent request in progress."
  :group 'mindmapper)

(defface mindmapper-dimmed
  '((t :inherit shadow :foreground "gray50"))
  "Face for nodes outside the focused subtree."
  :group 'mindmapper)

(defface mindmapper-rule
  '((t :inherit shadow))
  "Face for the horizontal rule below the root."
  :group 'mindmapper)

(defface mindmapper-marker
  '((t :inherit warning))
  "Face for the marker shown on collapsed nodes."
  :group 'mindmapper)

(defface mindmapper-detail
  '((t :inherit bold :foreground "dodger blue"))
  "Face for the D marker shown on nodes with detail data."
  :group 'mindmapper)

(defface mindmapper-code
  '((t :inherit bold :foreground "medium purple"))
  "Face for the C marker shown on code nodes."
  :group 'mindmapper)

(defface mindmapper-code-block
  '((t :inherit fixed-pitch))
  "Base face for code lines in a rendered code block."
  :group 'mindmapper)

(defface mindmapper-label-key
  '((t :foreground "orange"))
  "Face for the key part before a colon in a rendered node label."
  :group 'mindmapper)

(defvar mindmapper-focus-mode nil
  "Non-nil when the rendered map dims everything outside the focused subtree.")

(defvar-local mindmapper--focused-path nil
  "Path of the focused node in the current rendered map.")

(defvar mindmapper--code-block-hover-timer nil
  "Timer waiting to show a code block popup on hover.")

(defvar mindmapper--code-block-hover-path nil
  "Path whose code block popup is pending or showing.")

(defvar mindmapper--code-block-hover-popup nil
  "Non-nil when the visible popup was opened by code block hover.")

;;; Nodes and parsing

(cl-defstruct (mindmapper-node (:constructor mindmapper-node-create))
  "A single mind map node."
  label children)

(defun mindmapper-node-leaf-p (node)
  "Return non-nil if NODE has no children."
  (null (mindmapper-node-children node)))

(defun mindmapper-parse-string (string)
  "Parse STRING as an indented mind map and return its root node.
Indentation is significant: a line indented deeper than the previous
one is its child, a line at the same depth is a sibling, and a less
indented line closes one or more levels.  The map must have exactly one
root node."
  (let ((stack nil)
        (root nil)
        (line-number 0))
    (dolist (line (split-string string "\n"))
      (setq line-number (1+ line-number))
      (let ((trimmed (string-trim-right line)))
        (unless (string-empty-p trimmed)
          (when (string-match-p "\t" trimmed)
            (user-error "Tab character on line %d; use spaces" line-number))
          (let* ((indent (- (length trimmed)
                            (length (string-trim-left trimmed))))
                 (label (string-trim-left trimmed))
                 (node (mindmapper-node-create :label label :children nil)))
            (while (and stack (>= (caar stack) indent))
              (pop stack))
            (if (null stack)
                (if root
                    (user-error "More than one root node (line %d)" line-number)
                  (setq root node))
              (let ((parent (cdar stack)))
                (setf (mindmapper-node-children parent)
                      (append (mindmapper-node-children parent) (list node)))))
            (push (cons indent node) stack)))))
    (or root (user-error "Empty mind map"))))

(defun mindmapper-count-nodes (tree)
  "Return the number of nodes in TREE, including the root."
  (1+ (cl-loop for child in (mindmapper-node-children tree)
               sum (mindmapper-count-nodes child))))

(defun mindmapper-parse-file (file)
  "Parse FILE as a mind map and return its root node."
  (with-temp-buffer
    (insert-file-contents file)
    (mindmapper-parse-string (buffer-string))))

;;; Rendering

(defconst mindmapper--root-path '(root)
  "Path of the root node.  Paths are lists of child indices.")

(defvar-local mindmapper--label-width nil
  "Buffer-local label width set by the width commands.
When nil, `mindmapper-max-label-width' is used.")

(defvar-local mindmapper--marked nil
  "Hash table of paths marked for `mindmapper-move-marked-nodes'.")

(defvar-local mindmapper--tree nil
  "Root node of the map shown in the current buffer.")

(defvar-local mindmapper--details nil
  "Hash table of node detail texts, keyed by label paths.")

(defvar-local mindmapper--code-blocks nil
  "Hash table of code block entries, keyed by label paths.")

(defvar-local mindmapper--tags nil
  "Hash table of node tag lists, keyed by label paths.")

(defvar-local mindmapper--bookmarks nil
  "Hash table of bookmarked label paths in the current map.")

(defvar-local mindmapper--processing-label nil
  "Node label whose agent request is currently running, if any.")

(defvar-local mindmapper--code-font-cache nil
  "Cache of fontified code-block lines in the current rendered map.")

(defvar-local mindmapper-detail--context nil
  "Node context for the detail buffer being viewed.")

(defun mindmapper--path-labels (path)
  "Return the labels from the root down to PATH."
  (let ((node mindmapper--tree)
        (labels (list (mindmapper-node-label mindmapper--tree))))
    (dolist (index (cdr path))
      (setq node (nth index (mindmapper-node-children node)))
      (push (mindmapper-node-label node) labels))
    (nreverse labels)))

(defun mindmapper--child-path (path index)
  "Return the path of child INDEX of the node at PATH."
  (append path (list index)))

(defun mindmapper--code-block-at (path)
  "Return the code block entry at PATH, or nil."
  (and mindmapper--tree
       mindmapper--code-blocks
       (gethash (mindmapper--path-labels path) mindmapper--code-blocks)))

(defun mindmapper--collapsed-p (node path collapsed)
  "Return non-nil if NODE at PATH is collapsed and has children."
  (and (gethash path collapsed)
       (not (mindmapper-node-leaf-p node))))

(defun mindmapper--wrap-text (text width)
  "Split TEXT into lines of at most WIDTH columns.
Break at spaces; a word longer than WIDTH is split.  When WIDTH is nil
or non-positive, return TEXT as a single line."
  (if (or (not width) (<= width 0) (<= (length text) width))
      (list text)
    (let ((words (split-string text " " t))
          (lines nil)
          (current ""))
      (dolist (word words)
        (while (> (length word) width)
          (unless (string-empty-p current)
            (push current lines)
            (setq current ""))
          (push (substring word 0 width) lines)
          (setq word (substring word width)))
        (cond
         ((string-empty-p current)
          (setq current word))
         ((<= (+ (length current) 1 (length word)) width)
          (setq current (concat current " " word)))
         (t
          (push current lines)
          (setq current word))))
      (unless (string-empty-p current)
        (push current lines))
      (nreverse lines))))

(defun mindmapper--path-prefix-p (prefix path)
  "Return non-nil when PREFIX is PATH or one of its ancestors."
  (and (<= (length prefix) (length path))
       (equal prefix (cl-subseq path 0 (length prefix)))))

(defun mindmapper--focus-face (path face)
  "Return FACE for PATH, or the dimmed face outside the focused subtree."
  (if (and mindmapper-focus-mode
           mindmapper--focused-path
           (not (mindmapper--path-prefix-p mindmapper--focused-path path)))
      'mindmapper-dimmed
    face))

(defun mindmapper--code-block-language (label)
  "Return the language of code block LABEL, or nil if LABEL is not one.
LABEL is a code block when it is `Code' or `Code: LANGUAGE'."
  (when (string-match "\\`Code\\(?::[[:space:]]*\\(.*\\)\\)?\\'" label)
    (let ((language (match-string 1 label)))
      (if (or (null language) (string-empty-p (string-trim language)))
          "text"
        (string-trim language)))))

(defun mindmapper--code-line-text (label)
  "Return code line LABEL without its `| ' source marker."
  (cond
   ((string= label "|") "")
   ((string-prefix-p "| " label) (substring label 2))
   (t label)))

(defun mindmapper--code-mode (language)
  "Return the major mode used to fontify LANGUAGE."
  (let* ((entry (assoc language mindmapper-code-block-languages))
         (mode (cdr entry)))
    (cond
     ((and mode (fboundp mode)) mode)
     ((let ((candidate (intern-soft (concat language "-mode"))))
        (and candidate (fboundp candidate)))
      (intern-soft (concat language "-mode")))
     (t 'fundamental-mode))))

(defun mindmapper--fontify-code-block-1 (language lines)
  "Fontify LINES as LANGUAGE and return propertized line strings."
  (let ((mode (mindmapper--code-mode language)))
    (condition-case nil
        (let ((inhibit-message t))
          (with-temp-buffer
            (insert (mapconcat #'identity lines "\n"))
            (delay-mode-hooks (funcall mode))
            (font-lock-ensure)
            (goto-char (point-min))
            (let (result)
              (dotimes (_ (length lines))
                (let ((line (buffer-substring (line-beginning-position)
                                              (line-end-position))))
                  (add-face-text-property 0 (length line)
                                          'mindmapper-code-block t line)
                  (push line result))
                (forward-line 1))
              (nreverse result))))
      (error
       (mapcar (lambda (line)
                 (let ((copy (copy-sequence line)))
                   (add-face-text-property 0 (length copy)
                                           'mindmapper-code-block t copy)
                   copy))
               lines)))))

(defun mindmapper--fontify-code-block (language labels)
  "Return fontified display lines for code block LABELS in LANGUAGE."
  (let* ((lines (mapcar #'mindmapper--code-line-text labels))
         (key (cons language lines))
         (cache (if (hash-table-p mindmapper--code-font-cache)
                    mindmapper--code-font-cache
                  (setq mindmapper--code-font-cache
                        (make-hash-table :test 'equal)))))
    (or (gethash key cache)
        (puthash key (mindmapper--fontify-code-block-1 language lines)
                 cache))))

(defun mindmapper--label-lines (node path collapsed face &optional code-display)
  "Return NODE's label as one or more propertized lines.
The label wraps at `mindmapper-max-label-width'.  A collapsed branch
gets a trailing marker on its last line.  CODE-DISPLAY, when non-nil,
is an already fontified code line that replaces the node label."
  (let* ((raw-label (mindmapper-node-label node))
         (key-match (string-match "\\`\\([^:\n]+?\\):" raw-label))
         (key-end (and key-match (match-end 1)))
         (face (mindmapper--focus-face path face))
         (node-face (mindmapper--focus-face path 'mindmapper-node))
         (processing (and mindmapper--processing-label
                          (string= raw-label mindmapper--processing-label)))
         (bookmarked (and mindmapper--bookmarks
                          (gethash (mindmapper--path-labels path)
                                   mindmapper--bookmarks)))
         (label-face (cond
                      ((eq face 'mindmapper-dimmed) 'mindmapper-dimmed)
                      (processing
                       (cons 'mindmapper-processing
                             (if (listp face) face (list face))))
                      (bookmarked
                       (cons 'mindmapper-bookmark
                             (if (listp face) face (list face))))
                      (key-match face)
                      (t (cons node-face
                               (if (listp face) face (list face))))))
         (marker-face (mindmapper--focus-face path 'mindmapper-marker))
         (detail-face (mindmapper--focus-face path 'mindmapper-detail))
         (code-face (mindmapper--focus-face path 'mindmapper-code))
         (key-face (mindmapper--focus-face path 'mindmapper-label-key))
         (label (if code-display
                    (copy-sequence code-display)
                  (propertize raw-label
                              'face label-face 'mindmapper-path path))))
    (unless (or code-display (eq label-face 'mindmapper-dimmed))
      (when key-end
        (put-text-property 0 key-end 'face
                           (cons key-face
                                 (if (listp label-face)
                                     label-face
                                   (list label-face)))
                           label)))
    (when (and code-display (> (length label) 0))
      (put-text-property 0 (length label) 'mindmapper-path path label))
    (let* ((pieces (if code-display
                       (list label)
                     (mindmapper--wrap-text
                      label
                      (or mindmapper--label-width mindmapper-max-label-width))))
         (last-index (1- (length pieces)))
         (folded (mindmapper--collapsed-p node path collapsed))
         (marked (and mindmapper--marked
                      (gethash path mindmapper--marked)))
         (detail (and mindmapper--details
                      (gethash (mindmapper--path-labels path)
                               mindmapper--details)))
         (code-block (and (null code-display)
                          (or (mindmapper--code-block-at path)
                              (mindmapper--code-block-language raw-label)))))
    (cl-loop for piece in pieces
             for index from 0
             collect (let ((line piece))
                       (when (and marked (zerop index))
                         (setq line
                               (concat (propertize "* "
                                                   'face marker-face
                                                   'mindmapper-path path)
                                       line)))
                       (when (and code-block (= index last-index))
                         (setq line
                               (concat line
                                       (propertize " C"
                                                   'face code-face
                                                   'mindmapper-path path))))
                       (when (and detail
                                  (not (string-empty-p detail))
                                  (= index last-index))
                         (setq line
                               (concat line
                                       (propertize " D"
                                                   'face detail-face
                                                   'mindmapper-path path))))
                       (if (and folded (= index last-index))
                           (concat line
                                   (propertize " ▸"
                                               'face marker-face
                                               'mindmapper-path path))
                           line))))))

(defun mindmapper--child-lines (node path collapsed prefix)
  "Return the rendered lines for NODE's children using PREFIX."
  (let* ((lines nil)
         (index 0)
         (children (mindmapper-node-children node))
         (count (length children))
         (code-language (mindmapper--code-block-language
                         (mindmapper-node-label node)))
         (code-displays
          (and code-language
               (mindmapper--fontify-code-block
                code-language
                (mapcar #'mindmapper-node-label children)))))
    (dolist (child children)
      (let* ((child-path (mindmapper--child-path path index))
             (lastp (= index (1- count)))
             (connector (if lastp "└ " "├ "))
             (continuation (concat prefix (if lastp "  " "│ ")))
             (line-face (mindmapper--focus-face child-path 'default))
             (labels (mindmapper--label-lines
                      child child-path collapsed 'mindmapper-branch
                      (and code-displays (nth index code-displays)))))
        (setq lines
              (append lines
                      (list (concat (propertize prefix 'face line-face)
                                    (propertize connector 'face line-face)
                                    (car labels)))))
        (dolist (extra (cdr labels))
          (setq lines
                (append lines
                        (list (concat (propertize continuation 'face line-face)
                                      extra)))))
        (unless (or (gethash child-path collapsed)
                    (mindmapper-node-leaf-p child))
          (setq lines
                (append lines
                        (mindmapper--child-lines
                         child child-path collapsed continuation))))
        (setq index (1+ index))))
    lines))

(defun mindmapper--panel-lines (node path collapsed)
  "Return the lines of NODE rendered as a top-level panel."
  (let ((labels (mindmapper--label-lines node path collapsed
                                        'mindmapper-branch)))
    (if (or (mindmapper-node-leaf-p node)
            (gethash path collapsed))
        labels
      (append
       labels
       (mindmapper--child-lines node path collapsed "  ")))))

(defun mindmapper--partition (heights columns)
  "Split HEIGHTS into COLUMNS contiguous groups, minimising the tallest.
Return a list of conses (START . END) of panel indices."
  (let* ((n (length heights))
         (k (max 1 (min columns n)))
         (h (vconcat heights))
         (prefix (make-vector (1+ n) 0)))
    (dotimes (i n)
      (aset prefix (1+ i) (+ (aref prefix i) (aref h i))))
    (let ((dp (make-vector (1+ k) nil))
          (choice (make-vector (1+ k) nil)))
      (dotimes (j (1+ k))
        (aset dp j (make-vector (1+ n) most-positive-fixnum))
        (aset choice j (make-vector (1+ n) nil)))
      (aset (aref dp 0) 0 0)
      (cl-loop for j from 1 to k do
               (cl-loop for i from 1 to n do
                        (cl-loop for p from (1- j) to (1- i) do
                                 (let* ((previous (aref (aref dp (1- j)) p))
                                        (group (+ (- (aref prefix i)
                                                     (aref prefix p))
                                                  (1- (- i p))))
                                        (candidate (max previous group)))
                                   (when (< candidate (aref (aref dp j) i))
                                     (aset (aref dp j) i candidate)
                                     (aset (aref choice j) i p))))))
      (let ((ranges nil)
            (i n)
            (j k))
        (while (> j 0)
          (let ((p (aref (aref choice j) i)))
            (when (null p)
              (error "Cannot split %d panels into %d columns" n k))
            (push (cons p i) ranges)
            (setq i p
                  j (1- j))))
        ranges))))

(defun mindmapper--pad-right (string width)
  "Return STRING padded on the right with spaces up to WIDTH."
  (concat string (make-string (max 0 (- width (length string))) ?\s)))

(defun mindmapper--rstrip (string)
  "Return STRING with trailing spaces removed."
  (let ((end (length string)))
    (while (and (> end 0) (= (aref string (1- end)) ?\s))
      (setq end (1- end)))
    (substring string 0 end)))

(defun mindmapper--center (string width)
  "Return STRING padded on the left so that it is centred in WIDTH."
  (concat (make-string (max 0 (/ (- width (length string)) 2)) ?\s)
          string))

(defun mindmapper--join-row (columns widths row)
  "Join the ROW-th line of each of COLUMNS, padded to WIDTHS."
  (let ((gap (make-string mindmapper-column-gap ?\s))
        (parts nil))
    (cl-loop for column in columns
             for width in widths
             do (push (mindmapper--pad-right (or (nth row column) "") width)
                      parts))
    (mindmapper--rstrip (mapconcat #'identity (nreverse parts) gap))))

(defun mindmapper--visible-count (node path collapsed)
  "Return the number of displayed nodes in NODE at PATH."
  (if (or (gethash path collapsed)
          (mindmapper-node-leaf-p node))
      1
    (let ((index 0)
          (total 1))
      (dolist (child (mindmapper-node-children node))
        (setq total (+ total
                       (mindmapper--visible-count
                        child (mindmapper--child-path path index) collapsed)))
        (setq index (1+ index)))
      total)))

(defun mindmapper-render-lines (tree collapsed columns)
  "Render TREE into a list of propertized lines.
COLLAPSED is a hash table of node paths that are folded.  COLUMNS is
the maximum number of panels to spread the first-level branches over."
  (if (gethash mindmapper--root-path collapsed)
      (mindmapper--label-lines tree mindmapper--root-path collapsed
                               'mindmapper-root)
    (let* ((root-lines (mindmapper--label-lines
                        tree mindmapper--root-path collapsed
                        'mindmapper-root))
           (panels
            (cl-loop for child in (mindmapper-node-children tree)
                     for index from 0
                     for path = (mindmapper--child-path mindmapper--root-path index)
                     collect (cons path
                                   (mindmapper--panel-lines child path collapsed))))
           (heights (mapcar (lambda (panel) (length (cdr panel))) panels))
           (ranges (mindmapper--partition heights columns))
           (groups (mapcar (lambda (range)
                             (cl-subseq panels (car range) (cdr range)))
                           ranges))
           (rendered (mapcar (lambda (group)
                               (let ((lines nil))
                                 (dolist (panel group)
                                   (when lines
                                     (setq lines (append lines (list ""))))
                                   (setq lines (append lines (cdr panel))))
                                 lines))
                             groups))
           (widths (mapcar (lambda (column)
                             (cl-loop for line in column
                                      maximize (length line)))
                           rendered))
           (total-width (+ (cl-reduce #'+ widths)
                           (* mindmapper-column-gap (1- (length rendered)))))
           (map-width (max total-width
                           (cl-loop for line in root-lines
                                    maximize (length line))))
           (header (mapcar (lambda (line)
                             (mindmapper--center line map-width))
                           root-lines))
           (rule (propertize (make-string map-width ?─)
                             'face 'mindmapper-rule))
           (height (cl-loop for column in rendered
                            maximize (length column))))
      (if (null panels)
          root-lines
        (append header
                (list rule)
                (cl-loop for row from 0 below height
                         collect (mindmapper--join-row
                                  rendered widths row)))))))

;;; The rendered map buffer

(defvar-local mindmapper--collapsed nil
  "Hash table of collapsed node paths in the current buffer.")

(defvar-local mindmapper--source nil
  "Source buffer the rendered map was built from.")

(defvar-local mindmapper--file nil
  "File the rendered map was built from, if any.")

(defvar-local mindmapper--columns nil
  "Number of panels requested for the current buffer.")

(defvar-local mindmapper--auto-expand-last nil
  "Path of the node last focused automatically in the current buffer.")

(defvar-local mindmapper--subtree-expand-state nil
  "Saved fold state for `mindmapper-toggle-subtree' in the current buffer.")


(defvar mindmapper-map-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map special-mode-map)
    map)
  "Keymap for `mindmapper-map-mode'.")

;;;###autoload
(define-derived-mode mindmapper-map-mode special-mode "Mindmap"
  "Major mode for a rendered, multi-column mind map.

\\{mindmapper-map-mode-map}"
  (setq-local truncate-lines t)
  (setq-local mindmapper--columns mindmapper-columns)
  (setq-local mindmapper--collapsed (make-hash-table :test 'equal))
  (add-hook 'post-command-hook #'mindmapper--auto-expand-at-point nil t)
  (add-hook 'post-command-hook #'mindmapper--focus-update nil t)
  (add-hook 'post-command-hook #'mindmapper--snap-point-to-node nil t))

(keymap-set mindmapper-map-mode-map "TAB" #'mindmapper-toggle-node)
(keymap-set mindmapper-map-mode-map "<backtab>" #'mindmapper-toggle-all)
(keymap-set mindmapper-map-mode-map "S-TAB" #'mindmapper-toggle-all)
(keymap-set mindmapper-map-mode-map "_" #'mindmapper-toggle-subtree)
(keymap-set mindmapper-map-mode-map "RET" #'mindmapper-toggle-node)
(keymap-set mindmapper-map-mode-map "j" #'mindmapper-jump-to-node)
(keymap-set mindmapper-map-mode-map "a" #'mindmapper-add-node)
(keymap-set mindmapper-map-mode-map "c" #'mindmapper-add-child-node)
(keymap-set mindmapper-map-mode-map "i" #'mindmapper-agent-follow-up-node)
(keymap-set mindmapper-map-mode-map "e" #'mindmapper-edit-node)
(keymap-set mindmapper-map-mode-map "C-s" #'mindmapper-search)
(keymap-set mindmapper-map-mode-map "C-x C-s" #'mindmapper-save)
(keymap-set mindmapper-map-mode-map "o" #'mindmapper-show-detail)
(keymap-set mindmapper-map-mode-map "m" #'mindmapper-toggle-mark)
(keymap-set mindmapper-map-mode-map "N" #'mindmapper-create-map)
(keymap-set mindmapper-map-mode-map "C-c C-k" #'mindmapper-agent-cancel)
(keymap-set mindmapper-map-mode-map "D" #'mindmapper-agent-detail-child)
(keymap-set mindmapper-map-mode-map "X" #'mindmapper-agent-super-explain)
(keymap-set mindmapper-map-mode-map "C-c C-x" #'mindmapper-agent-super-explain-from-file)
(keymap-set mindmapper-map-mode-map "F" #'mindmapper-focus-mode)
(keymap-set mindmapper-map-mode-map "t" #'mindmapper-tag-node)
(keymap-set mindmapper-map-mode-map "b" #'mindmapper-bookmark-node)
(keymap-set mindmapper-map-mode-map "M-g b" #'mindmapper-bookmark-jump)
(keymap-set mindmapper-map-mode-map "M-g i" #'mindmapper-imenu-or-tag-jump)
(keymap-set mindmapper-map-mode-map "r" #'mindmapper-move-marked-nodes)
(keymap-set mindmapper-map-mode-map "d" #'mindmapper-dig-node)
(keymap-set mindmapper-map-mode-map "x" #'mindmapper-delete-node)
(keymap-set mindmapper-map-mode-map "u" #'mindmapper-up-to-parent)
(keymap-set mindmapper-map-mode-map "n" #'mindmapper-next-node)
(keymap-set mindmapper-map-mode-map "p" #'mindmapper-previous-node)
(keymap-set mindmapper-map-mode-map "C-n" #'mindmapper-next-sibling)
(keymap-set mindmapper-map-mode-map "C-p" #'mindmapper-previous-sibling)
(keymap-set mindmapper-map-mode-map "C-f" #'mindmapper-next-sibling)
(keymap-set mindmapper-map-mode-map "C-b" #'mindmapper-previous-sibling)
(keymap-set mindmapper-map-mode-map "g" #'mindmapper-refresh)
(keymap-set mindmapper-map-mode-map "q" #'quit-window)
(keymap-set mindmapper-map-mode-map "+" #'mindmapper-increase-width)
(keymap-set mindmapper-map-mode-map "-" #'mindmapper-decrease-width)
(keymap-set mindmapper-map-mode-map ">" #'mindmapper-more-columns)
(keymap-set mindmapper-map-mode-map "<" #'mindmapper-fewer-columns)

(defun mindmapper--column-count ()
  "Return the effective number of panels for the current map."
  (let ((total (length (mindmapper-node-children mindmapper--tree))))
    (max 1 (min (or mindmapper--columns mindmapper-columns) total))))

(defun mindmapper--breadcrumb (path)
  "Return a readable breadcrumb for the node at PATH.
Return a dash when PATH no longer names a node."
  (if (null path)
      "—"
    (condition-case nil
        (let ((node mindmapper--tree)
              (parts (list (mindmapper-node-label mindmapper--tree))))
          (dolist (index (cdr path))
            (setq node (nth index (mindmapper-node-children node)))
            (push (mindmapper-node-label node) parts))
          (mapconcat #'identity (nreverse parts) " › "))
      (error "—"))))

(defun mindmapper--header (path)
  "Return the header line string for the current map and PATH."
  (format " %s    %d/%d nodes · %d cols"
          (mindmapper--breadcrumb path)
          (mindmapper--visible-count mindmapper--tree
                                     mindmapper--root-path
                                     mindmapper--collapsed)
          (mindmapper-count-nodes mindmapper--tree)
          (mindmapper--column-count)))

(defun mindmapper--path-at-point ()
  "Return the node path at point, or nil."
  (or (get-text-property (point) 'mindmapper-path)
      (and (> (point) (point-min))
           (get-text-property (1- (point)) 'mindmapper-path))))

(defun mindmapper--node-at (path)
  "Return the node at PATH in the current map."
  (let ((node mindmapper--tree))
    (dolist (index (cdr path))
      (setq node (nth index (mindmapper-node-children node))))
    (or node (user-error "No such node"))))

(defun mindmapper--find-path (path)
  "Return the buffer position where the node at PATH starts, or nil."
  (let ((position (point-min))
        (limit (point-max))
        (found nil))
    (while (and (< position limit) (not found))
      (if (equal (get-text-property position 'mindmapper-path) path)
          (setq found position)
        (setq position (next-single-property-change
                        position 'mindmapper-path nil limit))))
    found))

(defun mindmapper--nearest-node-position ()
  "Return the start of the nearest node label to point, or nil."
  (let* ((pos (point))
         (prev (save-excursion
                 (text-property-search-backward
                  'mindmapper-path nil
                  (lambda (_value value) value))))
         (next (save-excursion
                 (text-property-search-forward
                  'mindmapper-path nil
                  (lambda (_value value) value))))
         (prev-dist (and prev (max 0 (- pos (prop-match-end prev)))))
         (next-dist (and next (max 0 (- (prop-match-beginning next) pos)))))
    (cond
     ((and prev next)
      (if (<= prev-dist next-dist)
          (prop-match-beginning prev)
        (prop-match-beginning next)))
     (prev (prop-match-beginning prev))
     (next (prop-match-beginning next))
     (t nil))))

(defun mindmapper--snap-point-to-node ()
  "Move point to the nearest node when it is outside node text."
  (when (and (derived-mode-p 'mindmapper-map-mode)
             (not (bound-and-true-p isearch-mode))
             (not (mindmapper--path-at-point)))
    (let ((target (mindmapper--nearest-node-position)))
      (when target
        (goto-char target)))))

(defun mindmapper--redraw (&optional keep-path)
  "Redraw the map buffer, keeping point on KEEP-PATH when possible.
When focus mode is on, KEEP-PATH also becomes the focused subtree."
  (when (and mindmapper-focus-mode keep-path)
    (setq mindmapper--focused-path keep-path))
  (let* ((lines (mindmapper-render-lines
                 mindmapper--tree
                 mindmapper--collapsed
                 (mindmapper--column-count)))
         (text (concat (mapconcat #'identity lines "\n") "\n")))
    (let ((inhibit-read-only t))
      (erase-buffer)
      (insert text)
      (put-text-property (point-min) (point-max)
                         'help-echo #'mindmapper--code-block-help-echo))
    (setq header-line-format (mindmapper--header keep-path))
    (goto-char (or (and keep-path (mindmapper--find-path keep-path))
                   (point-min)))
    (setq mindmapper--auto-expand-last (mindmapper--path-at-point))))

(define-minor-mode mindmapper-focus-mode
  "Dim everything outside the node at point and its descendants.
Only the focused node and its visible subtree keep their normal faces;
ancestors, siblings and all other branches use `mindmapper-dimmed'.
The focus follows point as you navigate the rendered map."
  :lighter " Focus"
  (if (derived-mode-p 'mindmapper-map-mode)
      (progn
        (setq mindmapper--focused-path
              (and mindmapper-focus-mode (mindmapper--path-at-point)))
        (mindmapper--redraw (mindmapper--path-at-point)))
    (setq mindmapper-focus-mode nil)
    (user-error "Focus mode is only available in the rendered map")))

(defun mindmapper--focus-update ()
  "Move the focus to the node at point when it changes."
  (when (and mindmapper-focus-mode
             (derived-mode-p 'mindmapper-map-mode))
    (let ((path (mindmapper--path-at-point)))
      (when (and path (not (equal path mindmapper--focused-path)))
        ;; Preserve the previous auto-expand marker across the focus
        ;; redraw so the post-command hook still opens the new node.
        (let ((last mindmapper--auto-expand-last))
          (setq mindmapper--focused-path path)
          (mindmapper--redraw path)
          (setq mindmapper--auto-expand-last last))))))

(defun mindmapper-toggle-node ()
  "Collapse or expand the node at point.
Collapsing folds just that branch.  Expanding opens the node and its
direct children only: every other branch is folded, so the map shows
one level around the node instead of the whole subtree."
  (interactive)
  (let ((path (mindmapper--path-at-point)))
    (unless path
      (user-error "Point is not on a node"))
    (when (mindmapper-node-leaf-p (mindmapper--node-at path))
      (user-error "Leaf node: nothing to fold"))
    (if (gethash path mindmapper--collapsed)
        (mindmapper--focus-path path)
      (puthash path t mindmapper--collapsed))
    (mindmapper--redraw path)))

(defun mindmapper--collapsed-frontier (node path)
  "Return folded branch paths at the shallowest depth below NODE at PATH."
  (let ((best-depth nil)
        (frontier nil))
    (cl-labels ((walk (n p depth)
                  (when (and (> depth 0)
                             (gethash p mindmapper--collapsed)
                             (not (mindmapper-node-leaf-p n)))
                    (cond
                     ((or (null best-depth) (< depth best-depth))
                      (setq best-depth depth
                            frontier (list p)))
                     ((= depth best-depth)
                      (push p frontier))))
                  (unless (gethash p mindmapper--collapsed)
                    (let ((index 0))
                      (dolist (child (mindmapper-node-children n))
                        (walk child (mindmapper--child-path p index)
                              (1+ depth))
                        (setq index (1+ index)))))))
      (walk node path 0))
    (nreverse frontier)))

(defun mindmapper--open-one-level (path)
  "Open the node at PATH and fold its direct children.
This reveals exactly the next generation of descendants."
  (remhash path mindmapper--collapsed)
  (let ((node (mindmapper--node-at path))
        (index 0))
    (dolist (child (mindmapper-node-children node))
      (let ((child-path (mindmapper--child-path path index)))
        (unless (mindmapper-node-leaf-p child)
          (puthash child-path t mindmapper--collapsed)))
      (setq index (1+ index)))))

(defun mindmapper-dig-node ()
  "Dig one more level into the subtree at point.
Each press opens every folded branch at the shallowest level still
folded below the node, so descendants are revealed one generation at a
time.  A folded node is opened itself first."
  (interactive)
  (let ((path (mindmapper--path-at-point)))
    (unless path
      (user-error "Point is not on a node"))
    (let ((node (mindmapper--node-at path)))
      (cond
       ((mindmapper-node-leaf-p node)
        (message "Leaf node: nothing to dig into"))
       ((gethash path mindmapper--collapsed)
        (mindmapper--open-one-level path)
        (mindmapper--redraw path))
       (t
        (let ((frontier (mindmapper--collapsed-frontier node path)))
          (if (null frontier)
              (message "Already fully expanded")
            (dolist (folded frontier)
              (mindmapper--open-one-level folded))
            (mindmapper--redraw path))))))))

(defun mindmapper--search-scope (path)
  "Return the node path that limits a subtree search from PATH.
This is PATH's parent, except that a first-level branch searches
itself so the scope never widens to the whole map."
  (cond
   ((null path) mindmapper--root-path)
   ((equal path mindmapper--root-path) mindmapper--root-path)
   (t (let ((parent (butlast path)))
        (if (or (null parent)
                (equal parent mindmapper--root-path))
            path
          parent)))))

(defun mindmapper--search-accepts-p (scope beg end)
  "Return non-nil when the match BEG..END is inside SCOPE's subtree.
Requires both ends of the match to sit on the same node's label, so a
match cannot run from one node (or panel) into another."
  (let ((start-path (get-text-property beg 'mindmapper-path))
        (end-path (get-text-property (max beg (1- end)) 'mindmapper-path)))
    (and start-path
         end-path
         (equal start-path end-path)
         (mindmapper--path-prefix-p scope start-path))))

(defun mindmapper--search-nodes (scope)
  "Run isearch, accepting only matches on node text inside SCOPE."
  (let ((isearch-filter-predicate
         (lambda (beg end)
           (mindmapper--search-accepts-p scope beg end))))
    (isearch-forward)))

(defun mindmapper--search-subtree ()
  "Run isearch, accepting only node text inside the enclosing branch."
  (mindmapper--search-nodes
   (mindmapper--search-scope (mindmapper--path-at-point))))

(defun mindmapper-search (arg)
  "Search node text in this map.
Matches on tree connectors, whitespace, headers and rules are ignored,
so point always lands on a node label.  With a prefix argument, also
limit the search to the enclosing branch: the parent of the node at
point and everything below it, excluding sibling branches."
  (interactive "P")
  (mindmapper--search-nodes
   (if arg
       (mindmapper--search-scope (mindmapper--path-at-point))
     mindmapper--root-path)))

(defun mindmapper--subtree-paths (node path)
  "Return PATH and the paths of all NODE's descendants."
  (let (paths)
    (cl-labels ((walk (n p)
                  (push p paths)
                  (let ((index 0))
                    (dolist (child (mindmapper-node-children n))
                      (walk child (mindmapper--child-path p index))
                      (setq index (1+ index))))))
      (walk node path))
    (nreverse paths)))

(defun mindmapper-toggle-mark ()
  "Mark or unmark the node at point and all of its subnodes.
Every marked node shows a *, and `mindmapper-move-marked-nodes' still
moves the outermost marked node of a marked subtree as one unit."
  (interactive)
  (let ((path (mindmapper--path-at-point)))
    (unless path
      (user-error "Point is not on a node"))
    (when (equal path mindmapper--root-path)
      (user-error "Cannot mark the root node"))
    (unless mindmapper--marked
      (setq-local mindmapper--marked (make-hash-table :test 'equal)))
    (let* ((node (mindmapper--node-at path))
           (paths (mindmapper--subtree-paths node path))
           (removing (gethash path mindmapper--marked)))
      (dolist (p paths)
        (if removing
            (remhash p mindmapper--marked)
          (puthash p t mindmapper--marked)))
      (message "%s %s (%d node(s))"
               (if removing "Unmarked" "Marked")
               (mindmapper-node-label node)
               (length paths))))
  (mindmapper--redraw (mindmapper--path-at-point)))

(defun mindmapper--marked-paths ()
  "Return valid marked paths, dropping marks nested under other marks."
  (let ((paths nil))
    (when mindmapper--marked
      (maphash (lambda (path _value)
                 (when (and (not (equal path mindmapper--root-path))
                            (ignore-errors (mindmapper--node-at path) t))
                   (push path paths)))
               mindmapper--marked))
    (let ((sorted (sort paths (lambda (a b) (< (length a) (length b)))))
          (result nil))
      (dolist (path sorted)
        (unless (cl-some (lambda (other)
                           (mindmapper--path-prefix-p other path))
                         result)
          (push path result)))
      (nreverse result))))

(defun mindmapper--move-nodes-to (nodes dest-labels)
  "Move NODES, a list of label paths, under the node DEST-LABELS.
The source file is edited and saved; every view is refreshed."
  (let ((source (mindmapper--live-source)))
    (unless source
      (user-error "Source buffer is gone"))
    (with-current-buffer source
      (when (buffer-modified-p)
        (user-error "Source buffer has unsaved changes; save it first"))
      (when (buffer-file-name source)
        (revert-buffer t t t))
      (let ((records nil))
        (dolist (labels nodes)
          (mindmapper--source-goto-node labels)
          (let* ((beg (line-beginning-position))
                 (end (mindmapper--source-subtree-end
                       (current-indentation))))
            (push (list beg end (current-indentation)
                        (buffer-substring-no-properties beg end))
                  records)))
        ;; Delete from the bottom so the earlier positions stay valid.
        (dolist (record (sort (copy-sequence records)
                              (lambda (a b) (> (car a) (car b)))))
          (delete-region (nth 0 record) (nth 1 record)))
        ;; Re-find the destination, which may have shifted.
        (mindmapper--source-goto-node dest-labels)
        (let* ((dest-indent (current-indentation))
               (insert-at (mindmapper--source-subtree-end dest-indent)))
          (goto-char insert-at)
          (dolist (record (sort records (lambda (a b) (< (car a) (car b)))))
            (let* ((text (nth 3 record))
                   (delta (- (+ dest-indent mindmapper-indent)
                             (nth 2 record)))
                   (start (point)))
              (unless (eq (aref text (1- (length text))) ?\n)
                (setq text (concat text "\n")))
              (insert text)
              (when (/= delta 0)
                (indent-rigidly start (max start (1- (point))) delta))))))
      (when (buffer-file-name source)
        (save-buffer))
      (mindmapper--refresh-views))
    (dolist (old nodes)
      (let ((new (append dest-labels (list (car (last old))))))
        (mindmapper--remap-details old new)
        (mindmapper--remap-code-blocks old new)
        (mindmapper--remap-tags old new)
        (mindmapper--remap-bookmarks old new)))
    (condition-case err
        (let ((path (mindmapper--path-for-labels dest-labels)))
          (mindmapper--focus-path path)
          (mindmapper--redraw path))
      (error (message "mindmapper: %S" err)))))

(defun mindmapper-move-marked-nodes ()
  "Move the marked nodes under a node chosen with imenu completion."
  (interactive)
  (let ((marked (mindmapper--marked-paths)))
    (unless marked
      (user-error "No nodes are marked"))
    (let* ((candidates
            (cl-remove-if
             (lambda (entry)
               (let ((path (append (cdr entry) nil)))
                 (cl-some (lambda (m)
                            (mindmapper--path-prefix-p m path))
                          marked)))
             (mindmapper--node-alist)))
           (imenu-space-replacement " ")
           (entry (and candidates
                       (imenu--completion-buffer
                        candidates "Move to node: "))))
      (unless (consp entry)
        (user-error "No destination selected"))
      (let* ((dest (append (cdr entry) nil))
             (moving (cl-remove-if
                      (lambda (path) (equal (butlast path) dest))
                      marked)))
        (unless moving
          (user-error "Marked nodes are already under that node"))
        (let ((node-paths (mapcar #'mindmapper--path-labels moving))
              (dest-labels (mindmapper--path-labels dest)))
          (mindmapper--move-nodes-to node-paths dest-labels)
          (message "Moved %d node(s)" (length moving)))))))

(defun mindmapper--clean-label (label)
  "Return LABEL trimmed, with tabs and newlines folded into spaces."
  (string-trim (replace-regexp-in-string "[\t\n\r]+" " " (or label ""))))

(defun mindmapper--focus-labels (labels)
  "Focus the node named by LABELS and return its path."
  (let ((path (mindmapper--path-for-labels labels)))
    (mindmapper--focus-path path)
    (mindmapper--redraw path)
    path))

(defun mindmapper--insert-node (label)
  "Append a new top-level node labelled LABEL and save the source.
Return the new node's label path.  The node is a child of the map's
root, not of the node at point."
  (let ((root-label (mindmapper-node-label mindmapper--tree))
        (source (mindmapper--live-source)))
    (unless source
      (user-error "Source buffer is gone"))
    (with-current-buffer source
      (when (buffer-modified-p)
        (user-error "Source buffer has unsaved changes; save it first"))
      (when (buffer-file-name source)
        (revert-buffer t t t))
      (goto-char (point-max))
      (unless (bolp)
        (insert "\n"))
      (insert (make-string mindmapper-indent ?\s) label "\n")
      (when (buffer-file-name source)
        (save-buffer))
      (mindmapper--refresh-views))
    (list root-label label)))

(defun mindmapper--insert-child-node (label)
  "Insert LABEL as the last child of the node at point and save.
Return the new node's label path."
  (let* ((parent-labels (mindmapper--path-labels
                         (mindmapper--path-at-point)))
         (source (mindmapper--live-source)))
    (unless source
      (user-error "Source buffer is gone"))
    (with-current-buffer source
      (when (buffer-modified-p)
        (user-error "Source buffer has unsaved changes; save it first"))
      (when (buffer-file-name source)
        (revert-buffer t t t))
      (mindmapper--source-goto-node parent-labels)
      (let* ((indent (current-indentation))
             (end (mindmapper--source-subtree-end indent)))
        (goto-char end)
        (unless (bolp)
          (insert "\n"))
        (insert (make-string (+ indent mindmapper-indent) ?\s)
                label "\n"))
      (when (buffer-file-name source)
        (save-buffer))
      (mindmapper--refresh-views))
    (append parent-labels (list label))))

(defun mindmapper--insert-sibling-node (label)
  "Insert LABEL as the next sibling of the node at point and save.
Return the new node's label path."
  (unless (mindmapper--path-at-point)
    (user-error "Point is not on a node"))
  (let* ((labels (mindmapper--path-labels
                  (mindmapper--path-at-point)))
         (source (mindmapper--live-source)))
    (when (= (length labels) 1)
      (user-error "Cannot add a sibling to the root node"))
    (unless source
      (user-error "Source buffer is gone"))
    (with-current-buffer source
      (when (buffer-modified-p)
        (user-error "Source buffer has unsaved changes; save it first"))
      (when (buffer-file-name source)
        (revert-buffer t t t))
      (mindmapper--source-goto-node labels)
      (let* ((indent (current-indentation))
             (end (mindmapper--source-subtree-end indent)))
        (goto-char end)
        (unless (bolp)
          (insert "\n"))
        (insert (make-string indent ?\s) label "\n"))
      (when (buffer-file-name source)
        (save-buffer))
      (mindmapper--refresh-views))
    (append (butlast labels) (list label))))

(defun mindmapper--count-tree (nodes)
  "Return the number of nodes in NODES."
  (cl-loop for (_label . children) in nodes
           sum (1+ (mindmapper--count-tree children))))

(defun mindmapper--insert-tree-lines (nodes indent)
  "Insert NODES at INDENT, recursively."
  (dolist (node nodes)
    (insert (make-string indent ?\s) (car node) "\n")
    (mindmapper--insert-tree-lines (cdr node) (+ indent mindmapper-indent))))

(defun mindmapper--explanation-label-p (label)
  "Return non-nil when LABEL starts with \"Explanation:\" or \"Detail:\"."
  (or (string-prefix-p "Explanation:" label)
      (string-prefix-p "Detail:" label)))

(defun mindmapper--explanation-text (label)
  "Return LABEL without its \"Explanation:\" or \"Detail:\" prefix."
  (cond
   ((string-prefix-p "Explanation:" label)
    (string-trim (substring label (length "Explanation:"))))
   ((string-prefix-p "Detail:" label)
    (string-trim (substring label (length "Detail:"))))
   (t label)))

(defun mindmapper--split-first-explanation (children)
  "Split the first explanation leaf off CHILDREN.
Return (TEXT . REST).  TEXT is nil when the first child is not a leaf."
  (let ((first (car children)))
    (if (and first
             (null (cdr first))
             (mindmapper--explanation-label-p (car first)))
        (cons (mindmapper--explanation-text (car first))
              (cdr children))
      (cons nil children))))

(defun mindmapper--extract-explanation-details (nodes)
  "Extract first-child explanation leaves from NODES.
Return (CLEAN-NODES . DETAILS), where DETAILS is an alist of relative
label paths to explanation text."
  (let (details)
    (cl-labels ((walk (node path)
                  (let* ((label (car node))
                         (split (mindmapper--split-first-explanation
                                 (cdr node)))
                         (text (car split))
                         (children (cdr split)))
                    (when text
                      (push (cons (append path (list label)) text)
                            details))
                    (cons label
                          (mapcar (lambda (child)
                                    (walk child (append path (list label))))
                                  children)))))
      (cons (mapcar (lambda (node) (walk node nil)) nodes)
            (nreverse details)))))

(defun mindmapper--store-details (file entries)
  "Store ENTRIES, an alist of label paths to text, in FILE's sidecar."
  (when (and file entries)
    (let ((table (mindmapper--read-details file)))
      (dolist (entry entries)
        (puthash (car entry) (cdr entry) table))
      (mindmapper--write-details file table))))

(defun mindmapper--insert-node-tree
    (parent-labels nodes &optional file parent-detail raw)
  "Insert NODES as children of the node named PARENT-LABELS.
FILE is used when the current buffer has no view source.
PARENT-DETAIL, when non-nil, is stored as the parent's detail.  First
child explanation leaves in NODES become details for their parents and
are not inserted as nodes.  RAW means insert every node label as-is and
do not extract explanation or detail nodes.  The source file is saved.
Return the number of inserted nodes."
  (let* ((leading (and (not raw)
                       nodes
                       (null (cdr (car nodes)))
                       (mindmapper--explanation-label-p (caar nodes))
                       (mindmapper--explanation-text (caar nodes))))
         (nodes (if leading (cdr nodes) nodes))
         (parent-detail (and (not raw) (or parent-detail leading)))
         (extracted (if raw
                        (cons nodes nil)
                      (mindmapper--extract-explanation-details nodes)))
         (clean (car extracted))
         (entries (mapcar (lambda (entry)
                            (cons (append parent-labels (car entry))
                                  (cdr entry)))
                          (cdr extracted)))
         (source (or (mindmapper--live-source)
                     (and file
                          (file-readable-p file)
                          (find-file-noselect file)))))
    (when parent-detail
      (push (cons parent-labels parent-detail) entries))
    (when (and (null clean) (null entries))
      (user-error "No nodes to insert"))
    (when clean
      (unless source
        (user-error "Source buffer is gone"))
      (with-current-buffer source
        (when (buffer-modified-p)
          (user-error "Source buffer has unsaved changes; save it first"))
        (when (buffer-file-name source)
          (revert-buffer t t t))
        (mindmapper--source-goto-node parent-labels)
        (let* ((indent (current-indentation))
               (end (mindmapper--source-subtree-end indent)))
          (goto-char end)
          (unless (bolp)
            (insert "\n"))
          (mindmapper--insert-tree-lines clean (+ indent mindmapper-indent)))
        (when (buffer-file-name source)
          (save-buffer))))
    (mindmapper--store-details
     (or (and source (buffer-file-name source)) file)
     entries)
    (mindmapper--refresh-views)
    (mindmapper--count-tree clean)))

(defun mindmapper--tree-to-string (root)
  "Serialize ROOT, a (LABEL . CHILDREN) node, as mind map text."
  (with-temp-buffer
    (mindmapper--insert-tree-lines (list root) 0)
    (buffer-string)))

(defun mindmapper--rename-node (label)
  "Rename the node at point to LABEL and save the source file.
Return the node's new label path."
  (let* ((labels (mindmapper--path-labels (mindmapper--path-at-point)))
         (source (mindmapper--live-source)))
    (unless source
      (user-error "Source buffer is gone"))
    (with-current-buffer source
      (when (buffer-modified-p)
        (user-error "Source buffer has unsaved changes; save it first"))
      (when (buffer-file-name source)
        (revert-buffer t t t))
      (mindmapper--source-goto-node labels)
      (let ((beg (+ (line-beginning-position) (current-indentation))))
        (delete-region beg (line-end-position))
        (insert label))
      (when (buffer-file-name source)
        (save-buffer))
      (mindmapper--refresh-views))
    (let ((new (append (butlast labels) (list label))))
      (when (and mindmapper--processing-label
                 (string= mindmapper--processing-label
                          (car (last labels))))
        (setq mindmapper--processing-label label))
      (mindmapper--remap-details labels new)
      (mindmapper--remap-code-blocks labels new)
      (mindmapper--remap-tags labels new)
      (mindmapper--remap-bookmarks labels new)
      new)))

(defun mindmapper--refresh-current-view ()
  "Reparse and redraw the current rendered map from its source."
  (when (derived-mode-p 'mindmapper-map-mode)
    (mindmapper-refresh)))

(defvar-local mindmapper-code-edit--result nil
  "Text collected by `mindmapper--read-code-block'.")

(defvar mindmapper-code-edit-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map text-mode-map)
    (keymap-set map "C-c C-c" #'mindmapper-code-edit-finish)
    (keymap-set map "C-c C-k" #'mindmapper-code-edit-cancel)
    map)
  "Keymap for `mindmapper-code-edit-mode'.")

(define-derived-mode mindmapper-code-edit-mode text-mode "Mindmap-Code"
  "Major mode for entering a mind map code block.
Type or paste the code, then press \\[mindmapper-code-edit-finish] to
insert it or \\[mindmapper-code-edit-cancel] to cancel."
  (setq-local indent-tabs-mode nil)
  (setq-local header-line-format
              " Code block — C-c C-c to insert, C-c C-k to cancel"))

(defun mindmapper-code-edit-finish ()
  "Finish entering the current code block."
  (interactive)
  (setq mindmapper-code-edit--result
        (string-trim-right
         (buffer-substring-no-properties (point-min) (point-max))
         "\n"))
  (exit-recursive-edit))

(defun mindmapper-code-edit-cancel ()
  "Cancel entering the current code block."
  (interactive)
  (setq mindmapper-code-edit--result nil)
  (exit-recursive-edit))

(defun mindmapper--read-code-block-name ()
  "Prompt for a code block node name, defaulting to \"Code\"."
  (let ((name (string-trim
               (read-string "Code block name (RET for Code): "))))
    (if (string-empty-p name) "Code" name)))

(defun mindmapper--read-code-language ()
  "Prompt for and return the language of a new code block.
An empty answer means plain text."
  (let ((language (completing-read
                   "Code language (RET for text): "
                   (mapcar #'car mindmapper-code-block-languages)
                   nil nil)))
    (if (string-empty-p language) "text" language)))

(defun mindmapper--read-code-block (&optional language)
  "Read a code block from a temporary buffer.
LANGUAGE, when non-nil, is shown in the header line.  Return the code
text, or nil when the user cancels."
  (let ((buffer (get-buffer-create "*Mindmap Code Block*"))
        result)
    (with-current-buffer buffer
      (erase-buffer)
      (mindmapper-code-edit-mode)
      (setq mindmapper-code-edit--result nil)
      (setq-local header-line-format
                  (format " Code block (%s) — C-c C-c to insert, C-c C-k to cancel"
                          (or language "text")))
      (switch-to-buffer buffer)
      (unwind-protect
          (recursive-edit)
        (setq result
              (buffer-local-value 'mindmapper-code-edit--result buffer))
        (when (buffer-live-p buffer)
          (kill-buffer buffer))))
    result))

(defun mindmapper--add-code-block (childp)
  "Prompt for and attach a code block to a node.
When CHILDP is non-nil, insert the node under the node at point;
otherwise insert it as a new top-level branch.  The code itself is kept
in the map's `.code' sidecar and shown on hover."
  (when (and childp (not (mindmapper--path-at-point)))
    (user-error "Point is not on a node"))
  (let* ((name (mindmapper--read-code-block-name))
         (language (mindmapper--read-code-language))
         (code (mindmapper--read-code-block language)))
    (when (null code)
      (user-error "Code block cancelled"))
    (when (string-empty-p (string-trim code))
      (user-error "The code block is empty"))
    (setq code (replace-regexp-in-string
                "\t" (make-string mindmapper-code-block-tab-width ?\s)
                code))
    (let* ((source (mindmapper--live-source))
           (file (or mindmapper--file
                     (and source (buffer-file-name source)))))
      (unless file
        (user-error "The mind map is not visiting a file"))
      (let ((labels (if childp
                        (mindmapper--insert-child-node name)
                      (mindmapper--insert-node name))))
        (mindmapper--set-code-block file labels language code)
        (mindmapper--refresh-current-view)
        (mindmapper--focus-labels labels)
        (message "Added \"%s\" code block (%s, %d line(s))"
                 name language (length (split-string code "\n")))))))

(defun mindmapper-add-node (&optional arg)
  "Add a new top-level node, prompting for its label.
The node becomes a child of the map's root, not of the node at point.
With prefix ARG, prompt for a code block instead."
  (interactive "P")
  (if arg
      (mindmapper--add-code-block nil)
    (let ((label (mindmapper--clean-label (read-string "New node: "))))
      (when (string-empty-p label)
        (user-error "A node needs a label"))
      (let ((labels (mindmapper--insert-node label)))
        (mindmapper--refresh-current-view)
        (mindmapper--focus-labels labels))
      (message "Added \"%s\"" label))))

(defun mindmapper-add-child-node (&optional arg)
  "Add a child under the node at point, prompting for its label.
With prefix ARG, prompt for a code block under the node at point."
  (interactive "P")
  (if (and arg (not (stringp arg)))
      (mindmapper--add-code-block t)
    (let ((label (if (stringp arg)
                     arg
                   (read-string "New child: "))))
      (setq label (mindmapper--clean-label label))
      (when (string-empty-p label)
        (user-error "A node needs a label"))
      (unless (mindmapper--path-at-point)
        (user-error "Point is not on a node"))
      (let ((labels (mindmapper--insert-child-node label)))
        (mindmapper--refresh-current-view)
        (mindmapper--focus-labels labels))
      (message "Added \"%s\"" label))))

(defun mindmapper-add-sibling-node (label)
  "Add a sibling after the node at point, prompting for its label."
  (interactive
   (list (read-string "New sibling: ")))
  (setq label (mindmapper--clean-label label))
  (when (string-empty-p label)
    (user-error "A node needs a label"))
  (unless (mindmapper--path-at-point)
    (user-error "Point is not on a node"))
  (let ((labels (mindmapper--insert-sibling-node label)))
    (mindmapper--refresh-current-view)
    (mindmapper--focus-labels labels))
  (message "Added sibling \"%s\"" label))

(defun mindmapper-edit-node (label)
  "Rename the node at point to LABEL in the mind map file."
  (interactive
   (let ((path (mindmapper--path-at-point)))
     (unless path
       (user-error "Point is not on a node"))
     (list (read-string "Rename node: "
                        (mindmapper-node-label (mindmapper--node-at path))))))
  (setq label (mindmapper--clean-label label))
  (when (string-empty-p label)
    (user-error "A node needs a label"))
  (mindmapper--focus-labels (mindmapper--rename-node label))
  (message "Renamed to \"%s\"" label))

(defun mindmapper--collapse-branches (node path)
  "Collapse every branch below NODE at PATH."
  (let ((index 0))
    (dolist (child (mindmapper-node-children node))
      (let ((child-path (mindmapper--child-path path index)))
        (unless (mindmapper-node-leaf-p child)
          (puthash child-path t mindmapper--collapsed)
          (mindmapper--collapse-branches child child-path)))
      (setq index (1+ index)))))

(defun mindmapper--focus-path (path)
  "Fold everything except PATH and its immediate children.
Every branch in the map is collapsed; the ancestors of PATH and PATH
itself are then opened, so only PATH's direct children show.  PATH's
children keep their own branches folded."
  (clrhash mindmapper--collapsed)
  (mindmapper--collapse-branches mindmapper--tree mindmapper--root-path)
  (let ((current mindmapper--root-path))
    (remhash current mindmapper--collapsed)
    (dolist (index (cdr path))
      (setq current (append current (list index)))
      (remhash current mindmapper--collapsed))))

(defun mindmapper--path-for-labels (labels)
  "Return the node path for LABELS, a list of labels from the root down."
  (let ((node mindmapper--tree)
        (path mindmapper--root-path))
    (dolist (label (cdr labels) path)
      (let ((index (cl-position label (mindmapper-node-children node)
                                :test #'string=
                                :key #'mindmapper-node-label)))
        (unless index
          (user-error "Cannot find node %S" label))
        (setq node (nth index (mindmapper-node-children node))
              path (append path (list index)))))))

(defun mindmapper--auto-expand-at-point ()
  "Focus the node at point when point has moved to a different node."
  (when mindmapper-auto-expand-node
    (let ((path (mindmapper--path-at-point)))
      (when (and path
                 (not (equal path mindmapper--auto-expand-last)))
        (mindmapper--focus-path path)
        (mindmapper--redraw path)))))

(defun mindmapper-focus-node (path)
  "Fold everything except PATH and its immediate children, then redraw."
  (interactive
   (list (or (mindmapper--path-at-point)
             (user-error "Point is not on a node"))))
  (mindmapper--focus-path path)
  (mindmapper--redraw path))

(defun mindmapper--node-alist ()
  "Return an alist of (FULL-PATH . PATH-VECTOR) for every node.
FULL-PATH joins the labels from the root with \"›\", so each completion
candidate shows the node's whole branch of the tree."
  (let ((entries nil))
    (cl-labels ((walk (node path)
                  (push (cons (mindmapper--breadcrumb path)
                              (vconcat path))
                        entries)
                  (let ((index 0))
                    (dolist (child (mindmapper-node-children node))
                      (walk child (mindmapper--child-path path index))
                      (setq index (1+ index))))))
      (walk mindmapper--tree mindmapper--root-path))
    (nreverse entries)))

(defun mindmapper--subtree-alist (node path)
  "Return imenu entries for NODE at PATH and all its descendants."
  (let ((entries nil))
    (cl-labels ((walk (n p)
                  (push (cons (mindmapper--breadcrumb p)
                              (vconcat p))
                        entries)
                  (let ((index 0))
                    (dolist (child (mindmapper-node-children n))
                      (walk child (mindmapper--child-path p index))
                      (setq index (1+ index))))))
      (walk node path))
    (nreverse entries)))

(defun mindmapper-jump-to-subtree ()
  "Jump to the current node or one of its descendants.
Completion uses imenu and shows only the current subtree."
  (interactive)
  (let* ((path (or (mindmapper--path-at-point)
                   (user-error "Point is not on a node")))
         (node (mindmapper--node-at path))
         (imenu-space-replacement " "))
    (let ((entry (imenu--completion-buffer
                  (mindmapper--subtree-alist node path)
                  "Jump in subtree: ")))
      (unless (consp entry)
        (user-error "No node selected"))
      (let ((path (append (cdr entry) nil)))
        (mindmapper--focus-path path)
        (mindmapper--redraw path)))))

(defun mindmapper-jump-to-node ()
  "Jump to a node chosen from the whole map.
Completion uses imenu and shows every node by its full path from the
root.  The chosen node is unfolded together with its ancestors, and the
rest of the map is folded."
  (interactive)
  (let ((imenu-space-replacement " "))
    (let ((entry (imenu--completion-buffer (mindmapper--node-alist)
                                           "Jump to node: ")))
      (unless (consp entry)
        (user-error "No node selected"))
      (let ((path (append (cdr entry) nil)))
        (mindmapper--focus-path path)
        (mindmapper--redraw path)))))

(defun mindmapper--entries-to-tree (entries)
  "Build a node tree from (INDENT . LABEL) ENTRIES."
  (let ((stack nil)
        (roots nil))
    (dolist (entry entries (nreverse roots))
      (let ((node (cons (cdr entry) nil))
            (indent (car entry)))
        (while (and stack (>= (caar stack) indent))
          (pop stack))
        (if stack
            (setcdr (cdar stack)
                    (append (cdr (cdar stack)) (list node)))
          (push node roots))
        (push (cons indent node) stack)))))

(defun mindmapper--markdown-to-tree (text)
  "Parse markdown TEXT into a list of mind map nodes.
Headers become nodes according to their level; paragraphs, bullet lists
and fenced code blocks become their descendants."
  (let ((lines (split-string
                (replace-regexp-in-string "\t" "  " (or text "")) "\n"))
        (entries nil)
        (level 0)
        (paragraph nil)
        (in-code nil)
        (code-lines nil)
        (code-base 0)
        (code-language nil))
    (cl-labels
        ((content-indent () (* level 2))
         (flush-paragraph ()
           (when paragraph
             (let ((label (string-trim
                           (mapconcat #'identity (nreverse paragraph) " "))))
               (unless (string-empty-p label)
                 (push (cons (content-indent) label) entries)))
             (setq paragraph nil)))
         (flush-code ()
           (when code-lines
             (push (cons code-base
                         (if (string-empty-p (or code-language ""))
                             "Code"
                           (format "Code: %s" code-language)))
                   entries)
             (dolist (line (nreverse code-lines))
               (let ((label (string-trim line)))
                 (unless (string-empty-p label)
                   (push (cons (+ code-base 2) label) entries))))
             (setq code-lines nil
                   code-language nil))))
      (dolist (line lines)
        (cond
         ((string-match "\\`\\s-*```\\(.*\\)\\'" line)
          (if in-code
              (progn
                (setq in-code nil)
                (flush-code))
            (flush-paragraph)
            (setq in-code t
                  code-base (content-indent)
                  code-language (string-trim (match-string 1 line)))))
         (in-code
          (push line code-lines))
         ((string-match "\\`\\(#+\\)\\s-+\\(.+\\)\\'" line)
          (flush-paragraph)
          (let* ((new-level (length (match-string 1 line)))
                 (label (string-trim
                         (replace-regexp-in-string
                          "\\s-*#+\\s-*\\'" "" (match-string 2 line)))))
            (setq level new-level)
            (unless (string-empty-p label)
              (push (cons (* 2 (1- new-level)) label) entries))))
         ((string-match-p "\\`\\s-*$" line)
          (flush-paragraph))
         ((string-match
           "\\`\\(\\s-*\\)\\(?:[-*+•]\\|[0-9]+[.)]\\)\\s-+\\(.+\\)\\'" line)
          (flush-paragraph)
          (let* ((spaces (length (match-string 1 line)))
                 (bullet-level (/ spaces 2))
                 (label (string-trim (match-string 2 line))))
            (unless (string-empty-p label)
              (push (cons (+ (content-indent) (* 2 bullet-level))
                          label)
                    entries))))
         (t
          (push (replace-regexp-in-string "\\`\\s-*>+\\s-*" "" line)
                paragraph))))
      (flush-paragraph)
      (when in-code
        (flush-code))
      (mindmapper--entries-to-tree (nreverse entries)))))

(defun mindmapper--indented-to-tree (text)
  "Parse plain indented mind map TEXT into nodes."
  (let (entries)
    (dolist (line (split-string (or text "") "\n"))
      (let ((trimmed (string-trim-right line)))
        (unless (string-empty-p trimmed)
          (push (cons (- (length trimmed)
                         (length (string-trim-left trimmed)))
                      (string-trim-left trimmed))
                entries))))
    (mindmapper--entries-to-tree (nreverse entries))))

(defun mindmapper--fenced-content (text)
  "Return the fenced blocks in TEXT, or TEXT when there are none."
  (if (not (string-match-p "```" (or text "")))
      text
    (let ((in-fence nil)
          (chunks nil))
      (dolist (line (split-string text "\n"))
        (cond
         ((string-match-p "\\`\\s-*```" line)
          (setq in-fence (not in-fence)))
         (in-fence
          (push line chunks))))
      (if chunks
          (mapconcat #'identity (nreverse chunks) "\n")
        text))))

(defun mindmapper--mindmap-to-tree (text)
  "Parse the generated mind map TEXT into nodes.
Accept a plain indented outline, a bullet list or markdown headings."
  (let ((text (mindmapper--fenced-content text)))
    (if (string-match-p "\\`\\s-*\\(?:#\\|[-*+•]\\|[0-9]+[.)]\\)" text)
        (mindmapper--markdown-to-tree text)
      (mindmapper--indented-to-tree text))))

(defun mindmapper--source-subtree-end (indent)
  "Return the position where the source subtree at INDENT ends."
  (save-excursion
    (forward-line 1)
    (while (and (not (eobp))
                (or (looking-at-p "[ \t]*$")
                    (> (current-indentation) indent)))
      (forward-line 1))
    (point)))

(defun mindmapper--source-goto-node (labels)
  "Move point to the source line for LABELS, from the root down."
  (goto-char (point-min))
  (let ((indent 0)
        (limit (point-max)))
    (dolist (label labels)
      (let ((regexp (concat "^" (make-string indent ?\s)
                            (regexp-quote label) "[ \t]*$")))
        (unless (re-search-forward regexp limit t)
          (user-error "Cannot find node %S in the source" label))
        (setq limit (mindmapper--source-subtree-end (current-indentation))
              indent (+ indent mindmapper-indent))))))

(defun mindmapper--visible-paths ()
  "Return the paths of the displayed nodes, in reading order."
  (let (paths)
    (cl-labels ((walk (node path)
                  (push path paths)
                  (unless (or (gethash path mindmapper--collapsed)
                              (mindmapper-node-leaf-p node))
                    (let ((index 0))
                      (dolist (child (mindmapper-node-children node))
                        (walk child (mindmapper--child-path path index))
                        (setq index (1+ index)))))))
      (walk mindmapper--tree mindmapper--root-path))
    (nreverse paths)))

(defun mindmapper--goto-path (path)
  "Move point to the visible node at PATH."
  (let ((position (mindmapper--find-path path)))
    (unless position
      (user-error "Node is not visible"))
    (goto-char position)
    (mindmapper--focus-update)))

(defun mindmapper--move-in-order (direction)
  "Move to the next visible node, or the previous if DIRECTION is -1."
  (let* ((path (mindmapper--path-at-point))
         (paths (mindmapper--visible-paths))
         (index (cl-position path paths :test #'equal)))
    (unless index
      (user-error "Point is not on a node"))
    (let ((target (nth (+ index direction) paths)))
      (unless target
        (user-error "%s" (if (> direction 0)
                             "No next node"
                           "No previous node")))
      (mindmapper--goto-path target))))

(defun mindmapper-next-node ()
  "Move to the next node in reading order."
  (interactive)
  (mindmapper--move-in-order 1))

(defun mindmapper-previous-node ()
  "Move to the previous node in reading order."
  (interactive)
  (mindmapper--move-in-order -1))

(defun mindmapper--move-sibling (direction)
  "Move to the next sibling, or the previous if DIRECTION is -1."
  (let* ((path (mindmapper--path-at-point))
         (parent (butlast path))
         (index (car (last path))))
    (unless (and path parent)
      (user-error "%s" (if (> direction 0)
                           "No next sibling"
                         "No previous sibling")))
    (let* ((parent-node (mindmapper--node-at parent))
           (count (length (mindmapper-node-children parent-node)))
           (target (+ index direction)))
      (unless (and (>= target 0) (< target count))
        (user-error "%s" (if (> direction 0)
                             "No next sibling"
                           "No previous sibling")))
      (mindmapper--goto-path (append parent (list target))))))

(defun mindmapper-next-sibling ()
  "Move to the next sibling of the node at point."
  (interactive)
  (mindmapper--move-sibling 1))

(defun mindmapper-previous-sibling ()
  "Move to the previous sibling of the node at point."
  (interactive)
  (mindmapper--move-sibling -1))

(defun mindmapper-up-to-parent ()
  "Move to the parent of the node at point."
  (interactive)
  (let ((path (mindmapper--path-at-point)))
    (unless path
      (user-error "Point is not on a node"))
    (unless (cdr path)
      (user-error "Already at the root"))
    (mindmapper--goto-path (butlast path))))

(defun mindmapper-delete-node ()
  "Delete the node at point and its subtree from the mind map file.
The source file is saved immediately, and every open rendered view is
refreshed.  Point moves to the parent node."
  (interactive)
  (let ((path (mindmapper--path-at-point)))
    (unless path
      (user-error "Point is not on a node"))
    (when (equal path mindmapper--root-path)
      (user-error "Cannot delete the root node"))
    (let* ((node (mindmapper--node-at path))
           (labels (mindmapper--path-labels path))
           (parent (butlast path))
           (count (mindmapper-count-nodes node)))
      (when (or (not mindmapper-delete-confirm)
                (y-or-n-p (format "Delete \"%s\" and its subtree (%d node(s))? "
                                  (mindmapper-node-label node) count)))
        (let ((source (mindmapper--live-source)))
          (unless source
            (user-error "Source buffer is gone"))
          (with-current-buffer source
            (when (buffer-modified-p)
              (user-error "Source buffer has unsaved changes; save it first"))
            (when (buffer-file-name source)
              (revert-buffer t t t))
            (mindmapper--source-goto-node labels)
            (delete-region (line-beginning-position)
                           (mindmapper--source-subtree-end
                            (current-indentation)))
            (when (buffer-file-name source)
              (save-buffer)))
          (mindmapper--refresh-views)
          (mindmapper--refresh-current-view)
          (mindmapper--remove-details labels)
          (mindmapper--remove-code-blocks labels)
          (mindmapper--remove-tags labels)
          (mindmapper--remove-bookmarks labels)
          (mindmapper--focus-path parent)
          (mindmapper--redraw parent)
          (message "Deleted \"%s\"" (mindmapper-node-label node)))))))

(defun mindmapper--all-tags ()
  "Return all tags used in the current map, sorted."
  (let (tags)
    (when mindmapper--tags
      (maphash (lambda (_labels values)
                 (dolist (tag values)
                   (cl-pushnew tag tags :test #'equal)))
               mindmapper--tags))
    (sort tags #'string<)))

(defun mindmapper--tagged-candidates (tag)
  "Return imenu-style candidates for nodes carrying TAG."
  (let (entries)
    (when mindmapper--tags
      (maphash (lambda (labels tags)
                 (when (member tag tags)
                   (let ((path (ignore-errors
                                 (mindmapper--path-for-labels labels))))
                     (when path
                       (push (cons (mindmapper--breadcrumb path)
                                   (vconcat path))
                             entries)))))
               mindmapper--tags))
    (nreverse entries)))

(defun mindmapper-tag-node (tag)
  "Add TAG to the node at point."
  (interactive
   (list (completing-read "Tag: " (mindmapper--all-tags))))
  (setq tag (string-trim (replace-regexp-in-string "\\`#+" "" tag)))
  (when (string-empty-p tag)
    (user-error "A tag needs a name"))
  (let ((path (mindmapper--path-at-point)))
    (unless path
      (user-error "Point is not on a node"))
    (let* ((labels (mindmapper--path-labels path))
           (current (and mindmapper--tags
                         (gethash labels mindmapper--tags))))
      (if (member tag current)
          (message "Already tagged #%s" tag)
        (unless mindmapper--tags
          (setq-local mindmapper--tags (make-hash-table :test 'equal)))
        (puthash labels (append current (list tag)) mindmapper--tags)
        (mindmapper--add-tag mindmapper--file labels tag)
        (message "Tagged #%s" tag)))))

(defun mindmapper-tag-jump ()
  "Jump to a node carrying a chosen tag."
  (interactive)
  (let ((tags (mindmapper--all-tags)))
    (unless tags
      (user-error "No tags in this map"))
    (let* ((tag (completing-read "Tag: " tags nil t))
           (entries (mindmapper--tagged-candidates tag)))
      (unless entries
        (user-error "No nodes tagged #%s" tag))
      (let ((entry (if (= 1 (length entries))
                       (car entries)
                     (let ((imenu-space-replacement " "))
                       (imenu--completion-buffer
                        entries (format "Node tagged #%s: " tag))))))
        (unless (consp entry)
          (user-error "No node selected"))
        (let ((path (append (cdr entry) nil)))
          (mindmapper--focus-path path)
          (mindmapper--redraw path))))))

(defun mindmapper--bookmarks-file (file)
  "Return the bookmark sidecar file for FILE."
  (concat file ".bookmarks"))

(defun mindmapper--read-bookmarks (file)
  "Return a hash table of bookmarked label paths for FILE."
  (let ((table (make-hash-table :test 'equal))
        (sidecar (and file (mindmapper--bookmarks-file file))))
    (when (and sidecar (file-readable-p sidecar))
      (condition-case nil
          (with-temp-buffer
            (insert-file-contents sidecar)
            (goto-char (point-min))
            (let ((data (read (current-buffer))))
              (when (listp data)
                (dolist (labels data)
                  (when (and (listp labels)
                             (cl-every #'stringp labels))
                    (puthash labels t table))))))
        (error nil)))
    table))

(defun mindmapper--write-bookmarks (file table)
  "Write TABLE of bookmarked label paths into FILE's sidecar."
  (let ((data nil))
    (maphash (lambda (labels _value) (push labels data)) table)
    (setq data (sort data
                     (lambda (a b)
                       (string< (mapconcat #'identity a "\0")
                                (mapconcat #'identity b "\0")))))
    (let ((coding-system-for-write 'utf-8))
      (with-temp-file (mindmapper--bookmarks-file file)
        (let ((print-length nil)
              (print-level nil))
          (prin1 data (current-buffer))
          (insert "\n"))))))

(defun mindmapper--add-bookmark (file labels)
  "Add LABELS to FILE's bookmark sidecar."
  (when file
    (let ((table (mindmapper--read-bookmarks file)))
      (puthash labels t table)
      (mindmapper--write-bookmarks file table))))

(defun mindmapper--remove-bookmark (file labels)
  "Remove LABELS from FILE's bookmark sidecar."
  (when file
    (let ((table (mindmapper--read-bookmarks file)))
      (remhash labels table)
      (mindmapper--write-bookmarks file table))))

(defun mindmapper--remap-bookmarks (old new)
  "Move bookmark entries under label prefix OLD to NEW."
  (when mindmapper--bookmarks
    (let ((entries nil))
      (maphash (lambda (labels _value)
                 (when (mindmapper--path-prefix-p old labels)
                   (push labels entries)))
               mindmapper--bookmarks)
      (when entries
        (let ((table (and mindmapper--file
                          (mindmapper--read-bookmarks mindmapper--file))))
          (dolist (labels entries)
            (let ((moved (append new (nthcdr (length old) labels))))
              (remhash labels mindmapper--bookmarks)
              (puthash moved t mindmapper--bookmarks)
              (when table
                (remhash labels table)
                (puthash moved t table))))
          (when (and mindmapper--file table)
            (mindmapper--write-bookmarks mindmapper--file table)))))))

(defun mindmapper--remove-bookmarks (prefix)
  "Remove bookmark entries under label prefix PREFIX."
  (when mindmapper--bookmarks
    (let ((keys nil))
      (maphash (lambda (labels _value)
                 (when (mindmapper--path-prefix-p prefix labels)
                   (push labels keys)))
               mindmapper--bookmarks)
      (when keys
        (let ((table (and mindmapper--file
                          (mindmapper--read-bookmarks mindmapper--file))))
          (dolist (labels keys)
            (remhash labels mindmapper--bookmarks)
            (when table
              (remhash labels table)))
          (when (and mindmapper--file table)
            (mindmapper--write-bookmarks mindmapper--file table)))))))

(defun mindmapper--top-level-branch-path (path)
  "Return the first-level branch path that contains PATH.
For example, a node at `bgp > a > b' limits a bookmark jump to the
whole `bgp' branch.  The root path stays the root."
  (if (and path (cdr path))
      (list (car path) (cadr path))
    mindmapper--root-path))

(defun mindmapper--bookmarked-candidates (&optional scope)
  "Return completion candidates for bookmarked nodes.
When SCOPE is non-nil, include only bookmarks inside its subtree."
  (let (entries)
    (when mindmapper--bookmarks
      (maphash (lambda (labels _value)
                 (let ((path (ignore-errors
                               (mindmapper--path-for-labels labels))))
                   (when (and path
                              (or (null scope)
                                  (mindmapper--path-prefix-p scope path)))
                     (push (cons (mindmapper--breadcrumb path)
                                 (vconcat path))
                           entries))))
               mindmapper--bookmarks))
    (sort entries (lambda (a b) (string< (car a) (car b))))))

(defun mindmapper-bookmark-node ()
  "Toggle a bookmark on the node at point."
  (interactive)
  (let ((path (mindmapper--path-at-point)))
    (unless path
      (user-error "Point is not on a node"))
    (let ((labels (mindmapper--path-labels path)))
      (unless mindmapper--bookmarks
        (setq-local mindmapper--bookmarks (make-hash-table :test 'equal)))
      (if (gethash labels mindmapper--bookmarks)
          (progn
            (remhash labels mindmapper--bookmarks)
            (mindmapper--remove-bookmark mindmapper--file labels)
            (message "Removed bookmark from \"%s\"" (car (last labels))))
        (puthash labels t mindmapper--bookmarks)
        (mindmapper--add-bookmark mindmapper--file labels)
        (message "Bookmarked \"%s\"" (car (last labels))))
      (mindmapper--redraw path))))

(defun mindmapper-bookmark-jump (&optional arg)
  "Jump to a bookmarked node.
With prefix ARG, restrict the candidates to the current first-level
branch.  For example, from `bgp > a > b' only bookmarks inside `bgp'
are offered."
  (interactive "P")
  (let* ((point-path (mindmapper--path-at-point))
         (scope (when arg
                  (unless point-path
                    (user-error "Point is not on a node"))
                  (mindmapper--top-level-branch-path point-path)))
         (entries (mindmapper--bookmarked-candidates scope)))
    (unless entries
      (user-error "%s"
                  (if scope
                      "No bookmarks in this branch"
                    "No bookmarks in this map")))
    (let* ((entry (if (= 1 (length entries))
                      (car entries)
                    (let ((choice (completing-read
                                   (if scope
                                       "Bookmark in branch: "
                                     "Bookmark: ")
                                   (mapcar #'car entries) nil t)))
                      (or (assoc choice entries)
                          (user-error "No such bookmark")))))
           (path (append (cdr entry) nil)))
      (mindmapper--focus-path path)
      (mindmapper--redraw path)
      (message "Jumped to %s" (car entry)))))

(defun mindmapper-imenu-or-tag-jump (arg)
  "Jump to a node, a subtree, or a bookmark.
With one prefix argument, restrict the jump to the current subtree.
With two prefix arguments, choose a bookmarked node."
  (interactive "P")
  (cond
   ((equal arg '(16))
    (mindmapper-bookmark-jump))
   (arg
    (mindmapper-jump-to-subtree))
   (t
    (mindmapper-jump-to-node))))

(defun mindmapper--expand-subtree (path)
  "Remove PATH and all descendants from the collapsed set."
  (remhash path mindmapper--collapsed)
  (let ((node (mindmapper--node-at path))
        (index 0))
    (dolist (_child (mindmapper-node-children node))
      (mindmapper--expand-subtree (mindmapper--child-path path index))
      (setq index (1+ index)))))

(defun mindmapper-toggle-subtree ()
  "Expand the node at point and all descendants, or restore the prior state.
The first press expands the whole subtree.  The next press restores the
fold state that was active before expansion."
  (interactive)
  (if mindmapper--subtree-expand-state
      (let ((state mindmapper--subtree-expand-state))
        (setq mindmapper--subtree-expand-state nil
              mindmapper--collapsed (plist-get state :collapsed))
        (mindmapper--redraw (plist-get state :path))
        (message "Restored previous fold state"))
    (let ((path (mindmapper--path-at-point)))
      (unless path
        (user-error "Point is not on a node"))
      (when (mindmapper-node-leaf-p (mindmapper--node-at path))
        (user-error "Leaf node: nothing to expand"))
      (setq mindmapper--subtree-expand-state
            (list :collapsed (copy-hash-table mindmapper--collapsed)
                  :path path))
      (mindmapper--expand-subtree path)
      (mindmapper--redraw path)
      (message "Expanded whole subtree"))))

(defun mindmapper-toggle-all ()
  "Expand every node, or collapse every branch below the root."
  (interactive)
  (if (> (hash-table-count mindmapper--collapsed) 0)
      (clrhash mindmapper--collapsed)
    (mindmapper--collapse-branches mindmapper--tree mindmapper--root-path))
  (mindmapper--redraw))

(defun mindmapper--set-columns (columns)
  "Set the panel count to COLUMNS and redraw."
  (let ((total (length (mindmapper-node-children mindmapper--tree))))
    (setq mindmapper--columns (max 1 (min columns total)))
    (mindmapper--redraw (mindmapper--path-at-point))))

(defun mindmapper--adjust-width (direction)
  "Widen or narrow the labels in this view by DIRECTION increments."
  (let* ((step (max 1 mindmapper-width-increment))
         (current (or mindmapper--label-width mindmapper-max-label-width)))
    (setq-local mindmapper--label-width
                (if (null current)
                    (and (> direction 0) step)
                  (max 1 (+ current (* direction step)))))
    (mindmapper--redraw (mindmapper--path-at-point))
    (if mindmapper--label-width
        (message "Node width: %d column(s)" mindmapper--label-width)
      (message "Node wrapping is off"))))

(defun mindmapper-increase-width ()
  "Widen node labels in this view by `mindmapper-width-increment'."
  (interactive)
  (mindmapper--adjust-width 1))

(defun mindmapper-decrease-width ()
  "Narrow node labels in this view by `mindmapper-width-increment'."
  (interactive)
  (mindmapper--adjust-width -1))

(defun mindmapper-more-columns ()
  "Spread the map over one more panel."
  (interactive)
  (mindmapper--set-columns (1+ (mindmapper--column-count))))

(defun mindmapper-fewer-columns ()
  "Spread the map over one fewer panel."
  (interactive)
  (mindmapper--set-columns (1- (mindmapper--column-count))))

(defun mindmapper--live-source ()
  "Return the source buffer for the current map, or nil."
  (cond
   ((buffer-live-p mindmapper--source) mindmapper--source)
   ((and mindmapper--file (file-readable-p mindmapper--file))
    (find-file-noselect mindmapper--file))
   (t nil)))

(defun mindmapper--details-file (file)
  "Return the detail sidecar file for FILE."
  (concat file ".details"))

(defun mindmapper--read-details (file)
  "Return a hash table of label path to detail text for FILE."
  (let ((table (make-hash-table :test 'equal))
        (sidecar (and file (mindmapper--details-file file))))
    (when (and sidecar (file-readable-p sidecar))
      (condition-case nil
          (with-temp-buffer
            (insert-file-contents sidecar)
            (goto-char (point-min))
            (let ((data (read (current-buffer))))
              (when (listp data)
                (dolist (entry data)
                  (when (and (consp entry)
                             (listp (car entry))
                             (stringp (cdr entry)))
                    (puthash (car entry) (cdr entry) table))))))
        (error nil)))
    table))

(defun mindmapper--write-details (file table)
  "Write TABLE of label paths to detail text into FILE's sidecar."
  (let ((data nil))
    (maphash (lambda (labels text) (push (cons labels text) data)) table)
    (setq data (sort data
                     (lambda (a b)
                       (string< (mapconcat #'identity (car a) "\0")
                                (mapconcat #'identity (car b) "\0")))))
    (let ((coding-system-for-write 'utf-8))
      (with-temp-file (mindmapper--details-file file)
        (let ((print-length nil)
              (print-level nil))
          (prin1 data (current-buffer))
          (insert "\n"))))))

(defun mindmapper--set-detail (file labels text)
  "Store TEXT as the detail for node LABELS in FILE's sidecar."
  (when file
    (let ((table (mindmapper--read-details file)))
      (puthash labels text table)
      (mindmapper--write-details file table))))

(defun mindmapper--remove-detail (file labels)
  "Remove the detail entry for LABELS from FILE's sidecar."
  (when file
    (let ((table (mindmapper--read-details file)))
      (remhash labels table)
      (mindmapper--write-details file table))))

(defun mindmapper--code-blocks-file (file)
  "Return the code block sidecar file for FILE."
  (concat file ".code"))

(defun mindmapper--read-code-blocks (file)
  "Return a hash table of code block entries for FILE.
Each value is a plist with :language and :text."
  (let ((table (make-hash-table :test 'equal))
        (sidecar (and file (mindmapper--code-blocks-file file))))
    (when (and sidecar (file-readable-p sidecar))
      (condition-case nil
          (with-temp-buffer
            (insert-file-contents sidecar)
            (goto-char (point-min))
            (let ((data (read (current-buffer))))
              (when (listp data)
                (dolist (entry data)
                  (when (and (consp entry)
                             (listp (car entry))
                             (stringp (nth 1 entry))
                             (stringp (nth 2 entry)))
                    (puthash (car entry)
                             (list :language (nth 1 entry)
                                   :text (nth 2 entry))
                             table))))))
        (error nil)))
    table))

(defun mindmapper--write-code-blocks (file table)
  "Write TABLE of code block entries into FILE's sidecar."
  (let ((data nil))
    (maphash (lambda (labels entry)
               (push (list labels
                           (plist-get entry :language)
                           (plist-get entry :text))
                     data))
             table)
    (setq data (sort data
                     (lambda (a b)
                       (string< (mapconcat #'identity (car a) "\0")
                                (mapconcat #'identity (car b) "\0")))))
    (let ((coding-system-for-write 'utf-8))
      (with-temp-file (mindmapper--code-blocks-file file)
        (let ((print-length nil)
              (print-level nil))
          (prin1 data (current-buffer))
          (insert "\n"))))))

(defun mindmapper--set-code-block (file labels language text)
  "Store code block LANGUAGE and TEXT for LABELS in FILE's sidecar."
  (when file
    (let ((table (mindmapper--read-code-blocks file)))
      (puthash labels (list :language language :text text) table)
      (mindmapper--write-code-blocks file table))))

(defun mindmapper--remove-code-block (file labels)
  "Remove the code block entry for LABELS from FILE's sidecar."
  (when file
    (let ((table (mindmapper--read-code-blocks file)))
      (remhash labels table)
      (mindmapper--write-code-blocks file table))))

(defun mindmapper--tags-file (file)
  "Return the tag sidecar file for FILE."
  (concat file ".tags"))

(defun mindmapper--read-tags (file)
  "Return a hash table of label path to tag list for FILE."
  (let ((table (make-hash-table :test 'equal))
        (sidecar (and file (mindmapper--tags-file file))))
    (when (and sidecar (file-readable-p sidecar))
      (condition-case nil
          (with-temp-buffer
            (insert-file-contents sidecar)
            (goto-char (point-min))
            (let ((data (read (current-buffer))))
              (when (listp data)
                (dolist (entry data)
                  (when (and (consp entry)
                             (listp (car entry))
                             (listp (cdr entry)))
                    (puthash (car entry)
                             (cl-remove-if-not #'stringp (cdr entry))
                             table))))))
        (error nil)))
    table))

(defun mindmapper--write-tags (file table)
  "Write TABLE of label paths to tag lists into FILE's sidecar."
  (let ((data nil))
    (maphash (lambda (labels tags) (push (cons labels tags) data)) table)
    (setq data (sort data
                     (lambda (a b)
                       (string< (mapconcat #'identity (car a) "\0")
                                (mapconcat #'identity (car b) "\0")))))
    (let ((coding-system-for-write 'utf-8))
      (with-temp-file (mindmapper--tags-file file)
        (let ((print-length nil)
              (print-level nil))
          (prin1 data (current-buffer))
          (insert "\n"))))))

(defun mindmapper--union-tags (a b)
  "Return the union of tag lists A and B."
  (let ((result (copy-sequence a)))
    (dolist (tag b result)
      (cl-pushnew tag result :test #'equal))))

(defun mindmapper--add-tag (file labels tag)
  "Add TAG to LABELS in FILE's tag sidecar."
  (when file
    (let* ((table (mindmapper--read-tags file))
           (tags (gethash labels table)))
      (unless (member tag tags)
        (puthash labels (append tags (list tag)) table)
        (mindmapper--write-tags file table)))))

(defun mindmapper--remap-tags (old new)
  "Move tag entries under label prefix OLD to NEW."
  (when mindmapper--tags
    (let ((entries nil))
      (maphash (lambda (labels tags)
                 (when (mindmapper--path-prefix-p old labels)
                   (push (cons labels tags) entries)))
               mindmapper--tags)
      (when entries
        (let ((table (and mindmapper--file
                          (mindmapper--read-tags mindmapper--file))))
          (dolist (entry entries)
            (let* ((labels (car entry))
                   (tags (cdr entry))
                   (moved (append new (nthcdr (length old) labels))))
              (remhash labels mindmapper--tags)
              (puthash moved
                       (mindmapper--union-tags
                        (gethash moved mindmapper--tags) tags)
                       mindmapper--tags)
              (when table
                (remhash labels table)
                (puthash moved
                         (mindmapper--union-tags (gethash moved table) tags)
                         table))))
          (when (and mindmapper--file table)
            (mindmapper--write-tags mindmapper--file table)))))))

(defun mindmapper--remove-tags (prefix)
  "Remove tag entries under label prefix PREFIX."
  (when mindmapper--tags
    (let ((keys nil))
      (maphash (lambda (labels _tags)
                 (when (mindmapper--path-prefix-p prefix labels)
                   (push labels keys)))
               mindmapper--tags)
      (when keys
        (let ((table (and mindmapper--file
                          (mindmapper--read-tags mindmapper--file))))
          (dolist (labels keys)
            (remhash labels mindmapper--tags)
            (when table
              (remhash labels table)))
          (when (and mindmapper--file table)
            (mindmapper--write-tags mindmapper--file table)))))))

(defun mindmapper--remap-details (old new)
  "Move detail entries under label prefix OLD to NEW."
  (when mindmapper--details
    (let ((entries nil))
      (maphash (lambda (labels text)
                 (when (mindmapper--path-prefix-p old labels)
                   (push (cons labels text) entries)))
               mindmapper--details)
      (when entries
        (let ((table (and mindmapper--file
                          (mindmapper--read-details mindmapper--file))))
          (dolist (entry entries)
            (let* ((labels (car entry))
                   (text (cdr entry))
                   (moved (append new (nthcdr (length old) labels))))
              (remhash labels mindmapper--details)
              (puthash moved text mindmapper--details)
              (when table
                (remhash labels table)
                (puthash moved text table))))
          (when (and mindmapper--file table)
            (mindmapper--write-details mindmapper--file table)))))))

(defun mindmapper--remove-details (prefix)
  "Remove detail entries under label prefix PREFIX."
  (when mindmapper--details
    (let ((keys nil))
      (maphash (lambda (labels _text)
                 (when (mindmapper--path-prefix-p prefix labels)
                   (push labels keys)))
               mindmapper--details)
      (when keys
        (let ((table (and mindmapper--file
                          (mindmapper--read-details mindmapper--file))))
          (dolist (labels keys)
            (remhash labels mindmapper--details)
            (when table
              (remhash labels table)))
          (when (and mindmapper--file table)
            (mindmapper--write-details mindmapper--file table)))))))

(defun mindmapper--remap-code-blocks (old new)
  "Move code block entries under label prefix OLD to NEW."
  (when mindmapper--code-blocks
    (let ((entries nil))
      (maphash (lambda (labels entry)
                 (when (mindmapper--path-prefix-p old labels)
                   (push (cons labels entry) entries)))
               mindmapper--code-blocks)
      (when entries
        (let ((table (and mindmapper--file
                          (mindmapper--read-code-blocks mindmapper--file))))
          (dolist (entry entries)
            (let* ((labels (car entry))
                   (value (cdr entry))
                   (moved (append new (nthcdr (length old) labels))))
              (remhash labels mindmapper--code-blocks)
              (puthash moved value mindmapper--code-blocks)
              (when table
                (remhash labels table)
                (puthash moved value table))))
          (when (and mindmapper--file table)
            (mindmapper--write-code-blocks mindmapper--file table)))))))

(defun mindmapper--remove-code-blocks (prefix)
  "Remove code block entries under label prefix PREFIX."
  (when mindmapper--code-blocks
    (let ((keys nil))
      (maphash (lambda (labels _entry)
                 (when (mindmapper--path-prefix-p prefix labels)
                   (push labels keys)))
               mindmapper--code-blocks)
      (when keys
        (let ((table (and mindmapper--file
                          (mindmapper--read-code-blocks mindmapper--file))))
          (dolist (labels keys)
            (remhash labels mindmapper--code-blocks)
            (when table
              (remhash labels table)))
          (when (and mindmapper--file table)
            (mindmapper--write-code-blocks mindmapper--file table)))))))

(defvar mindmapper-detail-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map special-mode-map)
    map)
  "Keymap for `mindmapper-detail-mode'.")

(define-derived-mode mindmapper-detail-mode special-mode "Mindmap-Detail"
  "Major mode for the node detail viewer."
  (setq-local truncate-lines nil)
  (setq-local word-wrap t))

(defun mindmapper--close-detail-view (buffer)
  "Close the detail viewer BUFFER if it is on screen."
  (cond
   ((and (fboundp 'mindmapper-answer--frame-visible-p)
         (mindmapper-answer--frame-visible-p)
         (eq buffer (get-buffer "*Mindmap Answer*")))
    (mindmapper-answer--hide))
   ((window-live-p (get-buffer-window buffer t))
    (quit-window nil (get-buffer-window buffer t)))))

(keymap-set mindmapper-detail-mode-map "q" #'quit-window)

(defun mindmapper--show-detail-buffer (text title context)
  "Show detail TEXT under TITLE in a read-only buffer."
  (let ((buffer (get-buffer-create
                 (format "*Mindmap Detail: %s*" title))))
    (with-current-buffer buffer
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert text)
        (unless (bolp)
          (insert "\n")))
      (mindmapper-detail-mode)
      (setq-local mindmapper-detail--context context)
      (setq header-line-format (format " %s" title))
      (goto-char (point-min)))
    (display-buffer buffer)))

(defun mindmapper-show-detail ()
  "Show the code block or detail data stored for the node at point.
A code block takes precedence.  The presentation is controlled by
`mindmapper-detail-display'."
  (interactive)
  (setq mindmapper--code-block-hover-popup nil)
  (let* ((path (mindmapper--path-at-point))
         (labels (and path (mindmapper--path-labels path)))
         (text (and labels mindmapper--details
                    (gethash labels mindmapper--details))))
    (unless path
      (user-error "Point is not on a node"))
    (if (mindmapper--code-block-at path)
        (mindmapper--show-code-block
         path (selected-window) (copy-marker (point)) nil)
      (when (or (null text) (string-empty-p text))
        (user-error "No detail for this node; press ! to explain it"))
      (let* ((view (current-buffer))
             (file mindmapper--file)
             (title (mindmapper--breadcrumb path))
             (context (list :file file :labels labels :text text :view view)))
        (if (eq mindmapper-detail-display 'popup)
            (progn
              (require 'mindmapper-agent nil t)
              (if (fboundp 'mindmapper-agent--show-answer)
                  (progn
                    (mindmapper-agent--show-answer
                     text (format "%s — detail" title)
                     (selected-window) (copy-marker (point)))
                    (let ((buffer (get-buffer "*Mindmap Answer*")))
                      (when buffer
                        (with-current-buffer buffer
                          (setq-local mindmapper-answer--detail-context
                                      context)))))
                (mindmapper--show-detail-buffer text title context)))
          (mindmapper--show-detail-buffer text title context))))))

(defun mindmapper--code-block-hover-cancel (&optional hide)
  "Cancel a pending code block popup.
When HIDE is non-nil, also hide a popup that code hover opened."
  (when mindmapper--code-block-hover-timer
    (cancel-timer mindmapper--code-block-hover-timer)
    (setq mindmapper--code-block-hover-timer nil))
  (setq mindmapper--code-block-hover-path nil)
  (when (and hide mindmapper--code-block-hover-popup)
    (setq mindmapper--code-block-hover-popup nil)
    (cond
     ((and (fboundp 'mindmapper-answer--frame-visible-p)
           (mindmapper-answer--frame-visible-p))
      (when (fboundp 'mindmapper-answer--hide)
        (mindmapper-answer--hide)))
     ((get-buffer-window "*Mindmap Answer*" t)
      (quit-window nil (get-buffer-window "*Mindmap Answer*" t))))))

(defun mindmapper--code-block-hover-schedule (window path)
  "Schedule a code block popup for PATH in WINDOW.
The popup appears after `mindmapper-code-block-hover-delay' seconds."
  (unless (and (equal path mindmapper--code-block-hover-path)
               (or mindmapper--code-block-hover-timer
                   mindmapper--code-block-hover-popup))
    (mindmapper--code-block-hover-cancel t)
    (setq mindmapper--code-block-hover-path path
          mindmapper--code-block-hover-timer
          (run-at-time mindmapper-code-block-hover-delay nil
                       #'mindmapper--code-block-hover-show
                       window path))))

(defun mindmapper--code-block-popup-text (entry)
  "Return the fontified display text for code block ENTRY."
  (let ((language (plist-get entry :language))
        (text (plist-get entry :text)))
    (mapconcat #'identity
               (mindmapper--fontify-code-block-1
                language (split-string text "\n"))
               "\n")))

(defun mindmapper--show-code-block (path window anchor &optional hover)
  "Show the code block at PATH in WINDOW near ANCHOR.
When HOVER is non-nil, remember that hover opened the popup so it can be
hidden when the mouse leaves.  Otherwise follow `mindmapper-detail-display'."
  (let ((entry (mindmapper--code-block-at path)))
    (unless entry
      (user-error "No code block for this node"))
    (let* ((language (plist-get entry :language))
           (title (format "%s — %s code"
                          (mindmapper--breadcrumb path) language))
           (code (mindmapper--code-block-popup-text entry)))
      (if (and (not hover) (not (eq mindmapper-detail-display 'popup)))
          (mindmapper--show-detail-buffer code title nil)
        (require 'mindmapper-agent nil t)
        (if (fboundp 'mindmapper-agent--show-answer)
            (progn
              (mindmapper-agent--show-answer
               code title window anchor)
              (when hover
                (setq mindmapper--code-block-hover-popup t)))
          (mindmapper--show-detail-buffer code title nil))))))

(defun mindmapper--code-block-hover-show (window path)
  "Show the code block at PATH in WINDOW after a hover delay."
  (setq mindmapper--code-block-hover-timer nil)
  (when (and (window-live-p window)
             (buffer-live-p (window-buffer window)))
    (with-current-buffer (window-buffer window)
      (when (mindmapper--code-block-at path)
        (let ((anchor (copy-marker
                       (or (mindmapper--find-path path) (point-min)))))
          (mindmapper--show-code-block path window anchor t))))))

(defun mindmapper--code-block-help-echo (window _object position)
  "Show a code block popup when the mouse hovers over one.
Used as the `help-echo' property across the rendered map."
  (when (and (window-live-p window)
             (buffer-live-p (window-buffer window)))
    (with-current-buffer (window-buffer window)
      (let* ((pos (if (number-or-marker-p position) position (point)))
             (path (get-text-property pos 'mindmapper-path)))
        (if (and path (mindmapper--code-block-at path))
            (mindmapper--code-block-hover-schedule window path)
          (mindmapper--code-block-hover-cancel t)))))
  nil)

(defun mindmapper-refresh ()
  "Re-parse the source buffer and redraw the map."
  (interactive)
  (mindmapper--code-block-hover-cancel t)
  (let ((source (mindmapper--live-source)))
    (unless source
      (user-error "Source buffer is gone"))
    (setq mindmapper--tree
          (with-current-buffer source
            (save-restriction
              (widen)
              (mindmapper-parse-string (buffer-string)))))
    (setq mindmapper--marked nil
          mindmapper--code-font-cache nil)
    (when mindmapper--file
      (setq mindmapper--details
            (mindmapper--read-details mindmapper--file)
            mindmapper--code-blocks
            (mindmapper--read-code-blocks mindmapper--file)
            mindmapper--tags
            (mindmapper--read-tags mindmapper--file)
            mindmapper--bookmarks
            (mindmapper--read-bookmarks mindmapper--file)))
    (let ((path (mindmapper--path-at-point)))
      (mindmapper--redraw
       (and path (ignore-errors (mindmapper--node-at path)) path)))))

;;;###autoload
(defun mindmapper-view ()
  "Render the current mind map in a separate multi-column buffer."
  (interactive)
  (unless (derived-mode-p 'mindmapper-mode)
    (user-error "Not in a mind map buffer"))
  (pop-to-buffer (mindmapper--make-view-buffer (current-buffer))))

(defun mindmapper--make-view-buffer (source)
  "Create the rendered map buffer for SOURCE and return it."
  (let ((buffer (get-buffer-create
                 (format "*Mindmap: %s*" (buffer-name source)))))
    (with-current-buffer buffer
      (mindmapper-map-mode)
      (setq mindmapper--source source
            mindmapper--file (buffer-file-name source)
            mindmapper--tree
            (with-current-buffer source
              (save-restriction
                (widen)
                (mindmapper-parse-string (buffer-string))))
            mindmapper--collapsed (make-hash-table :test 'equal)
            mindmapper--details
            (mindmapper--read-details (buffer-file-name source))
            mindmapper--code-blocks
            (mindmapper--read-code-blocks (buffer-file-name source))
            mindmapper--tags
            (mindmapper--read-tags (buffer-file-name source))
            mindmapper--bookmarks
            (mindmapper--read-bookmarks (buffer-file-name source))
            mindmapper--code-font-cache nil
            mindmapper--columns mindmapper-columns)
      (mindmapper--redraw))
    buffer))

(defun mindmapper--refresh-views ()
  "Refresh every rendered map built from the current buffer."
  (let ((source (current-buffer)))
    (dolist (buffer (buffer-list))
      (with-current-buffer buffer
        (when (and (derived-mode-p 'mindmapper-map-mode)
                   (eq mindmapper--source source))
          (mindmapper-refresh))))))

(defun mindmapper-save ()
  "Save the mind map's source file and refresh its rendered views."
  (interactive)
  (let ((source (mindmapper--live-source)))
    (unless source
      (user-error "Source buffer is gone"))
    (unless (buffer-file-name source)
      (user-error "The mind map is not visiting a file"))
    (with-current-buffer source
      (save-buffer))
    (mindmapper--refresh-views)
    (message "Saved %s"
             (file-name-nondirectory (buffer-file-name source)))))

;;; The source buffer

(defun mindmapper--outline-level ()
  "Return the outline level of the line at point."
  (1+ (/ (current-indentation) mindmapper-indent)))

;;;###autoload
(define-derived-mode mindmapper-mode outline-mode "Mindmap"
  "Major mode for browsing indentation-based text mind maps.

The map is an ordinary outline: `TAB' cycles the node at point between
folded, children and subtree, and `S-TAB' cycles the whole map.  Use
`\\[mindmapper-view]' to open the compact multi-column rendering.

\\{mindmapper-mode-map}"
  (setq-local outline-regexp " *[^ \t\n]")
  (setq-local outline-level #'mindmapper--outline-level)
  (setq-local buffer-invisibility-spec '((outline . "…")))
  (setq-local font-lock-defaults nil)
  (setq-local indent-tabs-mode nil)
  (setq-local truncate-lines nil)
  (setq-local comment-start "# ")
  (add-hook 'after-save-hook #'mindmapper--refresh-views nil t)
  (add-hook 'after-revert-hook #'mindmapper--refresh-views nil t))

(keymap-set mindmapper-mode-map "TAB" #'outline-cycle)
(keymap-set mindmapper-mode-map "<backtab>" #'outline-cycle-buffer)
(keymap-set mindmapper-mode-map "S-TAB" #'outline-cycle-buffer)
(keymap-set mindmapper-mode-map "C-c C-v" #'mindmapper-view)
(keymap-set mindmapper-mode-map "M-n" #'mindmapper-popup-scroll-down)
(keymap-set mindmapper-mode-map "M-p" #'mindmapper-popup-scroll-up)

;;; Optional agent integration, loaded on first use (see mindmapper-agent.el)

(declare-function mindmapper-agent--ensure "mindmapper-agent")
(declare-function mindmapper-agent--show-answer "mindmapper-agent")
(declare-function mindmapper-answer--hide "mindmapper-agent")
(declare-function mindmapper-answer--frame-visible-p "mindmapper-agent")
(declare-function mindmapper-agent--config "mindmapper-agent")
(declare-function mindmapper-agent--buffer "mindmapper-agent")
(declare-function mindmapper-agent--send-and-capture "mindmapper-agent")
(declare-function mindmapper-agent--same-label-p "mindmapper-agent")
(declare-function mindmapper-agent-append-explanation "mindmapper-agent")
(autoload 'mindmapper-create-map "mindmapper-agent"
  "Create a new mind map file from a freeform prompt." t)
(autoload 'mindmapper-agent-cancel "mindmapper-agent"
  "Cancel the current agent request." t)
(autoload 'mindmapper-agent-detail-child "mindmapper-agent"
  "Explain the node at point and store the answer as its detail." t)
(autoload 'mindmapper-agent-super-explain "mindmapper-agent"
  "Recursively expand the node at point into a concept tree." t)
(autoload 'mindmapper-agent-follow-up-node "mindmapper-agent"
  "Deepen the node at point by up to two more levels." t)
(autoload 'mindmapper-agent-super-explain-from-file "mindmapper-agent"
  "Super-explain every node label listed in a file." t)
(autoload 'mindmapper-agent-explain-node "mindmapper-agent"
  "Explain the node at point in detail and store the answer." t)
(autoload 'mindmapper-popup-scroll-down "mindmapper-agent"
  "Scroll the answer popup down one line." t)
(autoload 'mindmapper-popup-scroll-up "mindmapper-agent"
  "Scroll the answer popup up one line." t)
(keymap-set mindmapper-mode-map "C-c C-k" #'mindmapper-agent-cancel)
(keymap-set mindmapper-mode-map "C-c C-x" #'mindmapper-agent-super-explain-from-file)
(keymap-set mindmapper-map-mode-map "!" #'mindmapper-agent-explain-node)
(keymap-set mindmapper-map-mode-map "?" #'mindmapper-agent-append-explanation)
(keymap-set mindmapper-map-mode-map "M-n" #'mindmapper-popup-scroll-down)
(keymap-set mindmapper-map-mode-map "M-p" #'mindmapper-popup-scroll-up)

;;;###autoload
(add-to-list 'auto-mode-alist '("\\.mindmap\\'" . mindmapper-mode))

;;; Batch helpers

(defun mindmapper-render-string (string &optional collapsed columns)
  "Render STRING as a mind map and return it as a string.
COLLAPSED is an optional hash table of folded paths.  COLUMNS is the
maximum number of panels."
  (let ((tree (mindmapper-parse-string string)))
    (mapconcat #'identity
               (mindmapper-render-lines
                tree
                (or collapsed (make-hash-table :test 'equal))
                (or columns mindmapper-columns))
               "\n")))

(defun mindmapper-batch-render (file)
  "Print the rendered map for FILE; useful from batch mode."
  (princ (concat (mindmapper-render-string
                  (with-temp-buffer
                    (insert-file-contents file)
                    (buffer-string)))
                 "\n")))

(provide 'mindmapper)
;;; mindmapper.el ends here
