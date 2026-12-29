;;; mindmapper.el --- Browse and fold text mind maps  -*- lexical-binding: t; -*-

;; Author: Serban Dobrau
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1"))
;; Keywords: outlines, tools
;; URL: https://example.invalid/mindmapper

;;; Commentary:

;; Mind maps are Org or Markdown heading outlines.  `mindmapper-org-mode'
;; and `mindmapper-markdown-mode' open the source modes, and `C-c C-h'
;; opens the map in the horizontal view defined in this file.

;;; Code:

(require 'cl-lib)
(require 'imenu)

(defvar mindmapper--inhibit-refresh nil
  "When non-nil, save/revert hooks skip refreshing views.")

(defvar mindmapper--file)
(defvar mindmapper-view--source-file-state)
(defvar mindmapper--edit-occurrences)


(defun mindmapper--refresh-view (&optional path)
  "Redraw the horizontal view, keeping PATH active when non-nil."
  (when (derived-mode-p 'mindmapper-view-mode)
    (mindmapper-view--redraw path)
    (when path
      (ignore-errors (mindmapper-view--goto-path path)))))

(require 'outline)
(require 'subr-x)

(defgroup mindmapper nil
  "Browse and fold text mind maps."
  :group 'tools
  :prefix "mindmapper-")

(defcustom mindmapper-open-view-on-visit t
  "Whether visiting a mind map file immediately opens its horizontal view.
The source buffer stays available in the background for editing and
saving; set this to nil to visit Org/Markdown files in their source mode
only."
  :type 'boolean
  :group 'mindmapper)


(defcustom mindmapper-tag-display-limit 30
  "Maximum characters of the inline tag list shown after a node.
When the `#tag` list is longer it is truncated and an ellipsis is
appended.  Set to nil to show every tag."
  :type '(choice (const :tag "No limit" nil) integer)
  :safe (lambda (value) (or (null value) (integerp value))))

(defcustom mindmapper-move-confirm t
  "Whether moving marked subtrees asks for confirmation."
  :type 'boolean
  :group 'mindmapper)


(defcustom mindmapper-large-map-size 4000000
  "Source size in bytes above which expensive view maintenance is skipped.
Large maps are not auto-refreshed in other views.  Nil disables the
check."
  :type '(choice (const :tag "No limit" nil) integer)
  :group 'mindmapper)


(defcustom mindmapper-delete-confirm t
  "Whether deleting nodes asks for confirmation.
The deletion edits the mind map file immediately, so confirmation is on
by default."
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
  "Major modes used to fontify code blocks by language.
Each entry maps a language name to the major mode used to fontify its
code.  Unknown names fall back to `fundamental-mode'."
  :type '(alist :key-type string :value-type symbol)
  :group 'mindmapper)


(defface mindmapper-bookmark
  '((t :inherit bold :foreground "dodger blue" :underline t))
  "Face for bookmarked nodes."
  :group 'mindmapper)


(defface mindmapper-tag
  '((t :inherit font-lock-constant-face))
  "Face for the inline #tag list shown after a node."
  :group 'mindmapper)


(defface mindmapper-code-block
  '((t :inherit fixed-pitch))
  "Base face for code lines in a rendered code block."
  :group 'mindmapper)


;;; Nodes and parsing


(cl-defstruct (mindmapper-node (:constructor mindmapper-node-create))
  "A single mind map node."
  label children id detail tags links bookmark todo size)

(defun mindmapper-node-leaf-p (node)
  "Return non-nil if NODE has no children."
  (null (mindmapper-node-children node)))

(defun mindmapper--compute-subtree-sizes (tree)
  "Set the cached subtree size on every node in TREE and return it."
  (let ((stack (list tree))
        (order nil))
    (while stack
      (let ((node (pop stack)))
        (push node order)
        (dolist (child (mindmapper-node-children node))
          (push child stack))))
    (dolist (node order)
      (setf (mindmapper-node-size node)
            (1+ (cl-loop for child in (mindmapper-node-children node)
                         sum (or (mindmapper-node-size child) 0)))))
    (mindmapper-node-size tree)))

(defun mindmapper--string-format (string)
  "Return `org', `markdown' or nil for mind map source STRING.
The mode cookie wins; otherwise the first heading line decides, so a
detail line starting with `*' or `#' cannot switch the format."
  (let ((case-fold-search nil))
    (cond
     ((string-match-p "mode:[ \t]*mindmapper-org" string) 'org)
     ((string-match-p "mode:[ \t]*mindmapper-markdown" string) 'markdown)
     (t
      (catch 'format
        (dolist (line (split-string string "\n"))
          (let ((trim (string-trim line)))
            (unless (or (string-empty-p trim)
                        (string-prefix-p "# -*-" trim)
                        (string-prefix-p "<!--" trim))
              (cond
               ((string-match-p "^\\*+[ \t]" trim)
                (throw 'format 'org))
               ((string-match-p "^#+[ \t]" trim)
                (throw 'format 'markdown))
               (t (throw 'format nil))))))
        nil)))))

(defun mindmapper--org-string-p (string)
  "Return non-nil when STRING looks like an Org outline."
  (eq (mindmapper--string-format string) 'org))

(defun mindmapper--markdown-string-p (string)
  "Return non-nil when STRING looks like a Markdown mind map."
  (eq (mindmapper--string-format string) 'markdown))

(defun mindmapper--org-split-heading (line)
  "Parse Org heading LINE.
Return (LEVEL TITLE TAGS TODO) or nil when LINE is not a heading."
  (let ((case-fold-search nil))
    (when (string-match "\\`\\(\\*+\\)[ \t]+\\(.*\\)\\'" line)
      (let* ((level (length (match-string 1 line)))
             (raw (match-string 2 line))
             (title raw)
             (tags nil)
             (todo nil))
        (when (string-match
               "\\(?:^\\|[ \t]\\)\\(:\\(?:[[:alnum:]_@#%]+:\\)+\\)[ \t]*\\'"
               raw)
          (let ((tag-start (match-beginning 0))
                (tag-text (match-string 1 raw)))
            (setq tags (split-string tag-text ":" t))
            (setq title (string-trim (substring raw 0 tag-start)))))
        (when (string-match "\\`\\(TODO\\|DONE\\)[ \t]+\\(.*\\)\\'" title)
          (setq todo (match-string 1 title)
                title (string-trim (match-string 2 title))))
        (list level title tags todo)))))

(defun mindmapper--org-parse-links (value)
  "Extract target IDs from Org link text VALUE."
  (let ((pos 0)
        (result nil))
    (while (string-match
            "\\[\\[id:\\([^][\n]+\\)\\(?:\\[[^]\n]*\\]\\)?\\]\\]"
            value pos)
      (push (match-string 1 value) result)
      (setq pos (match-end 0)))
    (nreverse result)))

(defun mindmapper--org-parse-body (lines)
  "Parse property drawer and body LINES.
Return (PROPERTIES-ALIST . DETAIL-TEXT)."
  (let ((rest (copy-sequence lines))
        (props nil))
    (while (and rest (string-match-p "\\`[ \t]*\\'" (car rest)))
      (pop rest))
    (when (and rest
               (string-match-p "\\`[ \t]*:PROPERTIES:[ \t]*\\'" (car rest)))
      (pop rest)
      (while (and rest
                  (not (string-match-p "\\`[ \t]*:END:[ \t]*\\'" (car rest))))
        (let ((line (pop rest)))
          (when (string-match
                 "\\`[ \t]*:\\([^: \t]+\\):[ \t]*\\(.*\\)\\'" line)
            (push (cons (upcase (match-string 1 line))
                        (string-trim (match-string 2 line)))
                  props))))
      (when rest (pop rest)))
    (while (and rest
                (string-match-p "\\`[ \t]*\\'" (car (last rest))))
      (setq rest (butlast rest)))
    (cons (nreverse props)
          (when rest
            (mapconcat
             (lambda (line)
               (if (string-match "\\` \\*+[ \t]" line)
                   (substring line 1)
                 line))
             (split-string
              (string-trim (mapconcat #'identity rest "\n") "\n")
              "\n")
             "\n")))))

(defun mindmapper--parse-org-string (string)
  "Parse Org outline STRING into a mind map tree."
  (let ((lines (split-string string "\n"))
        (stack nil)
        (root nil)
        (current nil)
        (current-body nil)
        (line-number 0)
        (seen-heading nil))
    (cl-labels
        ((flush-current ()
           (when current
             (pcase-let ((`(,props . ,detail)
                          (mindmapper--org-parse-body
                           (nreverse current-body))))
               (setf (mindmapper-node-detail current)
                     (and detail (not (string-empty-p detail)) detail))
               (setf (mindmapper-node-id current)
                     (cdr (assoc "ID" props)))
               (setf (mindmapper-node-links current)
                     (mindmapper--org-parse-links
                      (or (cdr (assoc "LINKS" props)) "")))
               (setf (mindmapper-node-bookmark current)
                     (member (downcase (or (cdr (assoc "BOOKMARK" props)) ""))
                             '("t" "true" "yes" "1")))
               (setf (mindmapper-node-tags current)
                     (mindmapper-node-tags current)))
             (setq current nil
                   current-body nil))))
      (dolist (line lines)
        (setq line-number (1+ line-number))
        (let ((heading (mindmapper--org-split-heading line)))
          (if (not heading)
              (when current
                (push line current-body))
            (flush-current)
            (pcase-let* ((`(,level ,title ,tags ,todo) heading)
                         (node (mindmapper-node-create
                                :label title :children nil :tags tags
                                :todo todo)))
              (unless (or seen-heading (= level 1))
                (user-error "Top-level heading must start with one * (line %d)"
                            line-number))
              (setq seen-heading t)
              (while (and stack (>= (caar stack) level))
                (pop stack))
              (if (null stack)
                  (if root
                      (user-error "More than one root node (line %d)"
                                  line-number)
                    (setq root node))
                (let ((parent (cdar stack)))
                  (setf (mindmapper-node-children parent)
                        (append (mindmapper-node-children parent)
                                (list node)))))
              (push (cons level node) stack)
              (setq current node
                    current-body nil)))))
      (flush-current))
    (or root (user-error "Empty mind map"))))

(defun mindmapper--markdown-split-heading (line)
  "Parse Markdown ATX heading LINE into (LEVEL TITLE), or nil."
  (let ((case-fold-search nil))
    (when (string-match "\\`\\(#+\\)[ \t]+\\(.*\\)\\'" line)
      (let* ((level (length (match-string 1 line)))
             (title (match-string 2 line))
             (title (replace-regexp-in-string
                     "[ \t]+#+[ \t]*\\'" "" title)))
        (list level (string-trim title))))))

(defun mindmapper--markdown-update-fence (line fence)
  "Update FENCE state for Markdown LINE.
FENCE is nil or (CHAR . LENGTH) for an open fenced code block."
  (let ((trim (string-trim-left line)))
    (if fence
        (if (string-match
             (format "\\`%s\\{%d,\\}[ \t]*\\'"
                     (regexp-quote (char-to-string (car fence)))
                     (cdr fence))
             trim)
            nil
          fence)
      (when (string-match "\\`\\(`\\{3,\\}\\|~\\{3,\\}\\)" trim)
        (let ((marker (match-string 1 trim)))
          (cons (aref marker 0) (length marker)))))))

(defun mindmapper--markdown-unescape-detail (text)
  "Unescape Markdown detail TEXT heading-like lines."
  (mapconcat
   (lambda (line)
     (if (string-match "\\`\\\\\\(#+[ \t].*\\)\\'" line)
         (match-string 1 line)
       line))
   (split-string text "\n")
   "\n"))

(defun mindmapper--markdown-parse-body (lines)
  "Parse Markdown metadata comment and body LINES.
Return (PROPERTIES-ALIST . DETAIL-TEXT)."
  (let ((rest (copy-sequence lines))
        (props nil))
    (while (and rest (string-match-p "\\`[ \t]*\\'" (car rest)))
      (pop rest))
    (when (and rest
               (string-match-p "\\`[ \t]*<!--[ \t]*mindmapper\\b"
                               (car rest)))
      (pop rest)
      (while (and rest
                  (not (string-match-p
                        "\\`[ \t]*\\(?::END:[ \t]*\\)?-->" (car rest))))
        (let ((line (pop rest)))
          (when (string-match
                 "\\`[ \t]*:\\([^: \t]+\\):[ \t]*\\(.*\\)\\'" line)
            (let ((key (upcase (match-string 1 line)))
                  (value (string-trim (match-string 2 line))))
              (unless (equal key "END")
                (push (cons key value) props))))))
      (when rest (pop rest)))
    (while (and rest (string-match-p "\\`[ \t]*\\'" (car rest)))
      (setq rest (cdr rest)))
    (while (and rest (string-match-p "\\`[ \t]*\\'" (car (last rest))))
      (setq rest (butlast rest)))
    (cons (nreverse props)
          (and rest
               (string-trim
                (mindmapper--markdown-unescape-detail
                 (mapconcat #'identity rest "\n"))
                "\n")))))

(defun mindmapper--parse-markdown-string (string)
  "Parse Markdown outline STRING into a mind map tree."
  (let ((lines (split-string string "\n"))
        (fence nil)
        (stack nil)
        (root nil)
        (current nil)
        (current-body nil)
        (line-number 0)
        (seen-heading nil))
    (cl-labels
        ((flush-current ()
           (when current
             (pcase-let ((`(,props . ,detail)
                          (mindmapper--markdown-parse-body
                           (nreverse current-body))))
               (setf (mindmapper-node-detail current)
                     (and detail (not (string-empty-p detail)) detail))
               (setf (mindmapper-node-id current)
                     (cdr (assoc "ID" props)))
               (setf (mindmapper-node-links current)
                     (mindmapper--org-parse-links
                      (or (cdr (assoc "LINKS" props)) "")))
               (setf (mindmapper-node-bookmark current)
                     (member (downcase (or (cdr (assoc "BOOKMARK" props)) ""))
                             '("t" "true" "yes" "1")))
               (setf (mindmapper-node-tags current)
                     (and (cdr (assoc "TAGS" props))
                          (split-string
                           (cdr (assoc "TAGS" props)) "[ \t,]+" t)))
               (let ((value (cdr (assoc "TODO" props))))
                 (setf (mindmapper-node-todo current)
                       (cond
                        ((and value
                              (member (downcase value) '("todo" "t" "true")))
                         "TODO")
                        ((or (member (downcase (or value "")) '("done" "d"))
                             (member (downcase
                                      (or (cdr (assoc "DONE" props)) ""))
                                     '("t" "true" "yes" "1")))
                         "DONE")
                        (t nil))))
             (setq current nil
                   current-body nil)))))
      (dolist (line lines)
        (setq line-number (1+ line-number))
        (let* ((old-fence fence)
               (next-fence (mindmapper--markdown-update-fence line fence))
               (heading (and (null old-fence) (null next-fence)
                             (mindmapper--markdown-split-heading line))))
          (setq fence next-fence)
          (if (not heading)
              (when current
                (push line current-body))
            (flush-current)
            (pcase-let* ((`(,level ,title) heading)
                         (node (mindmapper-node-create
                                :label title :children nil)))
              (unless (or seen-heading (= level 1))
                (user-error
                 "Top-level heading must start with one # (line %d)"
                 line-number))
              (setq seen-heading t)
              (while (and stack (>= (caar stack) level))
                (pop stack))
              (if (null stack)
                  (if root
                      (user-error "More than one root node (line %d)"
                                  line-number)
                    (setq root node))
                (let ((parent (cdar stack)))
                  (setf (mindmapper-node-children parent)
                        (append (mindmapper-node-children parent)
                                (list node)))))
              (push (cons level node) stack)
              (setq current node
                    current-body nil)))))
      (flush-current))
    (or root (user-error "Empty mind map"))))

(defun mindmapper-parse-string (string)
  "Parse STRING as an Org or Markdown mind map and return its root node."
  (let ((root
         (cond
          ((mindmapper--org-string-p string)
           (mindmapper--parse-org-string string))
          ((mindmapper--markdown-string-p string)
           (mindmapper--parse-markdown-string string))
          (t
           (user-error "Unsupported mind map format; use Org or Markdown")))))
    (when root
      (mindmapper--compute-subtree-sizes root))
    root))

(defun mindmapper-count-nodes (tree)
  "Return the number of nodes in TREE, including the root."
  (or (mindmapper-node-size tree)
      (mindmapper--compute-subtree-sizes tree)))

(defun mindmapper-parse-file (file)
  "Parse FILE as a mind map and return its root node."
  (with-temp-buffer
    (insert-file-contents file)
    (mindmapper-parse-string (buffer-string))))

;;; Org source helpers

(defvar mindmapper--source)
(defvar mindmapper--tree)

(defvar mindmapper--uuid-counter 0)

(defun mindmapper--new-uuid ()
  "Return a new random RFC 4122 version 4 UUID string."
  (let ((hex (secure-hash
              'md5
              (format "%s:%s:%s:%s"
                      (random most-positive-fixnum)
                      (float-time)
                      (emacs-pid)
                      (setq mindmapper--uuid-counter
                            (1+ mindmapper--uuid-counter))))))
    (format "%s-%s-4%s-%x%s-%s"
            (substring hex 0 8)
            (substring hex 8 12)
            (substring hex 13 16)
            (+ 8 (logand (string-to-number (substring hex 16 17) 16) 3))
            (substring hex 17 20)
            (substring hex 20 32))))

(defun mindmapper--org-file-p (file)
  "Return non-nil when FILE is an Org-format mind map."
  (and file
       (if (string-match-p "\\.\\(?:md\\|markdown\\)\\'" file)
           nil
         (or (string-match-p "\\.org\\'" file)
             (and (file-readable-p file)
                  (with-temp-buffer
                    (insert-file-contents file nil 0 4096)
                    (mindmapper--org-string-p (buffer-string))))))))

(defun mindmapper--org-source-p (&optional buffer)
  "Return non-nil when BUFFER or the current buffer is an Org map source."
  (with-current-buffer (or buffer (current-buffer))
    (and buffer-file-name (mindmapper--org-file-p buffer-file-name))))

(defun mindmapper--markdown-file-p (file)
  "Return non-nil when FILE is a Markdown-format mind map."
  (and file
       (if (string-match-p "\\.org\\'" file)
           nil
         (or (string-match-p "\\.\\(?:md\\|markdown\\)\\'" file)
             (and (file-readable-p file)
                  (with-temp-buffer
                    (insert-file-contents file nil 0 4096)
                    (mindmapper--markdown-string-p (buffer-string))))))))

(defun mindmapper--markdown-source-p (&optional buffer)
  "Return non-nil when BUFFER or the current buffer is a Markdown source."
  (with-current-buffer (or buffer (current-buffer))
    (and buffer-file-name (mindmapper--markdown-file-p buffer-file-name))))

(defun mindmapper--structured-file-p (file)
  "Return non-nil when FILE stores map metadata inline."
  (or (mindmapper--org-file-p file)
      (mindmapper--markdown-file-p file)))

(defun mindmapper--structured-source-p (&optional buffer)
  "Return non-nil when BUFFER or current buffer stores metadata inline."
  (or (mindmapper--org-source-p buffer)
      (mindmapper--markdown-source-p buffer)))

(defun mindmapper--org-tag-name (tag)
  "Return TAG normalized for a native Org tag."
  (replace-regexp-in-string "[^[:alnum:]_@#%]" "_" tag))

(defun mindmapper--org-links-string (ids)
  "Format link target IDS as dedicated Org link property text."
  (mapconcat (lambda (id) (format "[[id:%s]]" id)) ids " "))

(defun mindmapper--org-heading-level-at (pos)
  "Return the Org heading level at POS, or 0."
  (save-excursion
    (goto-char pos)
    (beginning-of-line)
    (let ((case-fold-search nil))
      (if (looking-at "^\\(\\*+\\)[ \t]")
          (length (match-string 1))
        0))))

(defun mindmapper--org-subtree-end-at (line-start level)
  "Return the buffer position where the heading at LINE-START ends."
  (save-excursion
    (goto-char line-start)
    (forward-line 1)
    (let ((case-fold-search nil)
          (done nil))
      (while (and (not (eobp)) (not done))
        (beginning-of-line)
        (if (and (looking-at "^\\(\\*+\\)[ \t]")
                 (<= (length (match-string 1)) level))
            (setq done t)
          (forward-line 1)))
      (point))))

(defun mindmapper--org-goto-heading (labels &optional occurrences)
  "Move point to the heading line for LABELS in the current Org buffer.
Return the position of the heading line start.  OCCURRENCES disambiguates
duplicate sibling labels, defaulting to `mindmapper--edit-occurrences'."
  (goto-char (point-min))
  (let ((search-start (point-min))
        (limit (point-max))
        (level 1)
        (target nil)
        (occurrences (or occurrences mindmapper--edit-occurrences))
        (label-index 0))
    (dolist (label labels)
      (goto-char search-start)
      (setq target nil)
      (let ((wanted (or (nth label-index occurrences) 0))
            (seen 0))
        (catch 'found
          (while (re-search-forward
                  (concat "^\\*\\{" (number-to-string level)
                          "\\}[ \t]+\\(.*\\)$")
                  limit t)
            (let* ((line-start (match-beginning 0))
                   (line (buffer-substring-no-properties
                          line-start (match-end 0)))
                   (parsed (mindmapper--org-split-heading line)))
              (when (equal (nth 1 parsed) label)
                (if (= seen wanted)
                    (setq target line-start)
                  (setq seen (1+ seen)))
                (when target
                  (throw 'found t)))))))
      (unless target
        (user-error "Cannot find node %S in the source" label))
      (let ((subtree-end (mindmapper--org-subtree-end-at target level)))
        (setq search-start
              (save-excursion
                (goto-char target)
                (forward-line 1)
                (point))
              limit subtree-end
              level (1+ level)
              label-index (1+ label-index))))
    (goto-char target)
    (beginning-of-line)
    (point)))

(defun mindmapper--org-heading-body-region (line-start _level)
  "Return (BODY-START . BODY-END) for the heading at LINE-START.
LEVEL is the heading level."
  (save-excursion
    (goto-char line-start)
    (forward-line 1)
    (when (looking-at-p "^[ \t]*:PROPERTIES:[ \t]*$")
      (forward-line 1)
      (while (and (not (eobp))
                  (not (looking-at-p "^[ \t]*:END:[ \t]*$")))
        (forward-line 1))
      (when (looking-at-p "^[ \t]*:END:[ \t]*$")
        (forward-line 1)))
    (let ((start (point))
          (end (save-excursion
                 (goto-char (point))
                 (if (re-search-forward "^\\*+[ \t]" nil t)
                     (match-beginning 0)
                   (point-max)))))
      (cons start end))))

(defun mindmapper--org-property-drawer-bounds (line-start)
  "Return (START . END) of the property drawer at LINE-START, or nil."
  (save-excursion
    (goto-char line-start)
    (forward-line 1)
    (when (looking-at-p "^[ \t]*:PROPERTIES:[ \t]*$")
      (let ((start (point)))
        (forward-line 1)
        (while (and (not (eobp))
                    (not (looking-at-p "^[ \t]*:END:[ \t]*$")))
          (forward-line 1))
        (when (looking-at-p "^[ \t]*:END:[ \t]*$")
          (forward-line 1)
          (cons start (point)))))))

(defun mindmapper--org-get-properties-at (line-start)
  "Return the property alist at heading LINE-START."
  (save-excursion
    (goto-char line-start)
    (forward-line 1)
    (let (props)
      (when (looking-at-p "^[ \t]*:PROPERTIES:[ \t]*$")
        (forward-line 1)
        (while (and (not (eobp))
                    (not (looking-at-p "^[ \t]*:END:[ \t]*$")))
          (let ((line (buffer-substring-no-properties
                       (line-beginning-position) (line-end-position))))
            (when (string-match
                   "\\`[ \t]*:\\([^: \t]+\\):[ \t]*\\(.*\\)\\'" line)
              (push (cons (upcase (match-string 1 line))
                          (string-trim (match-string 2 line)))
                    props)))
          (forward-line 1)))
      (nreverse props))))

(defun mindmapper--org-set-property-at (line-start key value)
  "Set property KEY to VALUE at heading LINE-START.
Remove KEY when VALUE is nil."
  (let* ((key (upcase key))
         (props (mindmapper--org-get-properties-at line-start))
         (cell (assoc key props))
         (bounds (mindmapper--org-property-drawer-bounds line-start)))
    (if value
        (if cell
            (setcdr cell value)
          (setq props (append props (list (cons key value)))))
      (setq props (assoc-delete-all key props)))
    (if bounds
        (progn
          (delete-region (car bounds) (cdr bounds))
          (when props
            (goto-char (car bounds))
            (insert ":PROPERTIES:\n"
                    (mapconcat (lambda (entry)
                                 (format ":%s: %s" (car entry) (cdr entry)))
                               props "\n")
                    "\n:END:\n")))
      (when value
        (goto-char line-start)
        (forward-line 1)
        (insert ":PROPERTIES:\n"
                (format ":%s: %s\n" key value)
                ":END:\n")))))

(defun mindmapper--org-ensure-id-at (line-start)
  "Return heading LINE-START's ID, creating one when missing."
  (let ((id (cdr (assoc "ID" (mindmapper--org-get-properties-at line-start)))))
    (unless (and id (not (string-empty-p id)))
      (setq id (mindmapper--new-uuid))
      (mindmapper--org-set-property-at line-start "ID" id))
    id))

(defun mindmapper--org-format-detail (text)
  "Return TEXT formatted as heading body text."
  (when (and text (not (string-empty-p (string-trim text))))
    (concat
     (mapconcat (lambda (line)
                  (if (string-match-p "\\`\\*+[ \t]" line)
                      (concat " " line)
                    line))
                (split-string (string-trim-right text "\n") "\n")
                "\n")
     "\n")))

(defun mindmapper--org-format-heading
    (label level &optional id detail tags links bookmark todo)
  "Return an Org heading string for LABEL at LEVEL with properties."
  (let* ((tag-suffix
          (if tags
              (concat " :"
                      (mapconcat #'mindmapper--org-tag-name tags ":")
                      ":")
            ""))
         (props nil))
    (when id (push (cons "ID" id) props))
    (when links
      (push (cons "LINKS" (mindmapper--org-links-string links)) props))
    (when bookmark (push (cons "BOOKMARK" "t") props))
    (concat
     (make-string level ?*) " "
     (if todo (concat todo " ") "")
     label tag-suffix "\n"
     (if props
         (concat ":PROPERTIES:\n"
                 (mapconcat (lambda (entry)
                              (format ":%s: %s" (car entry) (cdr entry)))
                            (nreverse props) "\n")
                 "\n:END:\n")
       "")
     (or (mindmapper--org-format-detail detail) ""))))

(defun mindmapper-view--file-state (file)
  "Return a comparable state tuple for FILE, or nil when unreadable."
  (let ((attrs (and file (file-attributes file))))
    (when attrs
      (list (file-attribute-modification-time attrs)
            (file-attribute-size attrs)
            (file-attribute-inode-number attrs)))))

(defun mindmapper-view--remember-source-state ()
  "Record the current on-disk state of this view's source file."
  (setq mindmapper-view--source-file-state
        (and mindmapper--file
             (file-readable-p mindmapper--file)
             (mindmapper-view--file-state mindmapper--file))))

(defun mindmapper--note-source-saved (file)
  "Update source file state in views showing FILE after a save."
  (when file
    (let ((file (expand-file-name file))
          (state (mindmapper-view--file-state file)))
      (dolist (buffer (buffer-list))
        (with-current-buffer buffer
          (when (and (derived-mode-p 'mindmapper-view-mode)
                     mindmapper--file
                     (equal (expand-file-name mindmapper--file) file))
            (setq mindmapper-view--source-file-state state)))))))

(defun mindmapper-view--ensure-source-current ()
  "Signal an error when the view's source changed since it was refreshed."
  (when (derived-mode-p 'mindmapper-view-mode)
    (let ((source mindmapper--source))
      (unless (and (buffer-live-p source) (buffer-file-name source))
        (user-error
         "Source buffer is gone; reopen the map before editing"))
      (unless (and mindmapper--file (file-readable-p mindmapper--file))
        (user-error
         "Source file is missing or unreadable; revert the file and refresh the view before editing"))
      (when (buffer-modified-p source)
        (user-error
         "Source buffer has unsaved changes; save or revert it before editing"))
      (let ((current (mindmapper-view--file-state mindmapper--file)))
        (when (and mindmapper-view--source-file-state
                   (not (equal current mindmapper-view--source-file-state)))
          (user-error
           "Source file changed since the view was last refreshed; revert the file and refresh the view before editing"))))))

(defun mindmapper--save-source-buffer (source)
  "Save SOURCE without refreshing views, recording its new file state."
  (with-current-buffer source
    (when (buffer-file-name source)
      (let ((mindmapper--inhibit-refresh t))
        (save-buffer))
      (mindmapper--note-source-saved (buffer-file-name source)))))

(defun mindmapper--org-save-source (source)
  "Save SOURCE buffer without triggering recursive view refreshes."
  (mindmapper--save-source-buffer source))

(defun mindmapper--org-edit-source (file fn)
  "Edit FILE's Org source after calling FN in the source buffer."
  (mindmapper-view--ensure-source-current)
  (let ((source (or (and (buffer-live-p mindmapper--source)
                         (equal (buffer-file-name mindmapper--source) file)
                         mindmapper--source)
                    (find-file-noselect file))))
    (with-current-buffer source (save-excursion
      (when (buffer-modified-p)
        (user-error "Source buffer has unsaved changes; save it first"))
      (funcall fn)
      (mindmapper--org-save-source source)))
    source))

(defun mindmapper--org-set-detail-at (line-start level text)
  "Set heading LINE-START at LEVEL to have detail body TEXT."
  (let* ((region (mindmapper--org-heading-body-region line-start level))
         (formatted (mindmapper--org-format-detail text)))
    (goto-char (car region))
    (delete-region (car region) (cdr region))
    (when formatted
      (insert formatted))))

(defun mindmapper--org-set-tags-at (line-start level tags)
  "Set native Org heading tags at LINE-START with LEVEL to TAGS."
  (let* ((line-end (save-excursion
                     (goto-char line-start)
                     (line-end-position)))
         (line (buffer-substring-no-properties line-start line-end))
         (parsed (mindmapper--org-split-heading line))
         (title (nth 1 parsed))
         (todo (nth 3 parsed))
         (tag-suffix
          (if tags
              (concat " :"
                      (mapconcat #'mindmapper--org-tag-name tags ":")
                      ":")
            ""))
         (new-line (concat (make-string level ?*) " "
                           (if todo (concat todo " ") "")
                           title tag-suffix)))
    (goto-char line-start)
    (delete-region line-start line-end)
    (insert new-line)))

(defun mindmapper--org-insert-heading
    (position level label &optional detail tags links bookmark id todo)
  "Insert a new heading for LABEL at POSITION on LEVEL.
Return the new heading's structural path segment data as a plist."
  (let ((id (or id (mindmapper--new-uuid))))
    (goto-char position)
    (unless (bolp)
      (insert "\n"))
    (insert (mindmapper--org-format-heading
             label level id detail tags links bookmark todo))
    (list :id id :label label :level level)))

(defun mindmapper--org-insert-child-at-buffer (parent-labels label)
  "Insert a new child heading LABEL under PARENT-LABELS in this buffer."
  (let* ((pos (mindmapper--org-goto-heading parent-labels))
         (level (mindmapper--org-heading-level-at pos))
         (end (mindmapper--org-subtree-end-at pos level)))
    (mindmapper--org-insert-heading end (1+ level) label)
    (append parent-labels (list label))))

(defun mindmapper--org-insert-sibling-at-buffer (labels label)
  "Insert a sibling heading LABEL after heading LABELS in this buffer."
  (let* ((pos (mindmapper--org-goto-heading labels))
         (level (mindmapper--org-heading-level-at pos)))
    (when (= level 1)
      (user-error "Cannot add a sibling to the root node"))
    (let ((end (mindmapper--org-subtree-end-at pos level)))
      (mindmapper--org-insert-heading end level label)
      (append (butlast labels) (list label)))))

(defun mindmapper--org-find-heading-for-edit (labels)
  "Move to heading LABELS in the current Org buffer.
Return (LINE-START . LEVEL)."
  (let ((pos (mindmapper--org-goto-heading labels)))
    (cons pos (mindmapper--org-heading-level-at pos))))

(defun mindmapper--markdown-heading-level-at (pos)
  "Return the Markdown heading level at POS, or 0."
  (save-excursion
    (goto-char pos)
    (beginning-of-line)
    (let ((parsed (mindmapper--markdown-split-heading
                   (buffer-substring-no-properties
                    (line-beginning-position) (line-end-position)))))
      (or (nth 0 parsed) 0))))

(defun mindmapper--markdown-subtree-end-at (line-start level)
  "Return the buffer position where Markdown heading LINE-START ends."
  (save-excursion
    (goto-char line-start)
    (forward-line 1)
    (let ((fence nil)
          (end nil))
      (while (and (not end) (not (eobp)))
        (let* ((line (buffer-substring-no-properties
                      (line-beginning-position) (line-end-position)))
               (old-fence fence)
               (next-fence (mindmapper--markdown-update-fence line fence))
               (heading (and (null old-fence) (null next-fence)
                             (mindmapper--markdown-split-heading line))))
          (setq fence next-fence)
          (if (and heading (<= (nth 0 heading) level))
              (setq end (line-beginning-position))
            (forward-line 1))))
      (or end (point-max)))))

(defun mindmapper--markdown-goto-heading (labels &optional occurrences)
  "Move to the Markdown heading for LABELS in the current buffer.
Return the heading line start.  OCCURRENCES disambiguates duplicate
sibling labels, defaulting to `mindmapper--edit-occurrences'."
  (goto-char (point-min))
  (let ((search-start (point-min))
        (limit (point-max))
        (level 1)
        (target nil)
        (occurrences (or occurrences mindmapper--edit-occurrences))
        (label-index 0))
    (dolist (label labels)
      (goto-char search-start)
      (setq target nil)
      (let ((fence nil)
            (wanted (or (nth label-index occurrences) 0))
            (seen 0))
        (catch 'found
          (while (and (not (eobp)) (< (point) limit))
            (let* ((line-start (line-beginning-position))
                   (line (buffer-substring-no-properties
                          line-start (line-end-position)))
                   (old-fence fence)
                   (next-fence (mindmapper--markdown-update-fence line fence))
                   (heading (and (null old-fence) (null next-fence)
                                 (mindmapper--markdown-split-heading line))))
              (setq fence next-fence)
              (when (and heading
                         (= (nth 0 heading) level)
                         (equal (nth 1 heading) label))
                (if (= seen wanted)
                    (setq target line-start)
                  (setq seen (1+ seen)))
                (when target
                  (throw 'found t))))
            (forward-line 1))))
      (unless target
        (user-error "Cannot find node %S in the source" label))
      (let ((subtree-end
             (mindmapper--markdown-subtree-end-at target level)))
        (setq search-start
              (save-excursion
                (goto-char target)
                (forward-line 1)
                (point))
              limit subtree-end
              level (1+ level)
              label-index (1+ label-index))))
    (goto-char target)
    (beginning-of-line)
    (point)))

(defun mindmapper--markdown-metadata-bounds (line-start)
  "Return (START . END) of the Markdown metadata comment after heading."
  (save-excursion
    (goto-char line-start)
    (forward-line 1)
    (while (and (not (eobp)) (looking-at-p "^[ \t]*$"))
      (forward-line 1))
    (when (looking-at-p "^[ \t]*<!--[ \t]*mindmapper\\b")
      (let ((start (line-beginning-position)))
        (if (looking-at-p ".*-->[ \t]*$")
            (progn (forward-line 1) (cons start (point)))
          (forward-line 1)
          (while (and (not (eobp))
                      (not (looking-at-p
                            "^[ \t]*\\(?::END:[ \t]*\\)?-->")))
            (forward-line 1))
          (when (looking-at-p "^[ \t]*\\(?::END:[ \t]*\\)?-->")
            (forward-line 1))
          (cons start (point)))))))

(defun mindmapper--markdown-heading-body-region (line-start)
  "Return (BODY-START . BODY-END) for Markdown heading at LINE-START."
  (save-excursion
    (let* ((bounds (mindmapper--markdown-metadata-bounds line-start))
           (start (if bounds
                      (cdr bounds)
                    (goto-char line-start)
                    (forward-line 1)
                    (point)))
           (end nil)
           (fence nil))
      (goto-char start)
      (while (and (not end) (not (eobp)))
        (let* ((line (buffer-substring-no-properties
                      (line-beginning-position) (line-end-position)))
               (old-fence fence)
               (next-fence (mindmapper--markdown-update-fence line fence))
               (heading (and (null old-fence) (null next-fence)
                             (mindmapper--markdown-split-heading line))))
          (setq fence next-fence)
          (if heading
              (setq end (line-beginning-position))
            (forward-line 1))))
      (cons start (or end (point-max))))))

(defun mindmapper--markdown-get-properties-at (line-start)
  "Return the metadata property alist at Markdown heading LINE-START."
  (let ((bounds (mindmapper--markdown-metadata-bounds line-start)))
    (when bounds
      (save-excursion
        (goto-char (car bounds))
        (forward-line 1)
        (let (props)
          (while (< (point) (cdr bounds))
            (let ((line (buffer-substring-no-properties
                         (line-beginning-position) (line-end-position))))
              (when (string-match
                     "\\`[ \t]*:\\([^: \t]+\\):[ \t]*\\(.*\\)\\'" line)
                (let ((key (upcase (match-string 1 line)))
                      (value (string-trim (match-string 2 line))))
                  (unless (equal key "END")
                    (push (cons key value) props)))))
            (forward-line 1))
          (nreverse props))))))

(defun mindmapper--markdown-format-properties (props)
  "Return a hidden Markdown metadata comment for PROPS."
  (when props
    (concat "<!-- mindmapper\n"
            (mapconcat (lambda (entry)
                         (format ":%s: %s" (car entry) (cdr entry)))
                       props "\n")
            "\n:END: -->\n")))

(defun mindmapper--markdown-set-property-at (line-start key value)
  "Set property KEY to VALUE at Markdown heading LINE-START."
  (let* ((key (upcase key))
         (props (mindmapper--markdown-get-properties-at line-start))
         (cell (assoc key props))
         (bounds (mindmapper--markdown-metadata-bounds line-start)))
    (if value
        (if cell
            (setcdr cell value)
          (setq props (append props (list (cons key value)))))
      (setq props (assoc-delete-all key props)))
    (if bounds
        (progn
          (delete-region (car bounds) (cdr bounds))
          (when props
            (goto-char (car bounds))
            (insert (mindmapper--markdown-format-properties props))))
      (when value
        (goto-char line-start)
        (end-of-line)
        (insert "\n\n"
                (mindmapper--markdown-format-properties props))))))

(defun mindmapper--markdown-ensure-id-at (line-start)
  "Return Markdown heading LINE-START's ID, creating one when missing."
  (let ((id (cdr (assoc "ID"
                        (mindmapper--markdown-get-properties-at line-start)))))
    (unless (and id (not (string-empty-p id)))
      (setq id (mindmapper--new-uuid))
      (mindmapper--markdown-set-property-at line-start "ID" id))
    id))

(defun mindmapper--markdown-format-detail (text)
  "Return TEXT formatted as Markdown heading body text."
  (when (and text (not (string-empty-p (string-trim text))))
    (let ((fence nil)
          (lines nil))
      (dolist (line (split-string (string-trim-right text "\n") "\n"))
        (let* ((old-fence fence)
               (next-fence (mindmapper--markdown-update-fence line fence)))
          (setq fence next-fence)
          (push (if (and (null old-fence) (null next-fence)
                         (string-match-p "\\`#+[ \t]" line))
                    (concat "\\" line)
                  line)
                lines)))
      (concat (mapconcat #'identity (nreverse lines) "\n") "\n"))))

(defun mindmapper--markdown-format-heading
    (label level id detail tags links bookmark &optional todo)
  "Return a Markdown heading string with hidden metadata properties."
  (let ((props nil))
    (when id (push (cons "ID" id) props))
    (when tags
      (push (cons "TAGS"
                  (mapconcat #'mindmapper--org-tag-name tags " "))
            props))
    (when links
      (push (cons "LINKS" (mindmapper--org-links-string links)) props))
    (when bookmark (push (cons "BOOKMARK" "t") props))
    (when todo (push (cons "TODO" todo) props))
    (concat
     (make-string level ?#) " " label "\n\n"
     (mindmapper--markdown-format-properties (nreverse props))
     (if detail
         (concat "\n" (mindmapper--markdown-format-detail detail))
       ""))))

(defun mindmapper--markdown-edit-source (file fn)
  "Edit Markdown word FILE's source buffer after calling FN."
  (mindmapper--org-edit-source file fn))

(defun mindmapper--markdown-set-detail-at (line-start text)
  "Set Markdown heading LINE-START to have detail body TEXT."
  (let* ((bounds (mindmapper--markdown-metadata-bounds line-start))
         (region (mindmapper--markdown-heading-body-region line-start))
         (formatted (mindmapper--markdown-format-detail text)))
    (goto-char (car region))
    (delete-region (car region) (cdr region))
    (when formatted
      (insert (if bounds "\n" "") formatted))))

(defun mindmapper--markdown-insert-heading (position level label)
  "Insert a Markdown heading for LABEL at POSITION on LEVEL.
Return the generated ID."
  (let ((id (mindmapper--new-uuid)))
    (goto-char position)
    (unless (bolp)
      (insert "\n"))
    (insert (mindmapper--markdown-format-heading label level id nil nil nil nil))
    id))

(defun mindmapper--markdown-insert-child-at-buffer (parent-labels label)
  "Insert a new Markdown child heading LABEL under PARENT-LABELS."
  (let* ((pos (mindmapper--markdown-goto-heading parent-labels))
         (level (mindmapper--markdown-heading-level-at pos))
         (end (mindmapper--markdown-subtree-end-at pos level)))
    (mindmapper--markdown-insert-heading end (1+ level) label)
    (append parent-labels (list label))))

(defun mindmapper--markdown-insert-sibling-at-buffer (labels label)
  "Insert a sibling Markdown heading LABEL after heading LABELS."
  (let* ((pos (mindmapper--markdown-goto-heading labels))
         (level (mindmapper--markdown-heading-level-at pos)))
    (when (= level 1)
      (user-error "Cannot add a sibling to the root node"))
    (let ((end (mindmapper--markdown-subtree-end-at pos level)))
      (mindmapper--markdown-insert-heading end level label)
      (append (butlast labels) (list label)))))

(defun mindmapper--markdown-insert-tree-headings (nodes level)
  "Insert NODES as Markdown headings at LEVEL in the current buffer."
  (dolist (node nodes)
    (let ((id (mindmapper--new-uuid)))
      (insert (mindmapper--markdown-format-heading
               (car node) level id nil nil nil nil))
      (mindmapper--markdown-insert-tree-headings (cdr node) (1+ level)))))

(defun mindmapper--markdown-write-tags (file labels tags)
  "Write tags TAGS into Markdown metadata for heading LABELS in FILE."
  (mindmapper--markdown-edit-source
   file
   (lambda ()
     (save-excursion
       (let ((pos (mindmapper--markdown-goto-heading labels)))
         (mindmapper--markdown-set-property-at
          pos "TAGS"
          (and tags
               (mapconcat #'mindmapper--org-tag-name tags " "))))))))

(defun mindmapper--markdown-write-bookmark (file labels bookmarked)
  "Set or clear BOOKMARK metadata for Markdown heading LABELS in FILE."
  (mindmapper--markdown-edit-source
   file
   (lambda ()
     (save-excursion
       (let ((pos (mindmapper--markdown-goto-heading labels)))
         (mindmapper--markdown-set-property-at
          pos "BOOKMARK" (and bookmarked "t")))))))

(defun mindmapper--markdown-update-links-at (line-start fn)
  "Update LINKS metadata at Markdown heading LINE-START using FN on IDs."
  (let* ((props (mindmapper--markdown-get-properties-at line-start))
         (ids (mindmapper--org-parse-links
               (or (cdr (assoc "LINKS" props)) "")))
         (new (funcall fn (delete-dups (copy-sequence ids)))))
    (mindmapper--markdown-set-property-at
     line-start "LINKS"
     (and new (mindmapper--org-links-string new)))))

(defun mindmapper--markdown-add-link-file (file a-labels b-labels
                                                &optional a-occ b-occ)
  "Add a reciprocal Markdown metadata link between A-LABELS and B-LABELS.
A-OCC and B-OCC disambiguate duplicate labels."
  (unless (equal a-labels b-labels)
    (mindmapper--markdown-edit-source
     file
     (lambda ()
       (save-excursion
         (let* ((mindmapper--edit-occurrences a-occ)
                (pos (mindmapper--markdown-goto-heading a-labels))
                (a-id (mindmapper--markdown-ensure-id-at pos))
                (mindmapper--edit-occurrences b-occ)
                (pos (mindmapper--markdown-goto-heading b-labels))
                (b-id (mindmapper--markdown-ensure-id-at pos)))
           (unless (equal a-id b-id)
             (let ((mindmapper--edit-occurrences a-occ)
                   (pos (mindmapper--markdown-goto-heading a-labels)))
               (mindmapper--markdown-update-links-at
                pos (lambda (ids)
                      (if (member b-id ids) ids
                        (append ids (list b-id))))))
             (let ((mindmapper--edit-occurrences b-occ)
                   (pos (mindmapper--markdown-goto-heading b-labels)))
               (mindmapper--markdown-update-links-at
                pos (lambda (ids)
                      (if (member a-id ids) ids
                        (append ids (list a-id)))))))))))))
(defun mindmapper--markdown-remove-id-from-links (id)
  "Remove target ID from all Markdown LINKS metadata in this buffer."
  (when id
    (let (positions)
      (save-excursion
        (goto-char (point-min))
        (let ((fence nil))
          (while (and (not (eobp)) (< (point) (point-max)))
            (let* ((line-start (line-beginning-position))
                   (line (buffer-substring-no-properties
                          line-start (line-end-position)))
                   (old-fence fence)
                   (next-fence (mindmapper--markdown-update-fence line fence)))
              (setq fence next-fence)
              (when (and (null old-fence) (null next-fence)
                         (mindmapper--markdown-split-heading line))
                (push line-start positions)))
            (forward-line 1))))
      (dolist (pos (sort positions #'>))
        (save-excursion
          (mindmapper--markdown-update-links-at
           pos (lambda (ids) (delete id ids))))))))

(defun mindmapper--markdown-point-path ()
  "Return the structural path of the Markdown heading containing point."
  (when (mindmapper--markdown-source-p)
    (let ((target (line-beginning-position))
          (fence nil)
          (stack nil)
          (found '(root)))
      (save-restriction
        (widen)
        (save-excursion
          (goto-char (point-min))
          (catch 'done
            (while (<= (line-beginning-position) target)
              (let* ((line (buffer-substring-no-properties
                            (line-beginning-position) (line-end-position)))
                     (old-fence fence)
                     (next-fence (mindmapper--markdown-update-fence line fence))
                     (heading (and (null old-fence) (null next-fence)
                                   (mindmapper--markdown-split-heading line))))
                (setq fence next-fence)
                (when heading
                  (let ((level (nth 0 heading)))
                    (while (and stack (>= (car (car stack)) level))
                      (pop stack))
                    (if (null stack)
                        (when (= level 1)
                          (setq found '(root))
                          (push (list 1 found 0) stack))
                      (let* ((parent (car stack))
                             (index (nth 2 parent))
                             (path (append (nth 1 parent) (list index))))
                        (setf (nth 2 parent) (1+ index))
                        (setq found path)
                        (push (list level path 0) stack))))))
              (if (eobp)
                  (throw 'done nil)
                (forward-line 1))))))
      found)))

(defun mindmapper--org-point-path ()
  "Return the structural path of the heading containing point.
Works for both Org and Markdown mind map buffers."
  (if (mindmapper--markdown-source-p)
      (mindmapper--markdown-point-path)
    (when (mindmapper--org-source-p)
      (let ((target (line-beginning-position))
            (stack nil)
            (found '(root)))
        (save-restriction
          (widen)
          (save-excursion
            (let ((limit (save-excursion
                           (goto-char target)
                           (line-end-position))))
              (goto-char (point-min))
              (while (re-search-forward "^\\(\\*+\\)[ \t]" limit t)
                (let ((level (length (match-string-no-properties 1))))
                  (while (and stack (>= (car (car stack)) level))
                    (pop stack))
                  (if (null stack)
                      (when (= level 1)
                        (setq found '(root))
                        (push (list 1 found 0) stack))
                    (let* ((parent (car stack))
                           (index (nth 2 parent))
                           (path (append (nth 1 parent) (list index))))
                      (setf (nth 2 parent) (1+ index))
                      (setq found path)
                      (push (list level path 0) stack))))))))
        found))))

(defun mindmapper--org-write-tags (file labels tags)
  "Write native Org tags TAGS on heading LABELS in FILE."
  (mindmapper--org-edit-source
   file
   (lambda ()
     (save-excursion
       (pcase-let ((`(,pos . ,level)
                    (mindmapper--org-find-heading-for-edit labels)))
         (mindmapper--org-set-tags-at pos level tags))))))

(defun mindmapper--org-tree-annotations (file)
  "Return annotation hashes derived from structured map FILE.
The plist contains :details, :tags, :links, :bookmarks and :todo."
  (let* ((mindmapper--tree (mindmapper-parse-file file))
         (details (make-hash-table :test 'equal))
         (tags (make-hash-table :test 'equal))
         (links (make-hash-table :test 'equal))
         (bookmarks (make-hash-table :test 'equal))
         (todo (make-hash-table :test 'equal))
         (id-map (make-hash-table :test 'equal))
         (node-links (make-hash-table :test 'equal))
         (root-label (mindmapper-node-label mindmapper--tree)))
    (cl-labels
        ((walk (node path labels)
           (when (mindmapper-node-detail node)
             (puthash labels (mindmapper-node-detail node) details))
           (when (mindmapper-node-tags node)
             (puthash labels (copy-sequence (mindmapper-node-tags node)) tags))
           (when (mindmapper-node-bookmark node)
             (puthash labels path bookmarks))
           (when (mindmapper-node-todo node)
             (puthash labels (mindmapper-node-todo node) todo))
           (when (mindmapper-node-id node)
             (puthash (mindmapper-node-id node) labels id-map))
           (when (mindmapper-node-links node)
             (puthash labels (copy-sequence (mindmapper-node-links node))
                      node-links))
           (let ((index 0))
             (dolist (child (mindmapper-node-children node))
               (walk child
                     (append path (list index))
                     (append labels (list (mindmapper-node-label child))))
               (setq index (1+ index))))))
      (walk mindmapper--tree '(root) (list root-label)))
    (maphash
     (lambda (labels ids)
       (dolist (id ids)
         (let ((target (gethash id id-map)))
           (when (and target (not (equal target labels)))
             (cl-pushnew target (gethash labels links) :test #'equal)
             (cl-pushnew labels (gethash target links) :test #'equal)))))
     node-links)
    (list :tree mindmapper--tree
          :details details :tags tags :links links :bookmarks bookmarks
          :todo todo)))

(defun mindmapper--read-view-annotations (file)
  "Return all view annotation tables for FILE.
Org/Markdown metadata is parsed once from FILE."
  (if (and file (mindmapper--structured-file-p file))
      (mindmapper--org-tree-annotations file)
    (list :tree nil
          :details (make-hash-table :test 'equal)
          :tags (make-hash-table :test 'equal)
          :links (make-hash-table :test 'equal)
          :bookmarks (make-hash-table :test 'equal)
          :todo (make-hash-table :test 'equal))))

(defun mindmapper--org-update-links-at (line-start fn)
  "Update LINKS property at heading LINE-START using FN on IDs."
  (let* ((props (mindmapper--org-get-properties-at line-start))
         (ids (mindmapper--org-parse-links
               (or (cdr (assoc "LINKS" props)) "")))
         (new (funcall fn (delete-dups (copy-sequence ids)))))
    (mindmapper--org-set-property-at
     line-start "LINKS"
     (and new (mindmapper--org-links-string new)))))

(defun mindmapper--org-add-link-file (file a-labels b-labels
                                           &optional a-occ b-occ)
  "Add a reciprocal Org link between A-LABELS and B-LABELS in FILE.
A-OCC and B-OCC disambiguate duplicate labels."
  (unless (equal a-labels b-labels)
    (mindmapper--org-edit-source
     file
     (lambda ()
       (save-excursion
         (let* ((mindmapper--edit-occurrences a-occ)
                (pos (mindmapper--org-goto-heading a-labels))
                (a-id (mindmapper--org-ensure-id-at pos))
                (mindmapper--edit-occurrences b-occ)
                (pos (mindmapper--org-goto-heading b-labels))
                (b-id (mindmapper--org-ensure-id-at pos)))
           (unless (equal a-id b-id)
             (let ((mindmapper--edit-occurrences a-occ)
                   (pos (mindmapper--org-goto-heading a-labels)))
               (mindmapper--org-update-links-at
                pos (lambda (ids)
                      (if (member b-id ids) ids
                        (append ids (list b-id))))))
             (let ((mindmapper--edit-occurrences b-occ)
                   (pos (mindmapper--org-goto-heading b-labels)))
               (mindmapper--org-update-links-at
                pos (lambda (ids)
                      (if (member a-id ids) ids
                        (append ids (list a-id)))))))))))))

(defun mindmapper--org-remove-id-from-links (id)
  "Remove target ID from all LINKS properties in the current Org buffer."
  (when id
    (let (positions)
      (save-excursion
        (goto-char (point-min))
        (while (re-search-forward "^\\*+[ \t]" nil t)
          (push (match-beginning 0) positions)))
      (dolist (pos (sort positions #'>))
        (save-excursion
          (mindmapper--org-update-links-at
           pos (lambda (ids) (delete id ids))))))))

(defun mindmapper--org-write-bookmark (file labels bookmarked)
  "Set or clear the BOOKMARK heading property for LABELS in FILE."
  (mindmapper--org-edit-source
   file
   (lambda ()
     (save-excursion
       (let ((pos (mindmapper--org-goto-heading labels)))
         (mindmapper--org-set-property-at
          pos "BOOKMARK" (and bookmarked "t")))))))

;;; Shared tree and view helpers

(defconst mindmapper--root-path '(root)
  "Path of the root node.  Paths are lists of child indices.")


(defvar-local mindmapper--marked nil
  "Hash table of paths marked for moving, deleting and freeform views.")

(defvar-local mindmapper--tree nil
  "Root node of the map shown in the current buffer.")

(defvar-local mindmapper--details nil
  "Hash table of node detail texts, keyed by label paths.")

(defvar-local mindmapper--links nil
  "Hash table of label paths to lists of linked label paths.")


(defvar-local mindmapper--tags nil
  "Hash table of node tag lists, keyed by label paths.")

(defvar-local mindmapper--bookmarks nil
  "Hash table of bookmarked label paths in the current map.")

(defvar-local mindmapper--todo nil
  "Hash table mapping label paths to \"TODO\" or \"DONE\" states.")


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


(defun mindmapper--path-occurrences (path)
  "Return per-level duplicate-label occurrence indices for structural PATH.
Each element counts earlier siblings with the same label as the node at
that level; the root entry is always 0."
  (when (and mindmapper--tree path)
    (let ((node mindmapper--tree)
          (occurrences (list 0)))
      (dolist (index (cdr path) (nreverse occurrences))
        (let* ((children (mindmapper-node-children node))
               (child (nth index children))
               (label (mindmapper-node-label child))
               (occurrence
                (cl-loop for i from 0 below index
                         count (equal (mindmapper-node-label
                                       (nth i children))
                                      label))))
          (push occurrence occurrences)
          (setq node child))))))


(defun mindmapper-view--labels-ambiguous-p (path)
  "Return non-nil when PATH has a duplicate-label sibling at any level."
  (let ((node mindmapper--tree)
        (ambiguous nil))
    (dolist (index (cdr path) ambiguous)
      (let* ((children (mindmapper-node-children node))
             (label (mindmapper-node-label (nth index children)))
             (matches (cl-count-if
                       (lambda (child)
                         (equal (mindmapper-node-label child) label))
                       children)))
        (when (> matches 1)
          (setq ambiguous t))
        (setq node (nth index children))))))

(defun mindmapper--child-path (path index)
  "Return the path of child INDEX of the node at PATH."
  (append path (list index)))

(defun mindmapper--code-block-at (path)
  "Return the code block entry for the node at PATH, or nil."
  (when mindmapper--tree
    (let* ((node (ignore-errors (mindmapper--node-at path)))
           (language (and node
                          (mindmapper--code-block-language
                           (mindmapper-node-label node)))))
      (when language
        (list :language language
              :text (mapconcat
                     (lambda (child)
                       (mindmapper--code-line-text
                        (mindmapper-node-label child)))
                     (mindmapper-node-children node)
                     "\n"))))))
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


(defun mindmapper--tag-suffix (tags path)
  "Return the propertized inline tag suffix for TAGS at PATH."
  (when tags
    (let ((text (mapconcat (lambda (tag) (concat "#" tag)) tags " ")))
      (when (and mindmapper-tag-display-limit
                 (> (length text) mindmapper-tag-display-limit))
        (setq text (truncate-string-to-width
                    text mindmapper-tag-display-limit nil nil "…")))
      (concat " " (propertize text
                              'face 'mindmapper-tag
                              'mindmapper-path path)))))


;;; View state and commands

(defvar-local mindmapper--collapsed nil
  "Hash table of collapsed node paths in the current buffer.")

(defvar-local mindmapper--source nil
  "Source buffer the view was built from.")

(defvar-local mindmapper--file nil
  "File the view was built from, if any.")


(defvar-local mindmapper--nav-history nil
  "Label paths visited by jumps in this view.")
(defvar-local mindmapper--nav-index -1
  "Current position in `mindmapper--nav-history'.")
(defvar-local mindmapper--nav-suppress nil
  "Non-nil while moving through navigation history.")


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


(defun mindmapper--path-at-point ()
  "Return the node path at point, or nil."
  (or (get-text-property (point) 'mindmapper-path)
      (and (> (point) (point-min))
           (get-text-property (1- (point)) 'mindmapper-path))))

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

(defun mindmapper--node-at (path)
  "Return the node at PATH in the current map."
  (let ((node mindmapper--tree))
    (dolist (index (cdr path))
      (setq node (nth index (mindmapper-node-children node))))
    (or node (user-error "No such node"))))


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

(defun mindmapper--markdown-shift-headings (text delta)
  "Shift Markdown heading levels in TEXT by DELTA, preserving fences."
  (let ((fence nil)
        (lines nil))
    (dolist (line (split-string text "\n"))
      (let* ((old-fence fence)
             (next-fence (mindmapper--markdown-update-fence line fence))
             (heading (and (null old-fence) (null next-fence)
                           (string-match "\\`\\(#+\\)[ \t]" line))))
        (setq fence next-fence)
        (push (if heading
                  (let ((level (length (match-string 1 line))))
                    (concat (make-string (max 1 (+ level delta)) ?#)
                            (substring line (match-end 1))))
                line)
              lines)))
    (mapconcat #'identity (nreverse lines) "\n")))

(defun mindmapper--move-nodes-to (nodes dest-labels &optional node-paths dest-path)
  "Move NODES, a list of label paths, under the node DEST-LABELS.
NODE-PATHS and DEST-PATH disambiguate duplicate labels.  The source file
is edited and saved; every view is refreshed."
  (mindmapper-view--ensure-source-current)
  (let ((node-pairs
         (cl-loop for labels in nodes
                  for path in node-paths
                  collect (list labels
                                (and path
                                     (mindmapper--path-occurrences path)))))
        (dest-occ (and dest-path
                       (mindmapper--path-occurrences dest-path)))
        (source (mindmapper--live-source)))
    (unless source
      (user-error "Source buffer is gone"))
    (with-current-buffer source (save-excursion
      (when (buffer-modified-p)
        (user-error "Source buffer has unsaved changes; save it first"))
      (mindmapper--sync-source-buffer source)
      (cond
       ((mindmapper--org-source-p)
        (let ((records nil))
          (dolist (pair node-pairs)
            (let* ((labels (car pair))
                   (mindmapper--edit-occurrences (cadr pair))
                   (pos (mindmapper--org-goto-heading labels))
                   (level (mindmapper--org-heading-level-at pos))
                   (end (mindmapper--org-subtree-end-at pos level)))
              (push (list (line-beginning-position) end level
                          (buffer-substring-no-properties
                           (line-beginning-position) end))
                    records)))
          (dolist (record (sort (copy-sequence records)
                                (lambda (a b) (> (car a) (car b)))))
            (delete-region (nth 0 record) (nth 1 record)))
          (let* ((mindmapper--edit-occurrences dest-occ)
                 (dest-pos (mindmapper--org-goto-heading dest-labels))
                 (dest-level (mindmapper--org-heading-level-at dest-pos))
                 (insert-at (mindmapper--org-subtree-end-at
                             dest-pos dest-level)))
            (goto-char insert-at)
            (unless (bolp)
              (insert "\n"))
            (dolist (record (sort records
                                  (lambda (a b) (< (car a) (car b)))))
              (let* ((old-level (nth 2 record))
                     (delta (- (1+ dest-level) old-level))
                     (text (nth 3 record)))
                (setq text
                      (mapconcat
                       (lambda (line)
                         (if (string-match
                              "^\\(\\*+\\)\\([ \t].*\\)\\'" line)
                             (let* ((stars (length (match-string 1 line)))
                                    (new-stars (max 1 (+ stars delta))))
                               (concat (make-string new-stars ?*)
                                       (match-string 2 line)))
                           line))
                       (split-string text "\n")
                       "\n"))
                (unless (string-suffix-p "\n" text)
                  (setq text (concat text "\n")))
                (insert text))))))
       ((mindmapper--markdown-source-p)
        (let ((records nil))
          (dolist (pair node-pairs)
            (let* ((labels (car pair))
                   (mindmapper--edit-occurrences (cadr pair))
                   (pos (mindmapper--markdown-goto-heading labels))
                   (level (mindmapper--markdown-heading-level-at pos))
                   (end (mindmapper--markdown-subtree-end-at pos level)))
              (push (list (line-beginning-position) end level
                          (buffer-substring-no-properties
                           (line-beginning-position) end))
                    records)))
          (dolist (record (sort (copy-sequence records)
                                (lambda (a b) (> (car a) (car b)))))
            (delete-region (nth 0 record) (nth 1 record)))
          (let* ((mindmapper--edit-occurrences dest-occ)
                 (dest-pos (mindmapper--markdown-goto-heading dest-labels))
                 (dest-level (mindmapper--markdown-heading-level-at dest-pos))
                 (insert-at (mindmapper--markdown-subtree-end-at
                             dest-pos dest-level)))
            (goto-char insert-at)
            (unless (bolp)
              (insert "\n"))
            (dolist (record (sort records
                                  (lambda (a b) (< (car a) (car b)))))
              (let* ((old-level (nth 2 record))
                     (delta (- (1+ dest-level) old-level))
                     (text (mindmapper--markdown-shift-headings
                            (nth 3 record) delta)))
                (unless (string-suffix-p "\n" text)
                  (setq text (concat text "\n")))
                (insert text))))))
       (t (user-error "Unsupported map format")))
      (mindmapper--save-source-buffer source)
      (setq mindmapper--marked nil)))
    (dolist (old nodes)
      (let ((new (append dest-labels (list (car (last old))))))
        (mindmapper--remap-details old new)
        (mindmapper--remap-tags old new)
        (mindmapper--remap-links old new)
        (mindmapper--remap-bookmarks old new)
        (mindmapper--remap-todo old new)))
    (ignore-errors (mindmapper--path-for-labels dest-labels))))

(defun mindmapper--clean-label (label)
  "Return LABEL trimmed, with tabs and newlines folded into spaces."
  (string-trim (replace-regexp-in-string "[\t\n\r]+" " " (or label ""))))


(defun mindmapper--insert-child-node (label)
  "Insert LABEL as the last child of the node at point and save.
Return the new node's label path."
  (mindmapper-view--ensure-source-current)
  (let* ((parent-labels (mindmapper--path-labels
                         (mindmapper--path-at-point)))
         (source (mindmapper--live-source)))
    (unless source
      (user-error "Source buffer is gone"))
    (with-current-buffer source (save-excursion
      (when (buffer-modified-p)
        (user-error "Source buffer has unsaved changes; save it first"))
      (mindmapper--sync-source-buffer source)
      (cond
       ((mindmapper--org-source-p)
        (mindmapper--org-insert-child-at-buffer parent-labels label))
       ((mindmapper--markdown-source-p)
        (mindmapper--markdown-insert-child-at-buffer parent-labels label))
       (t (user-error "Unsupported map format")))
      (mindmapper--save-source-buffer source)))
    (append parent-labels (list label))))

(defun mindmapper--insert-sibling-node (label)
  "Insert LABEL as the next sibling of the node at point and save.
Return the new node's label path."
  (mindmapper-view--ensure-source-current)
  (unless (mindmapper--path-at-point)
    (user-error "Point is not on a node"))
  (let* ((labels (mindmapper--path-labels
                  (mindmapper--path-at-point)))
         (source (mindmapper--live-source)))
    (when (= (length labels) 1)
      (user-error "Cannot add a sibling to the root node"))
    (unless source
      (user-error "Source buffer is gone"))
    (with-current-buffer source (save-excursion
      (when (buffer-modified-p)
        (user-error "Source buffer has unsaved changes; save it first"))
      (mindmapper--sync-source-buffer source)
      (cond
       ((mindmapper--org-source-p)
        (mindmapper--org-insert-sibling-at-buffer labels label))
       ((mindmapper--markdown-source-p)
        (mindmapper--markdown-insert-sibling-at-buffer labels label))
       (t (user-error "Unsupported map format")))
      (mindmapper--save-source-buffer source)))
    (append (butlast labels) (list label))))

(defun mindmapper--count-tree (nodes)
  "Return the number of nodes in NODES."
  (cl-loop for (_label . children) in nodes
           sum (1+ (mindmapper--count-tree children))))

(defun mindmapper--org-insert-tree-headings (nodes level)
  "Insert NODES as Org headings at LEVEL in the current buffer."
  (dolist (node nodes)
    (let ((id (mindmapper--new-uuid)))
      (insert (mindmapper--org-format-heading (car node) level id))
      (mindmapper--org-insert-tree-headings (cdr node) (1+ level)))))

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
  "Store ENTRIES, an alist of label paths to text, in FILE."
  (when (and file entries)
    (dolist (entry entries)
      (mindmapper--set-detail file (car entry) (cdr entry)))))

(defun mindmapper--insert-node-tree
    (parent-labels nodes &optional file parent-detail raw _view)
  "Insert NODES as children of the node named PARENT-LABELS.
FILE is used when the current buffer has no view source.
PARENT-DETAIL, when non-nil, is stored as the parent's detail.  First
child explanation leaves in NODES become details for their parents and
are not inserted as nodes.  RAW means insert every node label as-is and
do not extract explanation or detail nodes.  The source file is saved.
Return the number of inserted nodes."
  (mindmapper-view--ensure-source-current)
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
      (with-current-buffer source (save-excursion
        (when (buffer-modified-p)
          (user-error "Source buffer has unsaved changes; save it first"))
        (mindmapper--sync-source-buffer source)
        (cond
         ((mindmapper--org-source-p)
          (let* ((pos (mindmapper--org-goto-heading parent-labels))
                 (level (mindmapper--org-heading-level-at pos))
                 (end (mindmapper--org-subtree-end-at pos level)))
            (goto-char end)
            (unless (bolp)
              (insert "\n"))
            (mindmapper--org-insert-tree-headings clean (1+ level))))
         ((mindmapper--markdown-source-p)
          (let* ((pos (mindmapper--markdown-goto-heading parent-labels))
                 (level (mindmapper--markdown-heading-level-at pos))
                 (end (mindmapper--markdown-subtree-end-at pos level)))
            (goto-char end)
            (unless (bolp)
              (insert "\n"))
            (mindmapper--markdown-insert-tree-headings clean (1+ level))))
         (t (user-error "Unsupported map format")))
        (mindmapper--save-source-buffer source))))
    (mindmapper--store-details
     (or (and source (buffer-file-name source)) file)
     entries)
    (mindmapper--jump-cache-note-change)
    (mindmapper--count-tree clean)))

(defun mindmapper--rename-node (label)
  "Rename the node at point to LABEL and save the source file.
Return the node's new label path."
  (mindmapper-view--ensure-source-current)
  (let* ((labels (mindmapper--path-labels (mindmapper--path-at-point)))
         (source (mindmapper--live-source)))
    (unless source
      (user-error "Source buffer is gone"))
    (with-current-buffer source (save-excursion
      (when (buffer-modified-p)
        (user-error "Source buffer has unsaved changes; save it first"))
      (mindmapper--sync-source-buffer source)
      (cond
       ((mindmapper--org-source-p)
        (save-excursion
          (let* ((pos (mindmapper--org-goto-heading labels))
                 (level (mindmapper--org-heading-level-at pos))
                 (line-end (line-end-position))
                 (line (buffer-substring-no-properties pos line-end))
                 (parsed (mindmapper--org-split-heading line))
                 (tags (nth 2 parsed))
                 (todo (nth 3 parsed))
                 (suffix (if tags
                             (concat " :"
                                     (mapconcat #'identity tags ":")
                                     ":")
                           "")))
            (goto-char pos)
            (delete-region pos line-end)
            (insert (concat (make-string level ?*) " "
                            (if todo (concat todo " ") "")
                            label suffix)))))
       ((mindmapper--markdown-source-p)
        (save-excursion
          (let* ((pos (mindmapper--markdown-goto-heading labels))
                 (level (mindmapper--markdown-heading-level-at pos))
                 (line-end (line-end-position)))
            (goto-char pos)
            (delete-region pos line-end)
            (insert (concat (make-string level ?#) " " label)))))
       (t (user-error "Unsupported map format")))
      (mindmapper--save-source-buffer source)))
    (let ((new (append (butlast labels) (list label))))
      (mindmapper--remap-details labels new)
      (mindmapper--remap-tags labels new)
      (mindmapper--remap-links labels new)
      (mindmapper--remap-bookmarks labels new)
      (mindmapper--remap-todo labels new)
      new)))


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


(defun mindmapper--breadcrumb-reverse (path)
  "Return PATH as labels from the node up to the root, joined by \" ‹ \".
This is the order used by jump completions: the target node comes first,
then its ancestors."
  (if (null path)
      "—"
    (condition-case nil
        (mapconcat #'identity (reverse (mindmapper--path-labels path)) " ‹ ")
      (error "—"))))

(defun mindmapper--node-alist (&optional reverse)
  "Return an alist of (FULL-PATH . PATH-VECTOR) for every node.
FULL-PATH joins the labels from the root with \"›\".  With REVERSE,
it joins them from the node up to the root with \" ‹ \" instead."
  (let ((entries nil))
    (cl-labels ((walk (node path)
                  (push (cons (if reverse
                                  (mindmapper--breadcrumb-reverse path)
                                (mindmapper--breadcrumb path))
                              (vconcat path))
                        entries)
                  (let ((index 0))
                    (dolist (child (mindmapper-node-children node))
                      (walk child (mindmapper--child-path path index))
                      (setq index (1+ index))))))
      (walk mindmapper--tree mindmapper--root-path))
    (nreverse entries)))


(defun mindmapper--jump-tag-filter (input)
  "Return the comma-separated tag names in INPUT when it starts with `t:'.
A bare `t:' returns nil, which means every tagged node."
  (when (string-prefix-p "t:" input)
    (delq nil
          (mapcar (lambda (tag) (string-trim tag))
                  (split-string (substring input 2) "," t)))))

(defun mindmapper--jump-candidate-tags (entry)
  "Return the tag list for completion ENTRY, or nil."
  (and mindmapper--tags mindmapper--tree
       (gethash (mindmapper--path-labels (append (cdr entry) nil))
                mindmapper--tags)))

(defun mindmapper--jump-tag-map (candidates)
  "Return a hash table mapping completion CANDIDATE to its tag list."
  (let ((table (make-hash-table :test 'equal)))
    (dolist (entry candidates)
      (puthash (car entry) (mindmapper--jump-candidate-tags entry) table))
    table))

(defun mindmapper--jump-candidate-matches-p (entry tags tag-map)
  "Return non-nil when ENTRY carries every tag in TAGS.
TAG-MAP maps candidate breadcrumbs to tag lists.  With no TAGS, any
tagged node matches."
  (let ((node-tags (gethash (car entry) tag-map)))
    (and node-tags
         (cl-every (lambda (tag) (member tag node-tags)) tags))))

(defun mindmapper--jump-annotation (tag-map)
  "Return an annotation function over TAG-MAP."
  (lambda (candidate)
    (cond
     ((and (minibufferp) (equal candidate (minibuffer-contents)))
      "  Done")
     ((when-let* ((tags (gethash candidate tag-map)))
        (concat "  " (mapconcat (lambda (tag) (concat "#" tag)) tags " ")))))))

(defun mindmapper--jump-tag-candidates (string all-tags)
  "Return tag completion candidates for the filter in STRING.
ALL-TAGS is the captured tag list.  Each candidate is the full filter
with the chosen tag and a trailing comma appended, so the next
completion round can offer another tag."
  (let* ((body (substring string 2))
         (pieces (mapcar #'string-trim (split-string body "," nil)))
         (current (or (car (last pieces)) ""))
         (selected (delq nil
                         (cl-remove-if #'string-empty-p (butlast pieces))))
         (prefix (concat "t:"
                         (mapconcat #'identity selected ",")
                         (if selected "," ""))))
    (append
     (mapcar (lambda (tag) (concat prefix tag ","))
             (cl-remove-if
              (lambda (tag)
                (or (member tag selected)
                    (and (not (string-empty-p current))
                         (not (string-prefix-p current tag)))))
              all-tags))
     ;; A visible way to leave the tag table; its value is the current
     ;; filter, so the caller recognizes it as "done".
     (list (propertize string 'display "Done")))))

(defun mindmapper--jump-collection (candidates tag-map all-tags node-phase)
  "Return a completion collection over CANDIDATES.
TAG-MAP maps candidate breadcrumbs to tag lists and ALL-TAGS is the
captured tag list.  While NODE-PHASE is nil, an input starting with
`t:' offers tag names; once NODE-PHASE is non-nil, `t:tag1,tag2'
filters nodes carrying all listed tags, in any order."
  (lambda (string pred action)
    (cond
     ((eq action 'metadata)
      '(metadata (category . mindmapper-node)))
     ((and (not node-phase) (string-prefix-p "t:" string))
      (let ((names (mindmapper--jump-tag-candidates string all-tags)))
        (cond
         ((null action) string)
         ((eq action t) names)
         ((eq action 'lambda) (and (member string names) t))
         (t names))))
     ((string-prefix-p "t:" string)
      (let* ((tags (mindmapper--jump-tag-filter string))
             (matching (cl-remove-if-not
                        (lambda (entry)
                          (mindmapper--jump-candidate-matches-p
                           entry tags tag-map))
                        candidates))
             (names (mapcar #'car matching)))
        (cond
         ;; Return the typed input unchanged for try-completion; the
         ;; node list is not prefixed with `t:', so a common prefix would
         ;; otherwise erase the filter as the user types.
         ((null action) string)
         ((eq action t) names)
         ((eq action 'lambda) (and (member string names) t))
         (t names))))
     (t
      (complete-with-action action (mapcar #'car candidates) string pred)))))

(defun mindmapper--expand-ancestors (path)
  "Unfold every ancestor of PATH."
  (let ((current mindmapper--root-path))
    (remhash current mindmapper--collapsed)
    (dolist (index (cdr path))
      (setq current (append current (list index)))
      (remhash current mindmapper--collapsed))))

(defun mindmapper--nav-record (path)
  "Record PATH as a navigation-history jump."
  (unless mindmapper--nav-suppress
    (let ((labels (ignore-errors (mindmapper--path-labels path))))
      (when labels
        (let* ((index mindmapper--nav-index)
               (current (and (>= index 0)
                             (nth index mindmapper--nav-history))))
          (unless (equal labels current)
            (when (and (>= index 0)
                       (< index (1- (length mindmapper--nav-history))))
              (setq mindmapper--nav-history
                    (cl-subseq mindmapper--nav-history 0 (1+ index))))
            (setq mindmapper--nav-history
                  (append mindmapper--nav-history (list labels)))
            (when (> (length mindmapper--nav-history) 50)
              (setq mindmapper--nav-history
                    (cl-subseq mindmapper--nav-history
                               (- (length mindmapper--nav-history) 50))))
            (setq mindmapper--nav-index
                  (1- (length mindmapper--nav-history)))))))))

(defun mindmapper--nav-note-current ()
  "Record the node at point as the start of a jump."
  (when-let* ((path (mindmapper--path-at-point)))
    (mindmapper--nav-record path)))


(defcustom mindmapper-jump-cache-chunk-size 4000
  "Nodes processed per idle tick while building the jump index."
  :type 'natnum
  :group 'mindmapper)

(defvar-local mindmapper--jump-cache nil
  "Cached jump candidates: (BREADCRUMB . PATH-VECTOR) entries.")
(defvar-local mindmapper--jump-cache-tag-map nil
  "Cached hash mapping jump breadcrumbs to their tag lists.")
(defvar-local mindmapper--jump-cache-all-tags nil
  "Cached sorted list of every tag in the map.")
(defvar-local mindmapper--jump-cache-timer nil
  "Idle timer driving the incremental jump-index build.")
(defvar-local mindmapper--jump-build-stack nil)
(defvar-local mindmapper--jump-build-entries nil)
(defvar-local mindmapper--jump-build-tag-map nil)
(defvar-local mindmapper--jump-build-all-tags nil)
(defvar-local mindmapper--jump-build-tree nil)

(defun mindmapper--jump-cache-cancel ()
  "Stop an in-progress jump-index build."
  (when (timerp mindmapper--jump-cache-timer)
    (cancel-timer mindmapper--jump-cache-timer))
  (setq mindmapper--jump-cache-timer nil
        mindmapper--jump-build-stack nil
        mindmapper--jump-build-entries nil
        mindmapper--jump-build-tag-map nil
        mindmapper--jump-build-all-tags nil
        mindmapper--jump-build-tree nil))

(defun mindmapper--jump-cache-step (&optional budget)
  "Process up to BUDGET nodes of the pending jump-index build."
  (let ((budget (or budget mindmapper-jump-cache-chunk-size)))
    (when (and mindmapper--jump-build-stack
               (not (eq mindmapper--jump-build-tree mindmapper--tree)))
      (mindmapper--jump-cache-schedule))
    (while (and mindmapper--jump-build-stack (> budget 0))
      (let* ((item (pop mindmapper--jump-build-stack))
             (node (car item))
             (path (cdr item))
             (labels (mindmapper--path-labels path))
             (crumb (mapconcat #'identity (reverse labels) " ‹ ")))
        (push (cons crumb (vconcat path)) mindmapper--jump-build-entries)
        (when mindmapper--tags
          (let ((tags (gethash labels mindmapper--tags)))
            (when tags
              (puthash crumb tags mindmapper--jump-build-tag-map)
              (dolist (tag tags)
                (puthash tag t mindmapper--jump-build-all-tags)))))
        (let ((pairs nil)
              (index 0))
          (dolist (child (mindmapper-node-children node))
            (push (cons child (append path (list index))) pairs)
            (setq index (1+ index)))
          (dolist (pair pairs)
            (push pair mindmapper--jump-build-stack))))
      (setq budget (1- budget)))
    (when (and mindmapper--jump-build-tree
               (null mindmapper--jump-build-stack))
      (let (tags)
        (maphash (lambda (tag _) (push tag tags))
                 mindmapper--jump-build-all-tags)
        (setq mindmapper--jump-cache
              (nreverse mindmapper--jump-build-entries)
              mindmapper--jump-cache-tag-map mindmapper--jump-build-tag-map
              mindmapper--jump-cache-all-tags (sort tags #'string<)))
      (mindmapper--jump-cache-cancel))))

(defun mindmapper--jump-cache-schedule ()
  "Start building the jump index in small idle-timer slices."
  (mindmapper--jump-cache-cancel)
  (when mindmapper--tree
    (setq mindmapper--jump-build-tree mindmapper--tree
          mindmapper--jump-build-stack
          (list (cons mindmapper--tree mindmapper--root-path))
          mindmapper--jump-build-entries nil
          mindmapper--jump-build-tag-map (make-hash-table :test 'equal)
          mindmapper--jump-build-all-tags (make-hash-table :test 'equal))
    (let ((buffer (current-buffer)))
      (setq mindmapper--jump-cache-timer
            (run-with-idle-timer
             0.05 t
             (lambda ()
               (when (buffer-live-p buffer)
                 (with-current-buffer buffer
                   (mindmapper--jump-cache-step)))))))))

(defun mindmapper--jump-cache-invalidate ()
  "Discard the jump cache and rebuild it in the background."
  (mindmapper--jump-cache-cancel)
  (setq mindmapper--jump-cache nil
        mindmapper--jump-cache-tag-map nil
        mindmapper--jump-cache-all-tags nil)
  (mindmapper--jump-cache-schedule))

(defun mindmapper--jump-cache-note-change ()
  "Invalidate the jump cache when this buffer has a map tree."
  (when mindmapper--tree
    (mindmapper--jump-cache-invalidate)))

(defun mindmapper--jump-cache-build-sync ()
  "Build the jump cache synchronously and return it."
  (mindmapper--jump-cache-schedule)
  (mindmapper--jump-cache-step most-positive-fixnum)
  mindmapper--jump-cache)

(defun mindmapper--jump-index ()
  "Return the jump candidates, building them synchronously if needed."
  (or mindmapper--jump-cache
      (mindmapper--jump-cache-build-sync)
      (mindmapper--node-alist t)))

(defun mindmapper--read-node-jump (&optional candidates allow-empty prompt)
  "Prompt for a node with tag-aware completion and return its entry.
CANDIDATES defaults to the cached whole-map node alist.  A `t:' input
opens the tag table; `t:tag1,tag2' keeps nodes carrying all tags.  With
ALLOW-EMPTY, RET on an empty input returns nil instead of erroring; this
lets callers build multi-node selections.  The returned value is one
(BREADCRUMB . PATH) entry from CANDIDATES.  PROMPT overrides the
default completion prompt."
  (let* ((cached (null candidates))
         (candidates (or candidates (mindmapper--jump-index)))
         (tag-map (or (and cached mindmapper--jump-cache-tag-map)
                      (mindmapper--jump-tag-map candidates)))
         (all-tags (or (and cached mindmapper--jump-cache-all-tags)
                       (let (tags)
                         (maphash
                          (lambda (_crumb node-tags)
                            (dolist (tag node-tags)
                              (cl-pushnew tag tags :test #'equal)))
                          tag-map)
                         (sort tags #'string<))))
         (input "")
         (force-nodes nil)
         (entry nil))
    (while (not entry)
      (let* ((completion-extra-properties
              (list :annotation-function (mindmapper--jump-annotation tag-map)))
             (choice (completing-read
                      (or prompt
                          (if allow-empty
                              "Jump to node (t: tags; RET finishes): "
                            "Jump to node (t: tags): "))
                      (mindmapper--jump-collection
                       candidates tag-map all-tags force-nodes)
                      nil nil input)))
        (cond
         ((and allow-empty (string-empty-p choice))
          (setq entry 'done))
         ((assoc choice candidates)
          (setq entry (assoc choice candidates)))
         ((and (not force-nodes) (string-prefix-p "t:" choice))
          (unless all-tags
            (user-error "No tags in this map; tag a node with `t' first"))
          (cond
           ;; Selecting a tag candidate keeps the tag table open.
           ((and (not (equal choice input))
                 (string-suffix-p "," choice))
            (setq input choice))
           ;; Enter on a comma-terminated filter finishes tag entry.
           ((and (equal choice input)
                 (string-suffix-p "," choice))
            (setq force-nodes t))
           ;; A typed filter without a trailing comma also finishes.
           (t
            (setq input choice)
            (setq force-nodes t))))
         ((string-prefix-p "t:" choice)
          (if (equal choice input)
              (user-error "No matching node")
            (setq input choice)))
         (t
          (user-error "Select a node")))))
    (unless (eq entry 'done) entry)))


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

(defun mindmapper--source-subtree-end ()
  "Return the position where the source subtree at point ends."
  (cond
   ((and (mindmapper--org-source-p)
         (looking-at-p "^\\*+[ \t]"))
    (mindmapper--org-subtree-end-at
     (line-beginning-position)
     (mindmapper--org-heading-level-at (line-beginning-position))))
   ((and (mindmapper--markdown-source-p)
         (mindmapper--markdown-split-heading
          (buffer-substring-no-properties
           (line-beginning-position) (line-end-position))))
    (mindmapper--markdown-subtree-end-at
     (line-beginning-position)
     (mindmapper--markdown-heading-level-at (line-beginning-position))))
   (t (user-error "Unsupported map format"))))

(defun mindmapper--source-goto-node (labels)
  "Move point to the source line for LABELS, from the root down."
  (cond
   ((mindmapper--org-source-p)
    (mindmapper--org-goto-heading labels))
   ((mindmapper--markdown-source-p)
    (mindmapper--markdown-goto-heading labels))
   (t (user-error "Unsupported map format"))))


(defun mindmapper--all-tags ()
  "Return all tags used in the current map, sorted."
  (let (tags)
    (when mindmapper--tags
      (maphash (lambda (_labels values)
                 (dolist (tag values)
                   (cl-pushnew tag tags :test #'equal)))
               mindmapper--tags))
    (sort tags #'string<)))


(defun mindmapper-tag-node (tag &optional remove-all)
  "Add TAG to the node at point.
With a prefix argument, TAG is a list of tags to remove.  With two
prefix arguments, remove every tag from the node."
  (interactive
   (let* ((path (mindmapper--path-at-point))
          (labels (and path (mindmapper--path-labels path)))
          (current (and path
                        (if (mindmapper-view--labels-ambiguous-p path)
                            (mindmapper-node-tags
                             (mindmapper--node-at path))
                          (and labels mindmapper--tags
                               (gethash labels mindmapper--tags))))))
     (unless path
       (user-error "Point is not on a node"))
     (cond
      ((equal current-prefix-arg '(16))
       (unless current
         (user-error "This node has no tags"))
       (list nil t))
      (current-prefix-arg
       (unless current
         (user-error "This node has no tags"))
       (list (completing-read-multiple
              "Remove tags (comma-separated): " current nil t)
             nil))
      (t
       (list (completing-read "Tag: " (mindmapper--all-tags)) nil)))))
  (let ((path (mindmapper--path-at-point)))
    (unless path
      (user-error "Point is not on a node"))
    (let* ((labels (mindmapper--path-labels path))
           (ambiguous (mindmapper-view--labels-ambiguous-p path))
           (current (if ambiguous
                        (mindmapper-node-tags (mindmapper--node-at path))
                      (and mindmapper--tags
                           (gethash labels mindmapper--tags)))))
      (cond
       (remove-all
        (unless current
          (user-error "This node has no tags"))
        (remhash labels mindmapper--tags)
        (setf (mindmapper-node-tags (mindmapper--node-at path)) nil)
        (when mindmapper--file
          (mindmapper--replace-tags mindmapper--file labels nil))
        (mindmapper--refresh-view path)
        (message "Removed all tags"))
       ((listp tag)
        (let ((wanted (delete-dups
                       (delq nil
                             (mapcar (lambda (value)
                                       (string-trim
                                        (replace-regexp-in-string
                                         "\\`#+" "" value)))
                                     tag))))
              (remaining nil))
          (unless wanted
            (user-error "No tags to remove"))
          (setq remaining
                (cl-remove-if (lambda (existing)
                                (member existing wanted))
                              current))
          (if (equal remaining current)
              (message "No matching tags")
            (if remaining
                (puthash labels remaining mindmapper--tags)
              (remhash labels mindmapper--tags))
            (setf (mindmapper-node-tags (mindmapper--node-at path))
                  remaining)
            (when mindmapper--file
              (mindmapper--replace-tags mindmapper--file labels remaining))
            (mindmapper--refresh-view path)
            (message "Removed %s"
                     (mapconcat (lambda (value) (concat "#" value))
                                wanted " ")))))
       (t
        (setq tag (string-trim (replace-regexp-in-string "\\`#+" "" tag)))
        (when (string-empty-p tag)
          (user-error "A tag needs a name"))
        (if (member tag current)
            (message "Already tagged #%s" tag)
          (unless mindmapper--tags
            (setq-local mindmapper--tags (make-hash-table :test 'equal)))
          (puthash labels (append current (list tag)) mindmapper--tags)
          (setf (mindmapper-node-tags (mindmapper--node-at path))
                (append current (list tag)))
          (mindmapper--add-tag mindmapper--file labels tag)
          (mindmapper--refresh-view path)
          (message "Tagged #%s" tag)))))))


(defun mindmapper--read-bookmarks (file)
  "Return a hash table of bookmarked label paths for FILE."
  (if (and file (mindmapper--structured-file-p file))
      (plist-get (mindmapper--org-tree-annotations file) :bookmarks)
    (make-hash-table :test 'equal)))

(defconst mindmapper--bookmark-path-property 'mindmapper-bookmark-path
  "Text property storing a bookmark's structural node path.")

(defun mindmapper--bookmark-labels-path (labels)
  "Return the structural node path stored on bookmark LABELS, if any."
  (catch 'found
    (dolist (label labels)
      (when (and (stringp label) (> (length label) 0))
        (let ((path (get-text-property
                     0 mindmapper--bookmark-path-property label)))
          (when path
            (throw 'found path)))))
    nil))

(defun mindmapper--bookmark-labels-with-path (labels path)
  "Return a copy of LABELS annotated with structural PATH."
  (let ((copy (mapcar #'copy-sequence labels)))
    (when path
      (dolist (label copy)
        (when (> (length label) 0)
          (put-text-property 0 (length label)
                             mindmapper--bookmark-path-property path
                             label))))
    copy))

(defun mindmapper--bookmark-path (labels &optional value)
  "Return the structural path for bookmark LABELS and VALUE.
VALUE may be a stored path list or `t'.  Fall back to resolving LABELS
by label when no valid structural path is stored."
  (let ((stored (if (consp value)
                    value
                  (mindmapper--bookmark-labels-path labels))))
    (if (and stored
             (ignore-errors (mindmapper--node-at stored) t)
             (equal (mindmapper--path-labels stored) labels))
        stored
      (ignore-errors (mindmapper--path-for-labels labels)))))

(defun mindmapper--add-bookmark (file labels)
  "Add LABELS to FILE's bookmarks."
  (when file
    (cond
     ((mindmapper--org-file-p file)
      (mindmapper--org-write-bookmark file labels t))
     ((mindmapper--markdown-file-p file)
      (mindmapper--markdown-write-bookmark file labels t)))))

(defun mindmapper--remove-bookmark (file labels)
  "Remove LABELS from FILE's bookmarks."
  (when file
    (cond
     ((mindmapper--org-file-p file)
      (mindmapper--org-write-bookmark file labels nil))
     ((mindmapper--markdown-file-p file)
      (mindmapper--markdown-write-bookmark file labels nil)))))

(defun mindmapper--remap-bookmarks (old new)
  "Move bookmark entries under label prefix OLD to NEW."
  (when mindmapper--bookmarks
    (let ((entries nil))
      (maphash (lambda (labels _value)
                 (when (mindmapper--path-prefix-p old labels)
                   (push labels entries)))
               mindmapper--bookmarks)
      (dolist (labels entries)
        (let* ((path (mindmapper--bookmark-labels-path labels))
               (moved (mindmapper--bookmark-labels-with-path
                       (append new (nthcdr (length old) labels))
                       path)))
          (remhash labels mindmapper--bookmarks)
          (puthash moved (or path t) mindmapper--bookmarks))))))

(defun mindmapper--remove-bookmarks (prefix)
  "Remove bookmark entries under label prefix PREFIX."
  (when mindmapper--bookmarks
    (let ((keys nil))
      (maphash (lambda (labels _value)
                 (when (mindmapper--path-prefix-p prefix labels)
                   (push labels keys)))
               mindmapper--bookmarks)
      (dolist (labels keys)
        (remhash labels mindmapper--bookmarks)))))

(defun mindmapper--org-set-todo-at (line-start level state)
  "Set heading LINE-START at LEVEL to TODO STATE, or clear when nil."
  (let* ((line-end (save-excursion
                     (goto-char line-start)
                     (line-end-position)))
         (line (buffer-substring-no-properties line-start line-end))
         (parsed (mindmapper--org-split-heading line))
         (title (nth 1 parsed))
         (tags (nth 2 parsed))
         (tag-suffix
          (if tags
              (concat " :"
                      (mapconcat #'mindmapper--org-tag-name tags ":")
                      ":")
            "")))
    (goto-char line-start)
    (delete-region line-start line-end)
    (insert (concat (make-string level ?*) " "
                    (if state (concat state " ") "")
                    title tag-suffix))))

(defun mindmapper--set-todo (file labels state)
  "Persist TODO STATE for LABELS in FILE; nil removes the state."
  (mindmapper--jump-cache-note-change)
  (when file
    (cond
     ((mindmapper--org-file-p file)
      (mindmapper--org-edit-source
       file
       (lambda ()
         (save-excursion
           (let* ((pos (mindmapper--org-goto-heading labels))
                  (level (mindmapper--org-heading-level-at pos)))
             (mindmapper--org-set-todo-at pos level state))))))
     ((mindmapper--markdown-file-p file)
      (mindmapper--markdown-edit-source
       file
       (lambda ()
         (save-excursion
           (let ((pos (mindmapper--markdown-goto-heading labels)))
             (mindmapper--markdown-set-property-at pos "TODO" state)))))))))

(defun mindmapper--remap-todo (old new)
  "Move TODO entries under label prefix OLD to NEW."
  (when mindmapper--todo
    (let ((entries nil))
      (maphash (lambda (labels state)
                 (when (mindmapper--path-prefix-p old labels)
                   (push (cons labels state) entries)))
               mindmapper--todo)
      (dolist (entry entries)
        (let ((moved (append new (nthcdr (length old) (car entry)))))
          (remhash (car entry) mindmapper--todo)
          (puthash moved (cdr entry) mindmapper--todo))))))

(defun mindmapper--remove-todo (prefix)
  "Remove TODO entries under label prefix PREFIX."
  (when mindmapper--todo
    (let ((keys nil))
      (maphash (lambda (labels _state)
                 (when (mindmapper--path-prefix-p prefix labels)
                   (push labels keys)))
               mindmapper--todo)
      (dolist (labels keys)
        (remhash labels mindmapper--todo)))))

(defun mindmapper--bookmarked-candidates (&optional scope reverse)
  "Return completion candidates for bookmarked nodes.
When SCOPE is non-nil, include only bookmarks inside its subtree.
With REVERSE, order each candidate from the node up to the root."
  (let (entries)
    (when mindmapper--bookmarks
      (maphash (lambda (labels value)
                 (let ((path (mindmapper--bookmark-path labels value)))
                   (when (and path
                              (or (null scope)
                                  (mindmapper--path-prefix-p scope path)))
                     (push (cons (if reverse
                                     (mindmapper--breadcrumb-reverse path)
                                   (mindmapper--breadcrumb path))
                                 (vconcat path))
                           entries))))
               mindmapper--bookmarks))
    (sort entries (lambda (a b) (string< (car a) (car b))))))


(defun mindmapper--live-source ()
  "Return the source buffer for the current map, or nil."
  (cond
   ((buffer-live-p mindmapper--source) mindmapper--source)
   ((and mindmapper--file (file-readable-p mindmapper--file))
    (find-file-noselect mindmapper--file))
   (t nil)))

(defun mindmapper--read-links (file)
  "Return a symmetric hash of label paths to linked label paths for FILE."
  (if (and file (mindmapper--structured-file-p file))
      (plist-get (mindmapper--org-tree-annotations file) :links)
    (make-hash-table :test 'equal)))

(defun mindmapper--add-link (file a b &optional a-occ b-occ)
  "Link label paths A and B and return the updated link table.
A-OCC and B-OCC disambiguate duplicate labels."
  (cond
   ((and file (mindmapper--org-file-p file))
    (mindmapper--org-add-link-file file a b a-occ b-occ)
    (mindmapper--read-links file))
   ((and file (mindmapper--markdown-file-p file))
    (mindmapper--markdown-add-link-file file a b a-occ b-occ)
    (mindmapper--read-links file))
   (t (make-hash-table :test 'equal))))

(defun mindmapper--remove-links (labels)
  "Remove every link involving LABELS from the current map."
  (when mindmapper--file
    (let* ((node (ignore-errors
                   (mindmapper--node-at
                    (mindmapper--path-for-labels labels))))
           (id (and node (mindmapper-node-id node)))
           (table (make-hash-table :test 'equal))
           (source (or mindmapper--links
                       (mindmapper--read-links mindmapper--file))))
      (when id
        (if (mindmapper--org-file-p mindmapper--file)
            (mindmapper--org-edit-source
             mindmapper--file
             (lambda ()
               (mindmapper--org-remove-id-from-links id)))
          (mindmapper--markdown-edit-source
           mindmapper--file
           (lambda ()
             (mindmapper--markdown-remove-id-from-links id)))))
      (maphash (lambda (a linked)
                 (unless (equal a labels)
                   (puthash
                    a
                    (cl-remove-if (lambda (b) (equal b labels)) linked)
                    table)))
               source)
      (remhash labels table)
      (setq mindmapper--links table))))

(defun mindmapper--remap-links (old new)
  "Move link entries under label prefix OLD to NEW."
  (when mindmapper--links
    (let ((table (make-hash-table :test 'equal)))
      (maphash
       (lambda (a linked)
         (let ((new-a (if (mindmapper--path-prefix-p old a)
                          (append new (nthcdr (length old) a))
                        a))
               (new-linked
                (mapcar (lambda (b)
                          (if (mindmapper--path-prefix-p old b)
                              (append new (nthcdr (length old) b))
                            b))
                        linked)))
           (puthash new-a new-linked table)))
       mindmapper--links)
      (setq mindmapper--links table))))

(defun mindmapper--node-links (labels)
  "Return LABELS' linked label paths, if any."
  (and mindmapper--links (gethash labels mindmapper--links)))

(defun mindmapper--read-details (file)
  "Return a hash table of label path to detail text for FILE."
  (if (and file (mindmapper--structured-file-p file))
      (plist-get (mindmapper--org-tree-annotations file) :details)
    (make-hash-table :test 'equal)))

(defun mindmapper--set-detail (file labels text)
  "Store TEXT as the detail for node LABELS in FILE."
  (when file
    (cond
     ((mindmapper--org-file-p file)
      (mindmapper--org-edit-source
       file
       (lambda ()
         (save-excursion
           (pcase-let ((`(,pos . ,level)
                        (mindmapper--org-find-heading-for-edit labels)))
             (mindmapper--org-set-detail-at pos level text))))))
     ((mindmapper--markdown-file-p file)
      (mindmapper--markdown-edit-source
       file
       (lambda ()
         (save-excursion
           (let ((pos (mindmapper--markdown-goto-heading labels)))
             (mindmapper--markdown-set-detail-at pos text)))))))))

(defun mindmapper--remove-detail (file labels)
  "Remove the detail entry for LABELS from FILE."
  (when file
    (mindmapper--set-detail file labels nil)))

(defun mindmapper--read-tags (file)
  "Return a hash table of label path to tag list for FILE."
  (if (and file (mindmapper--structured-file-p file))
      (plist-get (mindmapper--org-tree-annotations file) :tags)
    (make-hash-table :test 'equal)))

(defun mindmapper--union-tags (a b)
  "Return the union of tag lists A and B."
  (let ((result (copy-sequence a)))
    (dolist (tag b result)
      (cl-pushnew tag result :test #'equal))))

(defun mindmapper--add-tag (file labels tag)
  "Add TAG to LABELS in FILE."
  (mindmapper--jump-cache-note-change)
  (when file
    (cond
     ((mindmapper--org-file-p file)
      (let* ((table (mindmapper--read-tags file))
             (tags (gethash labels table)))
        (unless (member tag tags)
          (mindmapper--org-write-tags file labels
                                      (append tags (list tag))))))
     ((mindmapper--markdown-file-p file)
      (let* ((table (mindmapper--read-tags file))
             (tags (gethash labels table)))
        (unless (member tag tags)
          (mindmapper--markdown-write-tags file labels
                                           (append tags (list tag)))))))))

(defun mindmapper--replace-tags (file labels tags)
  "Set LABELS to TAGS in FILE.
A nil TAGS removes the entry."
  (mindmapper--jump-cache-note-change)
  (cond
   ((and file (mindmapper--org-file-p file))
    (mindmapper--org-write-tags file labels tags))
   ((and file (mindmapper--markdown-file-p file))
    (mindmapper--markdown-write-tags file labels tags))))

(defun mindmapper--remap-tags (old new)
  "Move tag entries under label prefix OLD to NEW."
  (when mindmapper--tags
    (let ((entries nil))
      (maphash (lambda (labels tags)
                 (when (mindmapper--path-prefix-p old labels)
                   (push (cons labels tags) entries)))
               mindmapper--tags)
      (dolist (entry entries)
        (let* ((labels (car entry))
               (tags (cdr entry))
               (moved (append new (nthcdr (length old) labels))))
          (remhash labels mindmapper--tags)
          (puthash moved
                   (mindmapper--union-tags
                    (gethash moved mindmapper--tags) tags)
                   mindmapper--tags))))))

(defun mindmapper--remove-tags (prefix)
  "Remove tag entries under label prefix PREFIX."
  (when mindmapper--tags
    (let ((keys nil))
      (maphash (lambda (labels _tags)
                 (when (mindmapper--path-prefix-p prefix labels)
                   (push labels keys)))
               mindmapper--tags)
      (dolist (labels keys)
        (remhash labels mindmapper--tags)))))

(defun mindmapper--remap-details (old new)
  "Move detail entries under label prefix OLD to NEW."
  (when mindmapper--details
    (let ((entries nil))
      (maphash (lambda (labels text)
                 (when (mindmapper--path-prefix-p old labels)
                   (push (cons labels text) entries)))
               mindmapper--details)
      (dolist (entry entries)
        (let* ((labels (car entry))
               (text (cdr entry))
               (moved (append new (nthcdr (length old) labels))))
          (remhash labels mindmapper--details)
          (puthash moved text mindmapper--details))))))

(defun mindmapper--remove-details (prefix)
  "Remove detail entries under label prefix PREFIX."
  (when mindmapper--details
    (let ((keys nil))
      (maphash (lambda (labels _text)
                 (when (mindmapper--path-prefix-p prefix labels)
                   (push labels keys)))
               mindmapper--details)
      (dolist (labels keys)
        (remhash labels mindmapper--details)))))

(defvar mindmapper-detail-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map special-mode-map)
    map)
  "Keymap for `mindmapper-detail-mode'.")

(define-derived-mode mindmapper-detail-mode special-mode "Mindmap-Detail"
  "Major mode for the node detail viewer."
  (setq-local truncate-lines nil)
  (setq-local word-wrap t))

(keymap-set mindmapper-detail-mode-map "q" #'quit-window)

(defun mindmapper--show-detail-buffer (text title context)
  "Show detail TEXT under TITLE in a read-only buffer."
  (let ((buffer (get-buffer-create
                 (format "*Mindmap Detail: %s*" title))))
    (with-current-buffer buffer
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (mindmapper-view--strip-emoji text))
        (unless (bolp)
          (insert "\n")))
      (mindmapper-detail-mode)
      (setq-local mindmapper-detail--context context)
      (setq header-line-format
            (format " %s" (mindmapper-view--strip-emoji title)))
      (goto-char (point-min)))
    (display-buffer buffer)))

(defun mindmapper-show-detail ()
  "Show the code block or detail data stored for the node at point.
A code block takes precedence."
  (interactive)
  (let* ((path (mindmapper--path-at-point))
         (labels (and path (mindmapper--path-labels path)))
         (text (and labels mindmapper--details
                    (gethash labels mindmapper--details))))
    (unless path
      (user-error "Point is not on a node"))
    (if (mindmapper--code-block-at path)
        (mindmapper--show-code-block path (selected-window) (copy-marker (point)) nil)
      (when (or (null text) (string-empty-p text))
        (user-error "No detail for this node"))
      (let* ((view (current-buffer))
             (file mindmapper--file)
             (title (mindmapper--breadcrumb path))
             (context (list :file file :labels labels :text text :view view)))
        (mindmapper--show-detail-buffer text title context)))))

(defun mindmapper-edit-detail ()
  "Edit the stored detail for the node at point.
Details are commentary or metadata kept in the heading body; the
node label is never changed.  An empty input
removes the detail."
  (interactive)
  (mindmapper-view--ensure-source-current)
  (let* ((path (mindmapper--path-at-point))
         (labels (and path (mindmapper--path-labels path))))
    (unless path
      (user-error "Point is not on a node"))
    (unless (hash-table-p mindmapper--details)
      (setq-local mindmapper--details (make-hash-table :test 'equal)))
    (let* ((current (gethash labels mindmapper--details))
           (text (read-string "Detail (empty removes): " current)))
      (let ((mindmapper--edit-occurrences
             (mindmapper--path-occurrences path)))
        (if (string-empty-p (string-trim (or text "")))
            (progn
              (when mindmapper--file
                (mindmapper--remove-detail mindmapper--file labels))
              (remhash labels mindmapper--details)
              (setf (mindmapper-node-detail (mindmapper--node-at path)) nil)
              (message "Detail removed"))
          (when mindmapper--file
            (mindmapper--set-detail mindmapper--file labels text))
          (puthash labels text mindmapper--details)
          (setf (mindmapper-node-detail (mindmapper--node-at path)) text)
          (message "Detail saved")))
      (mindmapper--refresh-view path)
      (when (and (derived-mode-p 'mindmapper-view-mode)
                 (fboundp 'mindmapper-view--refresh-other-views))
        (mindmapper-view--refresh-other-views)))))


(defun mindmapper--code-block-display-text (entry)
  "Return the fontified display text for code block ENTRY."
  (let ((language (plist-get entry :language))
        (text (mindmapper-view--strip-emoji (plist-get entry :text))))
    (mapconcat #'identity
               (mindmapper--fontify-code-block-1
                language (split-string text "\n"))
               "\n")))

(defun mindmapper--show-code-block (path _window _anchor &optional _hover)
  "Show the code block at PATH."
  (let ((entry (mindmapper--code-block-at path)))
    (unless entry
      (user-error "No code block for this node"))
    (let* ((language (plist-get entry :language))
           (title (mindmapper-view--strip-emoji
                   (format "%s — %s code"
                           (mindmapper--breadcrumb path) language)))
           (code (mindmapper--code-block-display-text entry)))
      (mindmapper--show-detail-buffer code title nil))))

(defun mindmapper--large-map-p (&optional file)
  "Return non-nil when FILE (or this view's map) exceeds the size threshold."
  (let ((file (cond
               ((bufferp file) (buffer-file-name file))
               (file (or file mindmapper--file))
               (t mindmapper--file))))
    (and mindmapper-large-map-size
         file
         (file-readable-p file)
         (let ((attrs (file-attributes file)))
           (and attrs
                (> (file-attribute-size attrs) mindmapper-large-map-size))))))


(defun mindmapper--sync-source-buffer (source)
  "Revert SOURCE only when its file changed on disk since visited."
  (when (and (buffer-file-name source)
             (not (verify-visited-file-modtime source)))
    (revert-buffer t t t)))


;;; The source buffer

;;;###autoload
(define-derived-mode mindmapper-org-mode org-mode "Mindmap-Org"
  "Major mode for mind maps stored as Org files.
The heading hierarchy is the map; heading body text is node detail,
native Org tags are node tags, and the `:LINKS:' property points at
other headings by `:ID:'."
  (setq-local imenu-max-items 1000000)
  (setq-local imenu-max-item-length nil))

(keymap-set mindmapper-org-mode-map "C-c C-h" #'mindmapper-view)

;;;###autoload
(define-derived-mode mindmapper-markdown-mode text-mode "Mindmap-Markdown"
  "Major mode for mind maps stored as Markdown files.
Heading hierarchy is the map; heading body text is node detail, and
metadata lives in hidden HTML comments."
  (setq-local comment-start "<!-- ")
  (setq-local comment-end " -->"))

(keymap-set mindmapper-markdown-mode-map "C-c C-h" #'mindmapper-view)

(defun mindmapper--org-labels-key (labels)
  "Return a stable hash key for LABELS."
  (mapconcat #'identity labels "\0"))

(defun mindmapper-migrate-to-org (source &optional target)
  "Copy mind map SOURCE to an Org map file at TARGET.
TARGET defaults to SOURCE with a `.org' extension.  The resulting map
gets fresh UUIDs, body details, native Org tags, `:LINKS:' properties
for connections, `:BOOKMARK:' properties and TODO states.  Return TARGET."
  (interactive
   (let ((source (read-file-name "Mind map to migrate: " nil nil t)))
     (list source
           (read-file-name
            "Org output: " nil
            (concat (file-name-sans-extension source) ".org") nil))))
  (setq source (expand-file-name source))
  (unless (file-readable-p source)
    (user-error "Cannot read %s" source))
  (let* ((target (expand-file-name
                  (or target
                      (concat (file-name-sans-extension source) ".org"))))
         (_same (when (equal source target)
                  (user-error "Source and target must be different files")))
         (text (with-temp-buffer
                 (insert-file-contents source)
                 (buffer-string)))
         (tree (mindmapper-parse-string text))
         (annotations (mindmapper--read-view-annotations source))
         (details (plist-get annotations :details))
         (tags (plist-get annotations :tags))
         (links (plist-get annotations :links))
         (bookmarks (plist-get annotations :bookmarks))
         (todo (plist-get annotations :todo))
         (ids (make-hash-table :test 'equal)))
    (cl-labels
        ((assign-ids (node labels)
           (puthash (mindmapper--org-labels-key labels)
                    (mindmapper--new-uuid)
                    ids)
           (let ((index 0))
             (dolist (child (mindmapper-node-children node))
               (assign-ids child
                           (append labels (list (mindmapper-node-label child))))
               (setq index (1+ index))))))
      (assign-ids tree (list (mindmapper-node-label tree))))
    (cl-labels
        ((render (node labels level)
           (let* ((key (mindmapper--org-labels-key labels))
                  (id (gethash key ids))
                  (linked-ids
                   (delq nil
                         (mapcar
                          (lambda (other)
                            (unless (equal other labels)
                              (gethash (mindmapper--org-labels-key other)
                                       ids)))
                          (gethash labels links))))
                  (heading
                   (mindmapper--org-format-heading
                    (mindmapper-node-label node)
                    level
                    id
                    (gethash labels details)
                    (gethash labels tags)
                    (delete-dups linked-ids)
                    (gethash labels bookmarks)
                    (gethash labels todo))))
             (concat heading
                     (mapconcat
                      (lambda (child)
                        (render child
                                (append labels (list
                                                (mindmapper-node-label child)))
                                (1+ level)))
                      (mindmapper-node-children node)
                      "")))))
      (let ((coding-system-for-write 'utf-8))
        (with-temp-file target
          (insert "# -*- mode: mindmapper-org; -*-\n")
          (insert (render tree (list (mindmapper-node-label tree)) 1)))))
    (message "Migrated %s -> %s" source target)
    target))

(defun mindmapper-migrate-to-markdown (source &optional target)
  "Copy mind map SOURCE to a Markdown-format map file TARGET.
TARGET defaults to SOURCE with a `.md' extension.  Metadata is stored
in hidden HTML comments.  Return TARGET."
  (interactive
   (let ((source (read-file-name "Mind map to copy: " nil nil t)))
     (list source
           (read-file-name
            "Markdown output: " nil
            (concat (file-name-sans-extension source) ".md") nil))))
  (setq source (expand-file-name source))
  (unless (file-readable-p source)
    (user-error "Cannot read %s" source))
  (let* ((target (expand-file-name
                  (or target
                      (concat (file-name-sans-extension source) ".md")))))
    (when (equal source target)
      (user-error "Source and target must be different files"))
    (let ((tree (mindmapper-parse-file source))
          (ids (make-hash-table :test 'equal)))
      (cl-labels
          ((collect-ids (node)
             (when-let* ((id (mindmapper-node-id node)))
               (puthash id t ids))
             (dolist (child (mindmapper-node-children node))
               (collect-ids child)))
           (render (node level)
             (let* ((id (or (mindmapper-node-id node)
                            (mindmapper--new-uuid)))
                    (links (cl-remove-if-not
                            (lambda (link) (gethash link ids))
                            (mindmapper-node-links node))))
               (concat
                (mindmapper--markdown-format-heading
                 (mindmapper-node-label node)
                 level
                 id
                 (mindmapper-node-detail node)
                 (mindmapper-node-tags node)
                 links
                 (mindmapper-node-bookmark node)
                 (mindmapper-node-todo node))
                (mapconcat (lambda (child)
                             (render child (1+ level)))
                           (mindmapper-node-children node)
                           "")))))
        (collect-ids tree)
        (let ((coding-system-for-write 'utf-8))
          (with-temp-file target
            (insert "<!-- -*- mode: mindmapper-markdown; -*- -->\n")
            (insert (render tree 1))))))
    (message "Copied %s -> %s" source target)
    target))

(defun mindmapper--open-visited-map-in-view (buffer display)
  "Open BUFFER's horizontal view using DISPLAY when it is a mind map file."
  (when (and mindmapper-open-view-on-visit
             (buffer-live-p buffer)
             (with-current-buffer buffer
               (and (derived-mode-p 'mindmapper-org-mode
                                    'mindmapper-markdown-mode)
                    (not (derived-mode-p 'mindmapper-view-mode))
                    (buffer-file-name)
                    (string-match-p
                     "\\.\\(?:org\\|md\\|markdown\\)\\'"
                     (buffer-file-name)))))
    (let ((view (mindmapper-view buffer t)))
      (funcall display view)
      view)))

(defun mindmapper--find-file-open-view (original &rest args)
  "Run ORIGINAL with ARGS, then show a mind map's horizontal view."
  (let ((result (apply original args)))
    (or (and (bufferp result)
             (mindmapper--open-visited-map-in-view
              result #'switch-to-buffer))
        result)))

(defun mindmapper--find-file-other-window-open-view (original &rest args)
  "Run ORIGINAL with ARGS, then show a mind map's horizontal view elsewhere."
  (let ((result (apply original args)))
    (or (and (bufferp result)
             (mindmapper--open-visited-map-in-view
              result #'switch-to-buffer-other-window))
        result)))

(defun mindmapper--find-file-other-frame-open-view (original &rest args)
  "Run ORIGINAL with ARGS, then show a mind map's horizontal view in a frame."
  (let ((result (apply original args)))
    (or (and (bufferp result)
             (mindmapper--open-visited-map-in-view
              result #'switch-to-buffer-other-frame))
        result)))

(advice-add 'find-file :around #'mindmapper--find-file-open-view)
(advice-add 'find-file-other-window :around
            #'mindmapper--find-file-other-window-open-view)
(advice-add 'find-file-other-frame :around
            #'mindmapper--find-file-other-frame-open-view)


;;; Horizontal tree view and commands

(defvar desktop-save-buffer)
(defvar desktop-buffer-mode-handlers)
(declare-function desktop-file-name "desktop" (filename dirname))

(defgroup mindmapper-view nil
  "Horizontal view for mindmapper."
  :group 'mindmapper
  :prefix "mindmapper-view-")

(defcustom mindmapper-view-max-label-width 36
  "Maximum label width in the horizontal view."
  :type 'integer
  :group 'mindmapper-view)

(defconst mindmapper-view--key-separator-regexp
  (concat "\\(?:"
          ":[ \t]+"
          "\\|[ \t]+-[ \t]+"
          "\\)")
  "Internal regexp for strict `A: B' and `A - B' key separators.")

(defcustom mindmapper-view-gap 6
  "Horizontal gap between a node and its children."
  :type 'integer
  :group 'mindmapper-view)

(defcustom mindmapper-view-line-spacing 1
  "Blank rows left between leaf nodes."
  :type 'integer
  :group 'mindmapper-view)

(defcustom mindmapper-view-auto-expand-child t
  "Whether moving to a folded node expands its immediate children.
Only one level is opened; deeper folded descendants stay folded."
  :type 'boolean
  :group 'mindmapper-view)

(defcustom mindmapper-view-autosave-on-switch t
  "Whether switching from an Org source buffer to the horizontal view saves it.
When non-nil, a modified Org source buffer is saved automatically before
the view is opened or synced, so the rendered details, tags, links and
IDs match the file on disk."
  :type 'boolean
  :group 'mindmapper-view)

(defcustom mindmapper-view-detail-view t
  "Whether view nodes show stored details inline as NODE: DETAIL."
  :type 'boolean
  :group 'mindmapper-view)

(defcustom mindmapper-view-detail-current-only t
  "Whether only the active view node shows its inline detail.
When non-nil, moving to another node moves the detail with it.  Set
to nil to show stored details under every node."
  :type 'boolean
  :group 'mindmapper-view)

(defcustom mindmapper-view-detail-max-lines 20
  "Maximum number of inline detail lines rendered under a node.
The last line is replaced with an ellipsis when truncated.  Set to nil
for no limit; `o' always shows the full detail."
  :type '(choice (const :tag "No limit" nil) integer)
  :group 'mindmapper-view)

(defcustom mindmapper-view-folded-count t
  "Whether folded nodes show a child/descendant counter beside `[+]'."
  :type 'boolean
  :group 'mindmapper-view)

(defcustom mindmapper-view-folded-count-scope 'descendants
  "What `mindmapper-view-folded-count' counts.
`descendants' counts every hidden node below the folded node;
`children' counts only its immediate children."
  :type '(choice (const :tag "All descendants" descendants)
                 (const :tag "Immediate children" children))
  :group 'mindmapper-view)

(defcustom mindmapper-view-folded-count-format "[+%d]"
  "Format string for a folded node's counter.
It must contain one `%d' conversion.  The default renders `[+3]'."
  :type 'string
  :group 'mindmapper-view)

(defcustom mindmapper-view-breadcrumb-parent t
  "Whether an over-wide view replaces ancestors with a breadcrumb node.
When the rendered tree is wider than the window, the parent chain of the
active node is shown as one pseudo node whose ancestor labels are
stacked vertically and joined by the normal `│` connector glyphs, so
the current node and its children fit without horizontal scrolling.
The connector rail ends at the last ancestor and continues below it to
branch the parent's children in source order.  Set to nil to keep the
full tree and scroll instead."
  :type 'boolean
  :group 'mindmapper-view)

(defcustom mindmapper-view-center-view t
  "Whether the whole horizontal view is padded and centred in the window.
When non-nil, the rendered tree (or link graph) is drawn with blank
margins on the left, right, top and bottom so the complete display is
centred, independent of which node is active.  Default on."
  :type 'boolean
  :group 'mindmapper-view)

(defcustom mindmapper-view-center-selected t
  "Whether the active node is always kept centred.
When non-nil, moving to a node or redrawing the view scrolls the
window both horizontally and vertically so the active node sits in the
middle of the horizontal window.  This applies in the normal tree and in the
link graph alike.  Default on."
  :type 'boolean
  :group 'mindmapper-view)

(defface mindmapper-view-active
  '((t :inherit hl-line :extend nil))
  "Face for the active node in the horizontal view."
  :group 'mindmapper-view)

(defface mindmapper-view-node
  '((t :inherit default))
  "Face for ordinary nodes in the horizontal view."
  :group 'mindmapper-view)

(defface mindmapper-view-key
  '((t :inherit font-lock-keyword-face :weight bold))
  "Face for the text before the first key separator in an view node label."
  :group 'mindmapper-view)

(defface mindmapper-view-detail
  '((t :inherit shadow :slant italic))
  "Face for stored detail/commentary lines in the horizontal view."
  :group 'mindmapper-view)

(defface mindmapper-view-bookmark
  '((t :inherit mindmapper-bookmark))
  "Face for bookmarked nodes in the horizontal view."
  :group 'mindmapper-view)

(defface mindmapper-view-todo
  '((t :foreground "red" :weight bold))
  "Face for TODO markers in the horizontal view."
  :group 'mindmapper-view)

(defface mindmapper-view-done
  '((t :foreground "green"))
  "Face for DONE markers in the horizontal view."
  :group 'mindmapper-view)

(defface mindmapper-view-root
  '((t :inherit bold))
  "Face for the root node in the horizontal view."
  :group 'mindmapper-view)

(defface mindmapper-view-connector
  '((t :inherit shadow))
  "Face for tree connectors in the horizontal view."
  :group 'mindmapper-view)

(defface mindmapper-view-marker
  '((t :inherit shadow))
  "Face for folded markers and navigation hints."
  :group 'mindmapper-view)

(cl-defstruct (mindmapper-view-node
               (:constructor mindmapper-view-node-create))
  "A visible node in the view layout."
  path label lines children x y w h label-h label-start todo)

(defvar-local mindmapper-view--active '(root)
  "Path of the active node.")

(defvar-local mindmapper-view--narrow-path nil
  "Path of the subtree root shown in this view, or nil for the whole map.")

(defvar-local mindmapper-view--ranges nil
  "Hash table mapping paths to their first/last buffer range.")

(defvar-local mindmapper-view--line-ranges nil
  "Hash table mapping paths to one buffer range per rendered line.")

(defvar-local mindmapper-view--nodes nil
  "Visible view nodes in the current layout.")

(defvar-local mindmapper-view--order nil
  "Visible view nodes ordered top-to-bottom.")

(defvar-local mindmapper-view--overlays nil
  "Overlays highlighting the active node, one per label line.")

(defvar-local mindmapper-view--overlay nil
  "First active-node overlay, retained for compatibility and tests.")

(defvar-local mindmapper-view--focus-canonical nil
  "Path whose focus state the collapse hash currently encodes.
Non-nil means only that path and its ancestors are open, so a later
focus can be applied incrementally.  Cleared by manual folding.")

(defvar-local mindmapper-view--visible-total 0
  "Number of visible nodes in the last draw.")

(defvar-local mindmapper-view--connector-cells nil
  "Grid cells that contain tree connectors during a draw.")

(defvar-local mindmapper-view--freeform nil
  "Non-nil when the horizontal view shows only marked subtrees.")

(defvar mindmapper-view--build-active nil
  "Active path used while building a layout for current-only details.")
(defconst mindmapper-view-max-expanded-nodes 40
  "Hard limit on the number of visible nodes in a view.")

(defvar mindmapper-view--node-budget nil
  "Remaining layout node budget during a build, or nil for unlimited.")

(defvar-local mindmapper-view--truncated nil
  "Non-nil when the last redraw omitted nodes at the node limit.")

(defvar-local mindmapper-view--source-file-state nil
  "On-disk state of the source file when the view was last refreshed.")

(defvar mindmapper--edit-occurrences nil
  "Per-level duplicate-label occurrences for the heading being edited.")

(defvar-local mindmapper-view--link-view nil
  "Active node path while the link graph is shown, or nil.")

(defvar-local mindmapper-view--view-window-size nil
  "Window (width . height) used for the last centred view.")

(defvar-local mindmapper-view--view-overflow nil
  "Cons of booleans: whether the view overflows horizontally/vertically.")

(defvar-local mindmapper-view--only-marked nil
  "Non-nil while building a freeform view.")

(defvar-local mindmapper-view--last-source-point nil
  "Source buffer point last synchronized with this horizontal view.")

(defvar-local mindmapper-view--last-source-path nil
  "Source heading path last synchronized with this horizontal view.")

(defvar mindmapper-view-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map special-mode-map)
    map)
  "Keymap for `mindmapper-view-mode'.")

(defun mindmapper-view--node-at-path (path)
  "Return the original mindmapper node at PATH."
  (mindmapper--node-at path))

(defun mindmapper-view--visible-count (collapsed &optional focus expand-prefix)
  "Count visible nodes under COLLAPSED state, stopping past the limit.
FOCUS, when non-nil, prunes branches outside that focus path.  When
EXPAND-PREFIX is non-nil, paths inside that subtree are treated as fully
expanded regardless of COLLAPSED so the limit can be checked early."
  (let* ((scope (mindmapper-view--scope-root))
         (limit mindmapper-view-max-expanded-nodes)
         (collapsed (or collapsed (make-hash-table :test 'equal)))
         (focus (and focus
                     (mindmapper-view--in-scope-p focus)
                     focus))
         (expand-prefix (and expand-prefix
                             (mindmapper-view--in-scope-p expand-prefix)
                             expand-prefix)))
    (cl-labels
        ((walk (node path)
           (if (or (and (not (and expand-prefix
                                   (mindmapper--path-prefix-p
                                    expand-prefix path)))
                         (gethash path collapsed))
                   (mindmapper--code-block-language
                    (mindmapper-node-label node))
                   (and focus
                        (not (mindmapper--path-prefix-p path focus))))
               1
             (let ((count 1)
                   (index 0))
               (catch 'limit
                 (dolist (child (mindmapper-node-children node))
                   (setq count
                         (+ count (walk child (append path (list index)))))
                   (when (> count limit)
                     (throw 'limit (1+ limit)))
                   (setq index (1+ index)))
                 count)))))
      (walk (mindmapper--node-at scope) scope))))
(defun mindmapper-view--scope-root ()
  "Return the root path of the tree currently displayed by this view."
  (or mindmapper-view--narrow-path mindmapper--root-path))

(defun mindmapper-view--in-scope-p (path)
  "Return non-nil when PATH is inside the current view scope."
  (or (null mindmapper-view--narrow-path)
      (mindmapper--path-prefix-p mindmapper-view--narrow-path path)))

(defun mindmapper-view--scoped-marked-paths ()
  "Return marked subtree roots inside the current view scope."
  (cl-remove-if-not #'mindmapper-view--in-scope-p
                    (mindmapper--marked-paths)))

(defun mindmapper-view--node-count (node)
  "Return the number of nodes in NODE's subtree.
The parser caches this on every node, so this is normally O(1)."
  (or (mindmapper-node-size node)
      (let ((count
             (if (mindmapper-node-children node)
                 (1+ (cl-loop for child in (mindmapper-node-children node)
                              sum (mindmapper-view--node-count child)))
               1)))
        (setf (mindmapper-node-size node) count)
        count)))

(defun mindmapper-view--path-chain (path)
  "Return the list of paths from the root down to PATH."
  (let (chain)
    (while path
      (push (copy-sequence path) chain)
      (setq path (butlast path)))
    chain))

(defun mindmapper-view--refocus (old new)
  "Move collapse state from a focus on OLD to one on NEW.
Return non-nil when visible branches actually changed."
  (let* ((old-chain (mindmapper-view--path-chain old))
         (new-chain (mindmapper-view--path-chain new))
         (common 0)
         (changed nil))
    (while (and (< common (length old-chain))
                (< common (length new-chain))
                (equal (nth common old-chain) (nth common new-chain)))
      (setq common (1+ common)))
    (dolist (p (nthcdr common old-chain))
      (let ((node (ignore-errors (mindmapper--node-at p))))
        (when (and node (mindmapper-node-children node))
          (unless (gethash p mindmapper--collapsed)
            (setq changed t))
          (puthash p t mindmapper--collapsed))))
    (dolist (p (nthcdr common new-chain))
      (when (gethash p mindmapper--collapsed)
        (setq changed t))
      (remhash p mindmapper--collapsed))
    (when (gethash mindmapper--root-path mindmapper--collapsed)
      (setq changed t)
      (remhash mindmapper--root-path mindmapper--collapsed))
    changed))

(defun mindmapper-view--emoji-char-p (char)
  "Return non-nil when CHAR is an emoji or emoji component."
  (or (and (<= #x1F000 char #x1FAFF))
      (and (<= #x1F1E6 char #x1F1FF))
      (and (<= #x2600 char #x27BF))
      (and (<= #x2B00 char #x2BFF))
      (and (<= #xFE00 char #xFE0F))
      (and (<= #x1F3FB char #x1F3FF))
      (= char #x200D)
      (= char #x20E3)
      (memq char '(#x203C #x2049 #x2122 #x2139 #x231A #x231B
                   #x2328 #x23CF #x23E9 #x23EA #x23EB #x23EC
                   #x23ED #x23EE #x23EF #x23F0 #x23F1 #x23F2
                   #x23F3 #x23F8 #x23F9 #x23FA #x24C2 #x25AA
                   #x25AB #x25B6 #x25C0 #x25FB #x25FC #x25FD
                   #x25FE #x2934 #x2935 #x3030 #x303D #x3297
                   #x3299))))

(defun mindmapper-view--strip-emoji (text)
  "Return TEXT with emoji and whitespace surrounding emoji removed.
Non-emoji text spacing and text properties are preserved."
  (if (or (null text)
          (not (stringp text))
          (null (string-match-p "[^ -~\t\n\r]" text)))
      text
    (let ((i 0)
          (len (length text))
          (parts nil)
          (pending-space nil)
          (changed nil)
          (space-char-p (lambda (char)
                          (memq char '(?\s ?\t ?\n ?\r)))))
      (while (< i len)
        (let ((char (aref text i)))
          (if (mindmapper-view--emoji-char-p char)
              (progn
                (setq changed t)
                (let ((had-space nil))
                  (while (and parts
                              (funcall space-char-p
                                       (aref (car parts) 0)))
                    (pop parts)
                    (setq had-space t))
                  (setq i (1+ i))
                  (while (and (< i len)
                              (funcall space-char-p (aref text i)))
                    (setq had-space t)
                    (setq i (1+ i)))
                  (when (and had-space parts (< i len))
                    (setq pending-space t))))
            (when (and pending-space
                       (not (funcall space-char-p char)))
              (push " " parts)
              (setq pending-space nil))
            (push (substring text i (1+ i)) parts)
            (setq pending-space nil)
            (setq i (1+ i)))))
      (if (not changed)
          text
        (apply #'concat (nreverse parts))))))

(defun mindmapper-view--build-children (children path)
  "Build visible layout children under PATH in source order.
The focused or active path is built first so it survives the node cap."
  (let* ((focus (and mindmapper-view--focus-canonical
                     (not mindmapper-view--only-marked)
                     (mindmapper-view--in-scope-p
                      mindmapper-view--focus-canonical)
                     mindmapper-view--focus-canonical))
         (priority-path (or focus mindmapper-view--build-active))
         (priority-index
          (and priority-path
               (mindmapper--path-prefix-p path priority-path)
               (< (length path) (length priority-path))
               (nth (length path) priority-path)))
         (indices (cl-loop for _child in children
                           for i from 0
                           when (or (not mindmapper-view--only-marked)
                                    (and mindmapper--marked
                                         (gethash (append path (list i))
                                                  mindmapper--marked)))
                           collect i))
         (ordered (if (and priority-index
                           (memq priority-index indices))
                      (cons priority-index
                            (delq priority-index (copy-sequence indices)))
                    indices))
         (built nil))
    (dolist (i ordered)
      (let ((layout (mindmapper-view--build
                     (nth i children) (append path (list i)))))
        (when layout
          (push (cons i layout) built))))
    (mapcar #'cdr (sort built (lambda (a b) (< (car a) (car b)))))))

(defun mindmapper-view--build (node path &optional no-children)
  "Build a view layout node for NODE at PATH.
NO-CHILDREN renders the node as a leaf, used by the link graph.
A non-nil `mindmapper-view--node-budget' caps the total built nodes."
  (when (and mindmapper-view--node-budget
             (<= mindmapper-view--node-budget 0))
    (setq mindmapper-view--truncated t))
  (when (or (null mindmapper-view--node-budget)
            (> mindmapper-view--node-budget 0))
    (when mindmapper-view--node-budget
      (setq mindmapper-view--node-budget (1- mindmapper-view--node-budget)))
    (let* ((label (string-trim
                 (mindmapper-view--strip-emoji
                  (mindmapper-node-label node))))
         (node-labels (mindmapper--path-labels path))
         (ambiguous (mindmapper-view--labels-ambiguous-p path))
         (tags (if ambiguous
                   (mindmapper-node-tags node)
                 (and mindmapper--tags
                      (gethash node-labels mindmapper--tags))))
         (todo (if ambiguous
                   (mindmapper-node-todo node)
                 (and mindmapper--todo
                      (gethash node-labels mindmapper--todo))))
         (detail (and mindmapper-view-detail-view
                      (or (not mindmapper-view-detail-current-only)
                          (equal path (or mindmapper-view--build-active
                                          mindmapper-view--active)))
                      (if ambiguous
                          (mindmapper-node-detail node)
                        (and mindmapper--details
                             (gethash node-labels mindmapper--details)))))
         (children (mindmapper-node-children node))
         (focus (and mindmapper-view--focus-canonical
                     (not mindmapper-view--only-marked)
                     (mindmapper-view--in-scope-p
                      mindmapper-view--focus-canonical)
                     mindmapper-view--focus-canonical))
         (in-focus (or (null focus)
                       (mindmapper--path-prefix-p path focus)))
         (collapsed (or (gethash path mindmapper--collapsed)
                        (not in-focus)))
         (language (mindmapper--code-block-language label))
         (lines (if language
                    (cons label
                          (mapcar (lambda (child)
                                    (mindmapper-view--strip-emoji
                                     (mindmapper--code-line-text
                                      (mindmapper-node-label child))))
                                  children))
                  (mindmapper--wrap-text label mindmapper-view-max-label-width)))
         (visible (unless (or collapsed language no-children)
                    (mindmapper-view--build-children children path)))
         (layout (mindmapper-view-node-create
                  :path path :label label :lines lines :children visible
                  :todo todo)))
    (when todo
      (setcar lines (concat todo " " (car lines)))
      (setf (mindmapper-view-node-lines layout) lines))
    (when (and mindmapper--marked
               (gethash path mindmapper--marked))
      (setq lines (cons (concat "* " (car lines)) (cdr lines)))
      (setf (mindmapper-view-node-lines layout) lines))
    (when tags
      (let ((suffix (mindmapper-view--strip-emoji
                     (mindmapper--tag-suffix tags path))))
        (if language
            (setcar lines (concat (car lines) suffix))
          (setcar (last lines) (concat (car (last lines)) suffix)))
        (setf (mindmapper-view-node-lines layout) lines)))
    (when (and collapsed children (not language) (not no-children))
      (let* ((count (if (eq mindmapper-view-folded-count-scope 'children)
                        (length children)
                      (1- (mindmapper-view--node-count node))))
             (marker (if mindmapper-view-folded-count
                         (format mindmapper-view-folded-count-format count)
                       "[+]"))
             (copy (copy-sequence lines)))
        (setcar (last copy) (concat (car (last copy)) " " marker))
        (setf (mindmapper-view-node-lines layout) copy)))
    (let* ((lines (mindmapper-view-node-lines layout))
           (label-h (length lines))
           (link-count (length (mindmapper--node-links node-labels)))
           (label-start (if (> link-count 0) 1 0)))
      (when (> link-count 0)
        (setq lines
              (cons (format "%d link%s" link-count
                            (if (= link-count 1) "" "s"))
                    lines)))
      (when (and detail (not language)
                 (not (string-empty-p (string-trim detail))))
        (let ((width (max 10 (- mindmapper-view-max-label-width 2)))
              (detail-lines nil))
          (dolist (raw (split-string (string-trim detail) "\n"))
            (let ((clean (mindmapper-view--strip-emoji raw)))
              (unless (string-empty-p clean)
                (dolist (line (mindmapper--wrap-text clean width))
                  (push (concat "  " line) detail-lines)))))
          (setq detail-lines (nreverse detail-lines))
          (when (and mindmapper-view-detail-max-lines
                     (> (length detail-lines)
                        mindmapper-view-detail-max-lines))
            (setq detail-lines
                  (if (<= mindmapper-view-detail-max-lines 0)
                      nil
                    (append (cl-subseq
                             detail-lines 0
                             (1- mindmapper-view-detail-max-lines))
                            (list "  …")))))
          (setq lines (append lines detail-lines))))
      (setf (mindmapper-view-node-label-h layout) label-h
            (mindmapper-view-node-label-start layout) label-start
            (mindmapper-view-node-lines layout) lines))
    (setf (mindmapper-view-node-w layout)
          (cl-loop for line in (mindmapper-view-node-lines layout)
                   maximize (string-width line)))
    (setf (mindmapper-view-node-h layout)
          (length (mindmapper-view-node-lines layout)))
    layout)))

(defun mindmapper-view--flatten (node)
  "Return NODE and all of its visible descendants."
  (cons node (cl-mapcan #'mindmapper-view--flatten
                        (mindmapper-view-node-children node))))

(defun mindmapper-view--assign-x (node x)
  "Assign X to NODE and its children."
  (setf (mindmapper-view-node-x node) x)
  (let ((child-x (+ x (mindmapper-view-node-w node) mindmapper-view-gap)))
    (dolist (child (mindmapper-view-node-children node))
      (mindmapper-view--assign-x child child-x))))

(defun mindmapper-view--assign-y (node y)
  "Assign Y to NODE and its children, returning the next free row."
  (if (null (mindmapper-view-node-children node))
      (progn
        (setf (mindmapper-view-node-y node) y)
        (+ y (mindmapper-view-node-h node) mindmapper-view-line-spacing))
    (let ((next y))
      (let ((offset (or (mindmapper-view-node-label-start node) 0))
            (child-start (+ y (or (mindmapper-view-node-label-start node) 0))))
      (dolist (child (mindmapper-view-node-children node))
        (setq next (mindmapper-view--assign-y child child-start))
        (setq child-start next))
      (let* ((first (car (mindmapper-view-node-children node)))
             (last (car (last (mindmapper-view-node-children node))))
             (top (mindmapper-view--connector-row first))
             (bottom (mindmapper-view--connector-row last))
             (wanted (/ (+ top bottom) 2))
             )
        (setf (mindmapper-view-node-y node)
              (max y (- wanted offset)))
        (max next (+ (mindmapper-view-node-y node)
                     (mindmapper-view-node-h node)
                     mindmapper-view-line-spacing)))))))

(defun mindmapper-view--grid-put (grid x y char &optional connector)
  "Put CHAR at X, Y in GRID when in bounds.
CHAR may be a character or a one-character string.  When CONNECTOR is
non-nil, remember the cell for connector fontification."
  (when (and (>= x 0) (>= y 0)
             (< y (length grid))
             (< x (length (aref grid y))))
    (aset (aref grid y) x (if (characterp char) char (aref char 0)))
    (when connector
      (push (cons x y) mindmapper-view--connector-cells))))

(defun mindmapper-view--grid-hline (grid x1 x2 y char)
  "Draw CHARS from X1 to X2 at Y in GRID."
  (let ((x (min x1 x2))
        (end (max x1 x2)))
    (while (<= x end)
      (mindmapper-view--grid-put grid x y char t)
      (setq x (1+ x)))))

(defun mindmapper-view--grid-vline (grid x y1 y2 char)
  "Draw CHARS from Y1 to Y2 at X in GRID."
  (let ((y (min y1 y2))
        (end (max y1 y2)))
    (while (<= y end)
      (mindmapper-view--grid-put grid x y char t)
      (setq y (1+ y)))))

(defun mindmapper-view--connector-row (node)
  "Return the row where NODE's connector attaches.
Every node attaches on its first label line, even when a link-count
metadata line sits above the label or details sit below it."
  (+ (mindmapper-view-node-y node)
     (or (mindmapper-view-node-label-start node) 0)))

(defun mindmapper-view--connector-cell (left right up down)
  "Return the box-drawing character for a connector junction.
LEFT, RIGHT, UP and DOWN say which arms the junction has."
  (cond
   ((and left right up down) "╫")
   ((and left right down) "┬")
   ((and left right up) "┴")
   ((and left right) "─")
   ((and left up down) "╫")
   ((and right up down) "├")
   ((and right down) "┌")
   ((and right up) "└")
   ((and left down) "┐")
   ((and left up) "┘")
   ((and up down) "│")
   ((or left right) "─")
   ((or up down) "│")
   (t " ")))

(defun mindmapper-view--draw-connectors (grid node)
  "Draw NODE's connectors into GRID."
  (let ((children (mindmapper-view-node-children node)))
    (when children
      (let* ((pseudo (null (mindmapper-view-node-path node)))
             (parent-x (mindmapper-view-node-x node))
             (parent-w (mindmapper-view-node-w node))
             (parent-y (mindmapper-view--connector-row node))
             (mids (mapcar #'mindmapper-view--connector-row children))
             (bottom (apply #'max mids)))
        (if pseudo
            (let* ((rail (+ parent-x parent-w -1))
                   (rail-bottom (max bottom
                                     (+ (mindmapper-view-node-y node)
                                        (mindmapper-view-node-h node) -1))))
              ;; One rail down the breadcrumb, continuing below D to
              ;; branch each child in source order.
              (mindmapper-view--grid-vline
               grid rail (mindmapper-view-node-y node) rail-bottom "│")
              (cl-loop for child in children
                       for mid in mids
                       do (mindmapper-view--grid-hline
                           grid (1+ rail)
                           (1- (mindmapper-view-node-x child))
                           mid "─")
                       do (mindmapper-view--grid-put
                           grid rail mid
                           (mindmapper-view--connector-cell
                            nil t
                            (> mid (mindmapper-view-node-y node))
                            (< mid rail-bottom))
                           t)))
          (let* ((trunk (+ parent-x parent-w 2))
                 (top (apply #'min mids))
                 (bottom (apply #'max mids))
                 (line-index (max 0 (- parent-y
                                       (mindmapper-view-node-y node))))
                 (connector-line (nth line-index
                                      (mindmapper-view-node-lines node)))
                 (connector-width
                  (min parent-w (string-width (or connector-line "")))))
            (mindmapper-view--grid-vline grid trunk top bottom "│")
            (mindmapper-view--grid-hline grid (+ parent-x connector-width)
                                        (1- trunk) parent-y "─")
            (cl-loop for child in children
                     for mid in mids
                     do (mindmapper-view--grid-hline
                         grid (1+ trunk) (1- (mindmapper-view-node-x child))
                         mid "─"))
            (dolist (row (delete-dups (cons parent-y (copy-sequence mids))))
              (mindmapper-view--grid-put
               grid trunk row
               (mindmapper-view--connector-cell
                (= row parent-y)
                (memq row mids)
                (> row top)
                (< row bottom))
               t))))))))

(defun mindmapper-view--draw-node (grid node)
  "Draw NODE's label into GRID."
  (let ((x (mindmapper-view-node-x node))
        (y (mindmapper-view-node-y node)))
    (cl-loop for line in (mindmapper-view-node-lines node)
             for row from y
             when (< row (length grid))
             do (let* ((grid-row (aref grid row))
                       (row-len (length grid-row))
                       (line-len (length line))
                       (start (max 0 x))
                       (end (min row-len (+ x line-len))))
                  (when (< start end)
                    (dotimes (i (- end start))
                      (aset grid-row (+ start i)
                            (aref line (- (+ start i) x)))))))))

(defun mindmapper-view--key-prefix-end (line)
  "Return the end position of the key prefix in LINE, or nil.
The key prefix is the non-empty text before the first separator
matching `mindmapper-view-key-separator-regexp', with trailing
whitespace excluded.  Only `A: B' and `A - B' forms with a non-empty
value are accepted, so labels like \"a --\" or \"a || b\" are not colored.
Labels containing brackets or parentheses are not treated as
key/value labels."
  (unless (string-match-p "[][()]" line)
    (let ((start (string-match mindmapper-view--key-separator-regexp line)))
      (when start
        (let* ((end (match-end 0))
               (value (string-trim (substring line end)))
               (sign-chars "-–—―−:：;；|｜=→⇒<>~*"))
          (when (and (> (length value) 0)
                     (not (string-match-p
                           (regexp-quote (string (aref value 0)))
                           sign-chars)))
            (let ((pos start))
              (while (and (> pos 0)
                          (memq (aref line (1- pos)) '(?\s ?\t)))
                (setq pos (1- pos)))
              (when (and (> pos 0)
                         (not (string-empty-p
                               (string-trim (substring line 0 pos))))
                         (not (string-match-p
                               (regexp-quote
                                (string (aref line (1- pos))))
                               sign-chars)))
                pos))))))))

(defun mindmapper-view--tag-offset (line)
  "Return the start index of the tag face property in LINE, or nil."
  (let ((i 0)
        (len (length line))
        found)
    (while (and (< i len) (null found))
      (let ((face (get-text-property i 'face line)))
        (if (or (eq face 'mindmapper-tag)
                (and (listp face) (memq 'mindmapper-tag face)))
            (setq found i)
          (setq i (next-single-property-change i 'face line len)))))
    found))

(defun mindmapper-view--row-offsets (grid)
  "Return start buffer positions for each row in GRID."
  (let ((offset 1)
        (offsets (make-vector (length grid) 1)))
    (dotimes (row (length grid))
      (aset offsets row offset)
      (setq offset (+ offset (length (aref grid row)) 1)))
    offsets))

(defun mindmapper-view--draw (nodes height active &optional centered)
  "Draw NODES into the current buffer and activate ACTIVE.
With CENTERED, pad the graph into a centered modal panel."
  (let* ((graph-width (max 1 (cl-loop for node in nodes
                                      maximize (+ (mindmapper-view-node-x node)
                                                  (mindmapper-view-node-w node)))))
         (graph-height (max 1 height))
         (window (and centered (get-buffer-window (current-buffer) t)))
         (avail-width (if window (window-body-width window) 80))
         (avail-height (if window (window-body-height window) 24))
         (fits-width (<= graph-width avail-width))
         (fits-height (<= graph-height avail-height))
         (pad-left (if (and centered fits-width)
                       (max 0 (/ (- avail-width graph-width) 2))
                     0))
         (pad-top (if (and centered fits-height)
                      (max 0 (/ (- avail-height graph-height) 2))
                    0))
         (pad-right (if (and centered fits-width)
                        (max 0 (- avail-width graph-width pad-left))
                      0))
         (pad-bottom (if (and centered fits-height)
                         (max 0 (- avail-height graph-height pad-top))
                       0))
         (width (max 1 (+ graph-width pad-left pad-right)))
         (height (max 1 (+ graph-height pad-top pad-bottom)))
         (grid (let ((rows (make-vector height nil)))
                 (dotimes (row height)
                   (aset rows row (make-vector width ?\s)))
                 rows))
         (offsets nil)
         (spans nil)
         (key-spans nil)
         (tag-spans nil)
         (todo-spans nil)
         (ranges (make-hash-table :test 'equal))
         (line-ranges (make-hash-table :test 'equal)))
    (setq mindmapper-view--view-overflow
          (and centered (cons (not fits-width) (not fits-height))))
    (when centered
      (setq mindmapper-view--view-window-size
            (and window (cons (window-body-width window)
                              (window-body-height window)))))
    (when (> pad-left 0)
      (dolist (node nodes)
        (setf (mindmapper-view-node-x node)
              (+ (mindmapper-view-node-x node) pad-left))))
    (when (> pad-top 0)
      (dolist (node nodes)
        (setf (mindmapper-view-node-y node)
              (+ (mindmapper-view-node-y node) pad-top))))
    (setq mindmapper-view--connector-cells nil
          mindmapper-view--visible-total
          (length (cl-remove-if-not #'mindmapper-view-node-path nodes)))
    (dolist (node nodes)
      (mindmapper-view--draw-connectors grid node))
    (dolist (node nodes)
      (mindmapper-view--draw-node grid node))
    (setq offsets (mindmapper-view--row-offsets grid))
    (dolist (node nodes)
      (let* ((path (mindmapper-view-node-path node))
             (x (mindmapper-view-node-x node))
             (y (mindmapper-view-node-y node))
             (lines (mindmapper-view-node-lines node))
             (label-h (mindmapper-view-node-label-h node))
             (label-start (mindmapper-view-node-label-start node))
             (line-list
              (cl-loop for line in lines
                       for row from y
                       for start = (+ (aref offsets row) x)
                       collect (cons start (+ start (length line)))))
             (first (car line-list))
             (last (car (last line-list))))
        (when path
          (puthash path line-list line-ranges)
          (puthash path (cons (car first) (cdr last)) ranges))
        (let* ((node-labels (and path (mindmapper--path-labels path)))
               (bookmark-entry (and path mindmapper--bookmarks
                                    (gethash node-labels mindmapper--bookmarks)))
               (bookmarked (and path bookmark-entry
                                (equal (mindmapper--bookmark-path
                                        node-labels bookmark-entry)
                                       path)))
               (face (cond
                      (bookmarked 'mindmapper-view-bookmark)
                      ((equal path (mindmapper-view--scope-root))
                       'mindmapper-view-root)
                      (t 'mindmapper-view-node))))
          (cl-loop for range in line-list
                   for index from 0
                   do (push (list (car range) (cdr range) path
                                  (cond
                                   ((< index label-start)
                                    face)
                                   ((>= index (+ label-start label-h))
                                    'mindmapper-view-detail)
                                   ((and (null path)
                                         (string= "│"
                                                  (string-trim
                                         (nth index lines))))
                                    'mindmapper-view-connector)
                                   (t face)))
                            spans))
          (when path
            (cl-loop for line in lines
                     for range in line-list
                     for offset = (mindmapper-view--tag-offset line)
                     when offset
                     do (push (list (+ (car range) offset)
                                    (cdr range)
                                    path)
                              tag-spans)))
          (when (and path (mindmapper-view-node-todo node))
            (let* ((todo (mindmapper-view-node-todo node))
                   (line (nth label-start lines))
                   (offset (or (string-match (regexp-quote todo) line) 0))
                   (start (+ (aref offsets (+ y label-start)) x offset)))
              (push (list start (+ start (length todo)) path
                          (if (equal todo "DONE")
                              'mindmapper-view-done
                            'mindmapper-view-todo))
                    todo-spans)))
        (when path
          (let* ((label-lines (cl-subseq lines label-start
                                         (+ label-start (max 1 label-h))))
                 (separator-line
                  (and (mindmapper-view--key-prefix-end
                        (mindmapper-view-node-label node))
                       (cl-position-if #'mindmapper-view--key-prefix-end
                                       label-lines))))
          (when separator-line
            (let ((key-end (mindmapper-view--key-prefix-end
                            (nth separator-line label-lines))))
              (cl-loop for line in label-lines
                       for row from (+ y label-start)
                       for index from 0
                       for start = (+ (aref offsets row) x)
                       do (cond
                           ((< index separator-line)
                            (push (cons start (+ start (length line)))
                                  key-spans))
                           ((= index separator-line)
                            (push (cons start (+ start key-end))
                                  key-spans)))))))))))
    (mapc #'delete-overlay mindmapper-view--overlays)
    (setq mindmapper-view--overlays nil
          mindmapper-view--overlay nil)
    (let ((inhibit-read-only t))
      (erase-buffer)
      (insert (mapconcat (lambda (row) (concat (aref grid row)))
                         (number-sequence 0 (1- height)) "\n"))
      (insert "\n")
      (dolist (span spans)
        (put-text-property (nth 0 span) (nth 1 span)
                           'face (nth 3 span))
        (put-text-property (nth 0 span) (nth 1 span)
                           'mindmapper-view-path (nth 2 span))
        (put-text-property (nth 0 span) (nth 1 span)
                           'mindmapper-path (nth 2 span)))
      (dolist (cell mindmapper-view--connector-cells)
        (let ((pos (+ (aref offsets (cdr cell)) (car cell))))
          (unless (get-text-property pos 'mindmapper-view-path)
            (put-text-property pos (1+ pos)
                               'face 'mindmapper-view-connector))))
      (dolist (span key-spans)
        (let ((base (get-text-property (car span) 'face)))
          (put-text-property
           (car span) (cdr span) 'face
           (cons 'mindmapper-view-key
                 (if (listp base) base (list base))))))
      (dolist (span tag-spans)
        (let ((base (get-text-property (nth 0 span) 'face)))
          (put-text-property
           (nth 0 span) (nth 1 span) 'face
           (cons 'mindmapper-tag
                 (if (listp base) base (list base))))))
      (dolist (span todo-spans)
        (put-text-property (nth 0 span) (nth 1 span)
                           'face (nth 3 span))))
    (setq mindmapper-view--ranges ranges
          mindmapper-view--line-ranges line-ranges
          mindmapper-view--nodes nodes
          mindmapper-view--order (sort (cl-remove-if-not
                                       #'mindmapper-view-node-path
                                       (copy-sequence nodes))
                                      (lambda (a b)
                                        (if (= (mindmapper-view-node-y a)
                                               (mindmapper-view-node-y b))
                                            (< (mindmapper-view-node-x a)
                                               (mindmapper-view-node-x b))
                                          (< (mindmapper-view-node-y a)
                                             (mindmapper-view-node-y b))))))
    (let* ((scope-root (mindmapper-view--scope-root))
           (path (or (and active (gethash active ranges) active)
                     (and (gethash scope-root ranges) scope-root)
                     (mindmapper-view-node-path (car nodes)))))
      (setq mindmapper-view--active path)
      (mindmapper-view--apply-active path)
      (let ((range (gethash path ranges)))
        (goto-char (car range))
        (when mindmapper-view-center-selected
          (mindmapper-view--center)))))
  (setq header-line-format (mindmapper-view--header)))

(defun mindmapper-view--path-lessp (a b)
  "Return non-nil when path A comes before path B in document order."
  (let ((a (cdr a))
        (b (cdr b)))
    (while (and a b (= (car a) (car b)))
      (setq a (cdr a)
            b (cdr b)))
    (cond
     ((null a) t)
     ((null b) nil)
     (t (< (car a) (car b))))))

(defun mindmapper-view--redraw-freeform (&optional keep-path)
  "Redraw only the marked subtrees, keeping KEEP-PATH active if possible."
  (setq mindmapper-view--truncated nil)
  (let* ((active (or keep-path mindmapper-view--active
                     (mindmapper-view--scope-root)))
         (mindmapper-view--build-active active)
         (paths (sort (mindmapper-view--scoped-marked-paths)
                      #'mindmapper-view--path-lessp))
         (mindmapper-view--only-marked t)
         (roots (let ((mindmapper-view--node-budget
                       mindmapper-view-max-expanded-nodes))
                  (delq nil
                        (cl-loop for path in paths
                                 for node = (ignore-errors
                                              (mindmapper--node-at path))
                                 when node
                                 collect (mindmapper-view--build
                                          node path)))))
         (height 0))
    (dolist (root roots)
      (mindmapper-view--assign-x root 0)
      (setq height (mindmapper-view--assign-y root height)))
    (mindmapper-view--draw (cl-mapcan #'mindmapper-view--flatten roots)
                          height active mindmapper-view-center-view)))

(defun mindmapper-view--redraw-link (&optional keep-path active)
  "Redraw the link graph rooted at the link-view node.
KEEP-PATH is used when there is no explicit link-view root; ACTIVE is
the node to highlight and to show details for."
  (setq mindmapper-view--truncated nil)
  (let* ((path (or mindmapper-view--link-view keep-path))
         (active (or active path))
         (node (ignore-errors (mindmapper--node-at path))))
    (if (null node)
        (progn
          (setq mindmapper-view--link-view nil)
          (mindmapper-view--redraw nil))
      (let* ((mindmapper-view--build-active active)
             (labels (mindmapper--path-labels path))
             (mindmapper-view--node-budget
              mindmapper-view-max-expanded-nodes)
             (root (mindmapper-view--build node path t))
             (children nil))
        (dolist (other (mindmapper--node-links labels))
          (let ((other-path (ignore-errors
                              (mindmapper--path-for-labels other))))
            (when (and other-path
                       (not (equal other-path path))
                       (mindmapper-view--in-scope-p other-path))
              (let ((other-node (ignore-errors
                                  (mindmapper--node-at other-path))))
                (when other-node
                  (let ((child (mindmapper-view--build
                                other-node other-path t)))
                    (when child
                      (push child children))))))))
        (setf (mindmapper-view-node-children root) (nreverse children))
        (setq mindmapper-view--link-view path)
        (mindmapper-view--assign-x root 0)
        (let ((height (mindmapper-view--assign-y root 0)))
          (mindmapper-view--draw (mindmapper-view--flatten root) height active
                                 mindmapper-view-center-view))))))
(defun mindmapper-view--graph-width (root)
  "Assign x positions under ROOT and return the rendered width."
  (mindmapper-view--assign-x root 0)
  (cl-loop for node in (mindmapper-view--flatten root)
           maximize (+ (mindmapper-view-node-x node)
                       (mindmapper-view-node-w node))))

(defun mindmapper-view--breadcrumb-tree (path)
  "Return a display root that summarises PATH's ancestors as one node.
The pseudo parent keeps every child of the real parent, so PATH's
siblings remain visible next to the active node."
  (let* ((scope (mindmapper-view--scope-root))
         (labels (nthcdr (1- (length scope))
                         (mindmapper--path-labels path)))
         (parent-path (butlast path))
         (parent (ignore-errors (mindmapper--node-at parent-path)))
         (crumb (mapconcat (lambda (label)
                             (mindmapper-view--strip-emoji label))
                           (butlast labels) " > "))
         (lines nil)
         (children
          (if parent
              (mindmapper-view--build-children
               (mindmapper-node-children parent) parent-path)
            (let ((layout (mindmapper-view--build
                           (mindmapper--node-at path) path)))
              (when layout (list layout))))))
    (dolist (label (butlast labels))
      (when lines
        (push "" lines))
      (let ((clean (mindmapper-view--strip-emoji label)))
        (dolist (line (or (mindmapper--wrap-text
                           clean mindmapper-view-max-label-width)
                          (list clean)))
          (push line lines))))
    (setq lines (nreverse lines))
    (let ((width (max 1 (cl-loop for line in lines
                                 maximize (string-width line)))))
      ;; Right-align the labels; the connector rail becomes a fixed
      ;; column one space to the right of the widest label.
      (setq lines
            (mapcar (lambda (line)
                      (concat (make-string (- width (string-width line)) ?\s)
                              line
                              " "))
                    lines)))
    (mindmapper-view-node-create
     :path nil
     :label crumb
     :lines lines
     :w (+ 2 (cl-loop for line in lines maximize (string-width line)))
     :h (length lines)
     :label-h (length lines)
     :label-start 0
     :children children)))

(defun mindmapper-view--assign-y-breadcrumb (root)
  "Assign ROOT and its children with the first child on D's row.
Children keep their source order and stack downward, so the breadcrumb
rail is never crossed by sibling branches."
  (setf (mindmapper-view-node-y root) 0)
  (let ((next (1- (max 1 (mindmapper-view-node-h root)))))
    (dolist (child (mindmapper-view-node-children root))
      (setq next (mindmapper-view--assign-y child next)))
    (max next (mindmapper-view-node-h root))))

(defun mindmapper-view--redraw (&optional keep-path)
  "Redraw the horizontal view, keeping KEEP-PATH active when possible."
  (unless mindmapper--tree
    (user-error "No mind map loaded"))
  (setq mindmapper-view--truncated nil)
  (cond
   (mindmapper-view--link-view
    (mindmapper-view--redraw-link nil mindmapper-view--active))
   ((and mindmapper-view--freeform
         (mindmapper-view--scoped-marked-paths))
    (mindmapper-view--redraw-freeform keep-path))
   (t
    (when (and mindmapper-view--freeform
               (null (mindmapper-view--scoped-marked-paths)))
      (setq mindmapper-view--freeform nil))
    (let* ((scope (mindmapper-view--scope-root))
           (active (or (and keep-path
                            (mindmapper-view--in-scope-p keep-path)
                            (ignore-errors
                              (mindmapper--node-at keep-path) t)
                            keep-path)
                       (and mindmapper-view--active
                            (mindmapper-view--in-scope-p mindmapper-view--active)
                            (ignore-errors
                              (mindmapper--node-at mindmapper-view--active) t)
                            mindmapper-view--active)
                       scope))
           (mindmapper-view--build-active active)
           (root (let ((mindmapper-view--node-budget
                        mindmapper-view-max-expanded-nodes))
                   (mindmapper-view--build (mindmapper--node-at scope) scope)))
           (window (get-buffer-window (current-buffer) t))
           (avail-width (if window (window-body-width window) 80)))
      (mindmapper-view--assign-x root 0)
      (when (and mindmapper-view-breadcrumb-parent
                 (not (equal active scope))
                 (> (mindmapper-view--graph-width root) avail-width))
        (let ((mindmapper-view--node-budget
               mindmapper-view-max-expanded-nodes))
          (setq root (mindmapper-view--breadcrumb-tree active))))
      (mindmapper-view--assign-x root 0)
      (let* ((nodes (mindmapper-view--flatten root))
             (height (if (null (mindmapper-view-node-path root))
                         (mindmapper-view--assign-y-breadcrumb root)
                       (mindmapper-view--assign-y root 0))))
        (mindmapper-view--draw nodes height active
                              mindmapper-view-center-view))))))

(defun mindmapper-view--center ()
  "Centre the active node in its window, horizontally and vertically."
  (interactive)
  (when-let* ((window (get-buffer-window (current-buffer) t)))
    (let* ((overflow mindmapper-view--view-overflow)
           (scroll-x (or (not mindmapper-view-center-view)
                         (car overflow)))
           (scroll-y (or (not mindmapper-view-center-view)
                         (cdr overflow)))
           (column (current-column))
           (width (window-body-width window))
           (scroll (max 0 (- column (/ width 2)))))
      (when scroll-x
        (set-window-hscroll window scroll))
      (when scroll-y
        (with-selected-window window
          (recenter))))))

(defun mindmapper-view-toggle-detail-view ()
  "Toggle inline details in the horizontal view."
  (interactive)
  (setq-local mindmapper-view-detail-view
              (not mindmapper-view-detail-view))
  (mindmapper-view--redraw mindmapper-view--active)
  (message "Inline details %s"
           (if mindmapper-view-detail-view "shown" "hidden")))

(defun mindmapper-view-toggle-detail-current ()
  "Toggle whether inline details are shown only for the active node."
  (interactive)
  (setq-local mindmapper-view-detail-current-only
              (not mindmapper-view-detail-current-only))
  (mindmapper-view--redraw mindmapper-view--active)
  (message "Details %s"
           (if mindmapper-view-detail-current-only
               "shown for the active node only"
             "shown for every node")))

(defun mindmapper-view--recenter-view ()
  "Redraw a padded view when its window changes size."
  (when (and mindmapper-view-center-view
             (get-buffer-window (current-buffer) t))
    (let* ((window (get-buffer-window (current-buffer) t))
           (size (cons (window-body-width window)
                       (window-body-height window))))
      (unless (equal size mindmapper-view--view-window-size)
        (mindmapper-view--redraw mindmapper-view--active)))))

(defun mindmapper-view--header ()
  "Return the header line for the horizontal view."
  (let* ((path mindmapper-view--active)
         (scope-node (ignore-errors
                       (mindmapper--node-at (mindmapper-view--scope-root))))
         (total (if scope-node
                    (mindmapper-view--node-count scope-node)
                  (mindmapper-view--node-count mindmapper--tree))))
    (format " %s    %d/%d nodes · horizontal%s"
            (if path
                (mindmapper-view--strip-emoji (mindmapper--breadcrumb path))
              "—")
            mindmapper-view--visible-total
            total
            (concat
             (if (and path (gethash path mindmapper--collapsed))
                 " · folded"
               "")
             (if mindmapper-view--freeform
                 " · freeform"
               "")
             (if mindmapper-view-detail-view
                 " · details"
               " · details hidden")
             (if mindmapper-view--link-view
                 " · link graph"
               "")
             (if mindmapper-view--narrow-path
                 " · narrowed"
               "")
             (if mindmapper-view--truncated
                 " · limited"
               "")))))

(defun mindmapper-view--path-at-point ()
  "Return the node path at point in the horizontal view."
  (or (get-text-property (point) 'mindmapper-view-path)
      (and (> (point) (point-min))
           (get-text-property (1- (point)) 'mindmapper-view-path))))

(defun mindmapper-view--apply-active (path)
  "Highlight only PATH's label text, one overlay per rendered line."
  (mapc #'delete-overlay mindmapper-view--overlays)
  (setq mindmapper-view--overlays nil
        mindmapper-view--overlay nil)
  (dolist (range (gethash path mindmapper-view--line-ranges))
    (let ((overlay (make-overlay (car range) (cdr range))))
      (overlay-put overlay 'face 'mindmapper-view-active)
      (overlay-put overlay 'priority 2)
      (push overlay mindmapper-view--overlays)
      (unless mindmapper-view--overlay
        (setq mindmapper-view--overlay overlay))))
  (setq mindmapper-view--overlays (nreverse mindmapper-view--overlays)))

(defun mindmapper-view--inline-detail-p (path)
  "Return non-nil when PATH displays inline detail text."
  (and mindmapper-view-detail-view
       mindmapper-view-detail-current-only
       mindmapper--details
       path
       (let* ((node (ignore-errors (mindmapper--node-at path)))
              (detail (and node
                           (gethash (mindmapper--path-labels path)
                                    mindmapper--details))))
         (and node
              detail
              (not (mindmapper--code-block-language
                    (mindmapper-node-label node)))
              (not (string-empty-p (string-trim detail)))))))

(defun mindmapper-view--update-overlay ()
  "Move the active-node overlay to the node at point."
  (mindmapper-view--ensure-point-on-node)
  (let ((path (mindmapper-view--path-at-point)))
    (when (and path (not (equal path mindmapper-view--active)))
      (let ((old mindmapper-view--active))
        (setq mindmapper-view--active path)
        (mindmapper-view--apply-active path)
        (setq header-line-format (mindmapper-view--header))
        (when (and mindmapper-view-detail-view
                   mindmapper-view-detail-current-only
                   (or (mindmapper-view--inline-detail-p old)
                       (mindmapper-view--inline-detail-p path)))
          (if mindmapper-view--link-view
              (mindmapper-view--redraw-link mindmapper-view--link-view path)
            (mindmapper-view--redraw path))))
      (when mindmapper-view-center-selected
        (mindmapper-view--center)))))

(defun mindmapper-view--sync-from-source-point (&rest _ignore)
  "Focus the source Org heading at point when switching to this view."
  (when (and (buffer-live-p mindmapper--source)
             (mindmapper--structured-source-p mindmapper--source)
             (not mindmapper-view--link-view)
             (not mindmapper-view--freeform))
    (let ((source-point (with-current-buffer mindmapper--source
                          (point)))
          (modified (with-current-buffer mindmapper--source
                      (buffer-modified-p))))
      (when modified
        (mindmapper-view--maybe-save-source mindmapper--source))
      ;; The common case: the source buffer has not changed and point
      ;; is exactly where it was.  Skip the full source scan entirely.
      (unless (and (not modified)
                   (equal source-point
                          mindmapper-view--last-source-point))
        (let ((path (with-current-buffer mindmapper--source
                      (mindmapper--org-point-path))))
          (setq mindmapper-view--last-source-point source-point)
          ;; Edits before source point shift its integer position even
          ;; though it is still on the same heading.  Compare heading
          ;; paths, not raw buffer positions.
          (unless (equal path mindmapper-view--last-source-path)
            (setq mindmapper-view--last-source-path path)
            (when (and path
                       (ignore-errors (mindmapper--node-at path) t)
                       (mindmapper-view--in-scope-p path)
                       (not (equal path mindmapper-view--active)))
              (setq mindmapper-view--active path
                    mindmapper--collapsed (make-hash-table :test 'equal)
                    mindmapper-view--focus-canonical path)
              (mindmapper--focus-path path)
              (mindmapper-view--redraw path)
              (mindmapper-view--goto-path path))))))))

(defun mindmapper-view--maybe-save-source (source)
  "Save modified Org SOURCE buffer when autosave-on-switch is enabled."
  (when (and mindmapper-view-autosave-on-switch
             (buffer-live-p source)
             (buffer-modified-p source)
             (buffer-file-name source)
             (mindmapper--structured-source-p source))
    (with-current-buffer source (save-excursion
      (save-buffer)))))

(defun mindmapper-view--ensure-point-on-node ()
  "Move point onto a node when it is in padding or other non-node text."
  (unless (mindmapper-view--path-at-point)
    (let* ((active (or mindmapper-view--active
                       (mindmapper-view--scope-root)))
           (range (or (gethash active mindmapper-view--ranges)
                      (gethash (mindmapper-view--scope-root)
                               mindmapper-view--ranges)
                      (let ((first (car mindmapper-view--order)))
                        (and first
                             (gethash (mindmapper-view-node-path first)
                                      mindmapper-view--ranges))))))
      (when range
        (goto-char (car range))))))

(defun mindmapper-view--auto-expand-child (path)
  "Focus PATH's branch when auto-expansion is enabled.
Open PATH's immediate children and fold sibling branches, so only the
active path is open.  Return non-nil only when visible branches changed."
  (when (and mindmapper-view-auto-expand-child
             (not (equal path mindmapper-view--active)))
    (let ((changed
           (if mindmapper-view--focus-canonical
               (mindmapper-view--refocus
                mindmapper-view--focus-canonical path)
             (mindmapper--focus-path path)
             t)))
      (setq mindmapper-view--focus-canonical path)
      changed)))

(defun mindmapper-view--goto-path (path &optional no-center)
  "Move point to PATH and make it active.
When `mindmapper-view-auto-expand-child' is non-nil, a folded target is
expanded one level first."
  (unless (mindmapper-view--in-scope-p path)
    (user-error "Node is outside the narrowed subtree"))
  (unless mindmapper-view--link-view
    (when (mindmapper-view--auto-expand-child path)
      (mindmapper-view--redraw path)))
  (when (and mindmapper-view-detail-view
             mindmapper-view-detail-current-only
             (not (equal path mindmapper-view--active))
             (or (mindmapper-view--inline-detail-p
                  mindmapper-view--active)
                 (mindmapper-view--inline-detail-p path)))
    (if mindmapper-view--link-view
        (mindmapper-view--redraw-link mindmapper-view--link-view path)
      (mindmapper-view--redraw path)))
  (let ((range (gethash path mindmapper-view--ranges)))
    (unless range
      (mindmapper-view--redraw path)
      (setq range (gethash path mindmapper-view--ranges)))
    (unless range
      (user-error "Node is not visible"))
    (goto-char (car range))
    (setq mindmapper-view--active path)
    (mindmapper-view--apply-active path)
    (setq header-line-format (mindmapper-view--header))
    (unless no-center
      (when mindmapper-view-center-selected
        (mindmapper-view--center)))))

(defun mindmapper-view--parent-path (path)
  "Return the parent path of PATH."
  (and (> (length path) 1)
       (not (equal path (mindmapper-view--scope-root)))
       (butlast path)))

(defun mindmapper-view--child-path (path)
  "Return the first child path of PATH when visible."
  (let ((node (mindmapper-view--node-at-path path)))
    (when (and node
               (not (gethash path mindmapper--collapsed))
               (not (mindmapper--code-block-language
                     (mindmapper-node-label node)))
               (mindmapper-node-children node))
      (append path (list 0)))))

(defun mindmapper-view--sibling-path (path delta)
  "Return PATH's sibling DELTA positions away, when visible."
  (when (> (length path) 1)
    (let* ((parent (butlast path))
           (index (car (last path)))
           (node (mindmapper-view--node-at-path parent))
           (count (and node (length (mindmapper-node-children node))))
           (new (+ index delta)))
      (when (and count (>= new 0) (< new count))
        (append parent (list new))))))

(defun mindmapper-view--order-index (path)
  "Return the position of PATH in the visible order."
  (cl-position path mindmapper-view--order
               :test #'equal
               :key #'mindmapper-view-node-path))

(defun mindmapper-view--next-visible-path (path)
  "Return the visible node after PATH in top-to-bottom order."
  (let* ((index (mindmapper-view--order-index path))
         (next (and index (nth (1+ index) mindmapper-view--order))))
    (and next (mindmapper-view-node-path next))))

(defun mindmapper-view--previous-visible-path (path)
  "Return the visible node before PATH in top-to-bottom order."
  (let* ((index (mindmapper-view--order-index path))
         (previous (and index (> index 0) (nth (1- index) mindmapper-view--order))))
    (and previous (mindmapper-view-node-path previous))))

(defun mindmapper-view--reading-index (path)
  "Return the preorder position of PATH."
  (cl-position path mindmapper-view--nodes
               :test #'equal
               :key #'mindmapper-view-node-path))

(defun mindmapper-view--next-reading-path (path)
  "Return the node after PATH in depth-first reading order."
  (let* ((index (mindmapper-view--reading-index path))
         (next (and index (nth (1+ index) mindmapper-view--nodes))))
    (and next (mindmapper-view-node-path next))))

(defun mindmapper-view--previous-reading-path (path)
  "Return the node before PATH in depth-first reading order."
  (let* ((index (mindmapper-view--reading-index path))
         (previous (and index (> index 0) (nth (1- index) mindmapper-view--nodes))))
    (and previous (mindmapper-view-node-path previous))))

(defun mindmapper-view-parent ()
  "Go to the parent node."
  (interactive)
  (let ((path (mindmapper-view--parent-path mindmapper-view--active)))
    (if path
        (mindmapper-view--goto-path path)
      (message "Already at the root"))))

(defun mindmapper-view-child ()
  "Go to the first visible child."
  (interactive)
  (let ((path (mindmapper-view--child-path mindmapper-view--active)))
    (if path
        (mindmapper-view--goto-path path)
      (message "No visible child"))))

(defun mindmapper-view-next-sibling ()
  "Go to the next sibling or the next visible node."
  (interactive)
  (let ((path (or (mindmapper-view--sibling-path mindmapper-view--active 1)
                  (mindmapper-view--next-visible-path mindmapper-view--active))))
    (if path
        (mindmapper-view--goto-path path)
      (message "No next node"))))

(defun mindmapper-view-previous-sibling ()
  "Go to the previous sibling or the previous visible node."
  (interactive)
  (let ((path (or (mindmapper-view--sibling-path mindmapper-view--active -1)
                  (mindmapper-view--previous-visible-path mindmapper-view--active))))
    (if path
        (mindmapper-view--goto-path path)
      (message "No previous node"))))

(defun mindmapper-view-next-node ()
  "Move to the next visible node in reading order."
  (interactive)
  (let ((path (mindmapper-view--next-reading-path mindmapper-view--active)))
    (if path
        (mindmapper-view--goto-path path)
      (user-error "No next node"))))

(defun mindmapper-view-previous-node ()
  "Move to the previous visible node in reading order."
  (interactive)
  (let ((path (mindmapper-view--previous-reading-path mindmapper-view--active)))
    (if path
        (mindmapper-view--goto-path path)
      (user-error "No previous node"))))

(defun mindmapper-view-next-sibling-only ()
  "Move to the next sibling, without falling back to another node."
  (interactive)
  (let ((path (mindmapper-view--sibling-path mindmapper-view--active 1)))
    (if path
        (mindmapper-view--goto-path path)
      (user-error "No next sibling"))))

(defun mindmapper-view-previous-sibling-only ()
  "Move to the previous sibling, without falling back to another node."
  (interactive)
  (let ((path (mindmapper-view--sibling-path mindmapper-view--active -1)))
    (if path
        (mindmapper-view--goto-path path)
      (user-error "No previous sibling"))))

(defun mindmapper-view-root ()
  "Go to the root node."
  (interactive)
  (mindmapper-view--goto-path (mindmapper-view--scope-root)))

(defun mindmapper-view-last ()
  "Go to the last visible node."
  (interactive)
  (when mindmapper-view--order
    (mindmapper-view--goto-path
     (mindmapper-view-node-path (car (last mindmapper-view--order))))))

(defun mindmapper-view-toggle-node ()
  "Fold or unfold the active node."
  (interactive)
  (let ((path mindmapper-view--active)
        (node (mindmapper-view--node-at-path mindmapper-view--active)))
    (if (and node
             (mindmapper-node-children node)
             (not (mindmapper--code-block-language
                   (mindmapper-node-label node))))
        (if (gethash path mindmapper--collapsed)
            (let ((candidate (copy-hash-table mindmapper--collapsed)))
              (remhash path candidate)
              (if (>= (mindmapper-view--visible-count candidate nil)
                      mindmapper-view-max-expanded-nodes)
                  (message "Expansion limit reached (%d visible nodes)"
                           mindmapper-view-max-expanded-nodes)
                (setq mindmapper--collapsed candidate
                      mindmapper-view--focus-canonical nil)
                (mindmapper-view--redraw path)))
          (puthash path t mindmapper--collapsed)
          (setq mindmapper-view--focus-canonical nil)
          (mindmapper-view--redraw path))
      (message "Leaf or code-block node: nothing to fold"))))

(defun mindmapper-view-expand-all ()
  "Expand every folded branch when the complete result is below the limit.
Refuse and leave the view unchanged when expansion would show the limit
or more visible nodes."
  (interactive)
  (let ((candidate (make-hash-table :test 'equal)))
    (if (>= (mindmapper-view--visible-count candidate nil)
            mindmapper-view-max-expanded-nodes)
        (message "Expansion limit reached (%d visible nodes)"
                 mindmapper-view-max-expanded-nodes)
      (setq mindmapper--collapsed candidate
            mindmapper-view--focus-canonical nil)
      (mindmapper-view--redraw mindmapper-view--active))))

(defun mindmapper-view-expand-subtree ()
  "Expand the active node and its descendants when the result is below the limit.
Refuse and leave the view unchanged when expansion would show the limit
or more visible nodes."
  (interactive)
  (let* ((path (mindmapper-view--active-path))
         (node (ignore-errors (mindmapper--node-at path))))
    (unless node
      (user-error "Point is not on a node"))
    (if (>= (mindmapper-view--visible-count mindmapper--collapsed nil path)
            mindmapper-view-max-expanded-nodes)
        (message "Expansion limit reached (%d visible nodes)"
                 mindmapper-view-max-expanded-nodes)
      (let* ((before (hash-table-count mindmapper--collapsed))
             (candidate (copy-hash-table mindmapper--collapsed)))
        (dolist (p (mindmapper--subtree-paths node path))
          (remhash p candidate))
        (let ((removed (- before (hash-table-count candidate))))
          (setq mindmapper--collapsed candidate
                mindmapper-view--focus-canonical nil)
          (mindmapper-view--redraw path)
          (mindmapper-view--goto-path path)
          (message "Expanded %d branch%s under \"%s\""
                   removed
                   (if (= removed 1) "" "es")
                   (mindmapper-node-label node)))))))

(defun mindmapper-view-fold-all ()
  "Fold every branch below the root.
Keep the active first-level branch visible when possible."
  (interactive)
  (let* ((scope (mindmapper-view--scope-root))
         (node (ignore-errors (mindmapper--node-at scope)))
         (active mindmapper-view--active))
    (clrhash mindmapper--collapsed)
    (when node
      (mindmapper--collapse-branches node scope))
    (setq mindmapper-view--focus-canonical nil)
    (let ((path (cond
                 ((null active) scope)
                 ((not (mindmapper-view--in-scope-p active)) scope)
                 ((<= (length active) (1+ (length scope))) active)
                 (t (append scope (list (nth (length scope) active)))))))
      (mindmapper-view--redraw path))))

(defun mindmapper-view-toggle-all ()
  "Expand every branch, or fold every branch below the root."
  (interactive)
  (if (> (hash-table-count mindmapper--collapsed) 0)
      (mindmapper-view-expand-all)
    (mindmapper-view-fold-all)))

(defun mindmapper-view-focus ()
  "Fold everything outside the active node's path and children."
  (interactive)
  (mindmapper--focus-path mindmapper-view--active)
  (setq mindmapper-view--focus-canonical mindmapper-view--active)
  (mindmapper-view--redraw mindmapper-view--active)
  (message "Focused on %s" (mindmapper--breadcrumb mindmapper-view--active)))

(defun mindmapper-view-narrow-to-subtree (&optional path)
  "Show only the subtree rooted at PATH, or at the active node.
With a prefix argument, pick the subtree root with completion."
  (interactive
   (list (when current-prefix-arg
           (let ((entry (mindmapper-view--read-node-jump)))
             (and entry (append (cdr entry) nil))))))
  (let ((path (or path (mindmapper-view--active-path))))
    (unless path
      (user-error "Point is not on a node"))
    (unless (ignore-errors (mindmapper--node-at path) t)
      (user-error "Node no longer exists"))
    (if (equal path mindmapper--root-path)
        (progn
          (setq mindmapper-view--narrow-path nil
                mindmapper-view--focus-canonical nil)
          (mindmapper-view--redraw path)
          (mindmapper-view--goto-path path)
          (message "Showing the full map"))
      (setq mindmapper-view--narrow-path (copy-sequence path)
            mindmapper-view--active path
            mindmapper-view--link-view nil
            mindmapper-view--freeform nil
            mindmapper-view--focus-canonical nil)
      (remhash path mindmapper--collapsed)
      (mindmapper-view--redraw path)
      (mindmapper-view--goto-path path)
      (message "Narrowed to %s"
               (mindmapper-node-label (mindmapper--node-at path))))))

(defun mindmapper-view-widen ()
  "Show the whole mind map again, keeping the active node."
  (interactive)
  (if (null mindmapper-view--narrow-path)
      (message "Already showing the full map")
    (let ((path (or mindmapper-view--active
                    (mindmapper-view--scope-root))))
      (setq mindmapper-view--narrow-path nil
            mindmapper-view--focus-canonical nil)
      (mindmapper--expand-ancestors path)
      (setq mindmapper-view--active path)
      (mindmapper-view--redraw path)
      (mindmapper-view--goto-path path)
      (message "Widened to the full map"))))

(defun mindmapper-view-source ()
  "Jump to the active node in the source buffer."
  (interactive)
  (unless (buffer-live-p mindmapper--source)
    (user-error "Source buffer is gone"))
  (let ((labels (mindmapper--path-labels mindmapper-view--active)))
    (switch-to-buffer mindmapper--source)
    (mindmapper--source-goto-node labels)))

(defun mindmapper-view--code-text (node path)
  "Return the code body text for code block NODE at PATH."
  (let* ((entry (mindmapper--code-block-at path))
         (stored (and entry (plist-get entry :text))))
    (if (and stored (not (string-empty-p (string-trim stored))))
        (string-trim-right stored "\n")
      (mapconcat (lambda (child)
                   (mindmapper--code-line-text
                    (mindmapper-node-label child)))
                 (mindmapper-node-children node)
                 "\n"))))

(defun mindmapper-view-copy-node (&optional include-detail)
  "Copy the active node's text to the kill ring.
For a code block node, copy just its code body instead of its label.
With prefix argument INCLUDE-DETAIL, append the node's stored detail
text on a new line when it has one."
  (interactive "P")
  (let* ((path (mindmapper-view--active-path))
         (node (and path (ignore-errors (mindmapper--node-at path)))))
    (unless node
      (user-error "Point is not on a node"))
    (let* ((label (mindmapper-node-label node))
           (labels (mindmapper--path-labels path))
           (code-p (mindmapper--code-block-language label))
           (base (if code-p
                     (let ((code (mindmapper-view--code-text node path)))
                       (if (string-empty-p code) label code))
                   label))
           (detail (and include-detail
                        mindmapper--details
                        (gethash labels mindmapper--details)))
           (detail (and detail
                        (not (string-empty-p (string-trim detail)))
                        (string-trim detail)))
           (text (if detail (concat base "\n" detail) base)))
      (kill-new text)
      (message "%s"
               (cond
                ((and code-p detail) "Copied code and detail")
                (code-p "Copied code")
                (detail "Copied node text and detail")
                (t "Copied node text"))))))

(defun mindmapper-view--tree-delete-path (path)
  "Remove PATH's node from the current layout tree and return its parent path."
  (let* ((parent-path (butlast path))
         (index (car (last path)))
         (parent (mindmapper--node-at parent-path))
         (children (mindmapper-node-children parent)))
    (setf (mindmapper-node-children parent)
          (append (cl-subseq children 0 index)
                  (nthcdr (1+ index) children)))
    parent-path))

(defun mindmapper-view--refresh-other-views ()
  "Refresh other horizontal views sharing this view's source.
Large maps skip this: reparsing them for every edit is too costly."
  (unless (mindmapper--large-map-p)
    (let ((source mindmapper--source)
          (self (current-buffer)))
      (dolist (buffer (buffer-list))
        (with-current-buffer buffer
          (when (and (derived-mode-p 'mindmapper-view-mode)
                     (eq mindmapper--source source)
                     (not (eq buffer self)))
            (mindmapper-view-refresh)))))))

(defun mindmapper-view--after-insert (labels)
  "Refresh views and focus the newly inserted node at LABELS."
  (mindmapper--jump-cache-note-change)
  (mindmapper-view--refresh-other-views)
  (mindmapper-view--focus-inserted labels))

(defun mindmapper-view--focus-inserted (labels)
  "Refresh the view if needed and focus the node at LABELS."
  (let ((path (ignore-errors (mindmapper--path-for-labels labels))))
    (unless path
      (mindmapper-view-refresh)
      (setq path (ignore-errors (mindmapper--path-for-labels labels))))
    (when path
      (mindmapper--expand-ancestors path)
      (mindmapper-view--redraw path)
      (mindmapper-view--goto-path path))))

(defun mindmapper-view--active-path ()
  "Return the active path, preferring the node at point."
  (or (mindmapper-view--path-at-point)
      mindmapper-view--active))

(defun mindmapper-view--remap-marks (old-labels new-labels)
  "Move marks under label prefix OLD-LABELS to NEW-LABELS."
  (when mindmapper--marked
    (let (entries)
      (maphash (lambda (labels _value)
                 (when (mindmapper--path-prefix-p old-labels labels)
                   (push labels entries)))
               mindmapper--marked)
      (dolist (labels entries)
        (let ((moved (append new-labels
                             (nthcdr (length old-labels) labels))))
          (remhash labels mindmapper--marked)
          (puthash moved t mindmapper--marked))))))

(defun mindmapper-view-toggle-mark ()
  "Mark or unmark the active node and its subtree.
In both cases, move point to the next sibling if one exists."
  (interactive)
  (let ((path (mindmapper-view--active-path)))
    (when (equal path (mindmapper-view--scope-root))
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
               (length paths))
      (let* ((next (mindmapper-view--sibling-path path 1))
             (focus (if (and next
                             (or (not mindmapper-view--freeform)
                                 (gethash next mindmapper--marked)))
                        next
                      path)))
        (mindmapper-view--redraw focus)))))

(defun mindmapper-view-toggle-freeform ()
  "Toggle a view containing only the marked subtrees."
  (interactive)
  (if mindmapper-view--freeform
      (progn
        (setq mindmapper-view--freeform nil)
        (mindmapper-view--redraw mindmapper-view--active)
        (message "Freeform view off"))
    (let ((marked (mindmapper-view--scoped-marked-paths)))
      (unless marked
        (user-error "Mark at least one node in this subtree first"))
      (setq mindmapper-view--freeform t)
      (mindmapper-view--redraw mindmapper-view--active)
      (message "Freeform view: %d marked subtree(s)" (length marked)))))

(defun mindmapper-view-rename-node (label)
  "Rename the active node to LABEL."
  (interactive
   (let* ((path (mindmapper-view--active-path))
          (node (and path (ignore-errors (mindmapper--node-at path)))))
     (unless node
       (user-error "Point is not on a node"))
     (list (read-string "Rename node: " (mindmapper-node-label node)))))
  (mindmapper-view--ensure-source-current)
  (setq label (mindmapper--clean-label label))
  (when (string-empty-p label)
    (user-error "A node needs a label"))
  (let* ((path (mindmapper-view--active-path))
         (old-labels (mindmapper--path-labels path))
         (new-labels (let ((mindmapper--edit-occurrences
                            (mindmapper--path-occurrences path)))
                       (mindmapper--rename-node label))))
    (mindmapper-view--remap-marks old-labels new-labels)
    (mindmapper-view-refresh)
    (let ((path (ignore-errors (mindmapper--path-for-labels new-labels))))
      (when path
        (mindmapper--expand-ancestors path)
        (mindmapper-view--redraw path)
        (mindmapper-view--goto-path path)))
    (message "Renamed to \"%s\"" (car (last new-labels)))))

(defun mindmapper-view--target-paths ()
  "Return paths to delete: all marked roots, or the active node."
  (let ((marked (mindmapper--marked-paths)))
    (if marked
        marked
      (let ((path (mindmapper-view--active-path)))
        (when (equal path (mindmapper-view--scope-root))
          (user-error "Cannot delete the root node"))
        (list path)))))

(defun mindmapper-view--undeleted-sibling (path deleted direction)
  "Return PATH's nearest sibling in DIRECTION not present in DELETED."
  (let ((candidate (mindmapper-view--sibling-path path direction)))
    (while (and candidate (member candidate deleted))
      (setq candidate (mindmapper-view--sibling-path candidate direction)))
    candidate))

(defun mindmapper-view--focus-after-delete (paths)
  "Return label path to focus after deleting PATHS.
Prefer the next undeleted sibling of the last deleted node, then the
previous undeleted sibling of the first, then the parent."
  (let* ((sorted (sort (copy-sequence paths) #'mindmapper-view--path-lessp))
         (first (car sorted))
         (last (car (last sorted)))
         (next (mindmapper-view--undeleted-sibling last paths 1))
         (previous (mindmapper-view--undeleted-sibling first paths -1)))
    (mindmapper--path-labels
     (cond
      (next next)
      (previous previous)
      (t (or (butlast first) mindmapper--root-path))))))

(defun mindmapper-view-delete-node ()
  "Delete the active node, or every marked subtree."
  (interactive)
  (mindmapper-view--ensure-source-current)
  (let* ((paths (mindmapper-view--target-paths))
         (labels-list (mapcar #'mindmapper--path-labels paths))
         (path-info (cl-loop for path in paths
                             collect (list path
                                           (mindmapper--path-labels path)
                                           (mindmapper--path-occurrences path))))
         (count (cl-loop for path in paths
                         sum (mindmapper-count-nodes (mindmapper--node-at path))))
         (focus-labels (mindmapper-view--focus-after-delete paths)))
    (when (or (not mindmapper-delete-confirm)
              (y-or-n-p
               (format "Delete %d node(s) in %d subtree(s)? "
                       count (length paths))))
      (let ((source (mindmapper--live-source)))
        (unless source
          (user-error "Source buffer is gone"))
        (let ((mindmapper--inhibit-refresh t))
          (with-current-buffer source (save-excursion
            (when (buffer-modified-p)
              (user-error "Source buffer has unsaved changes; save it first"))
            (mindmapper--sync-source-buffer source)
            (let (records)
            (dolist (info path-info)
              (let* ((labels (nth 1 info))
                     (mindmapper--edit-occurrences (nth 2 info)))
                (mindmapper--source-goto-node labels)
                (push (list (line-beginning-position)
                            (mindmapper--source-subtree-end))
                      records)))
            (dolist (record (sort records (lambda (a b) (> (car a) (car b)))))
              (delete-region (car record) (cadr record))))
            (mindmapper--save-source-buffer source)))))
        (dolist (labels labels-list)
          (mindmapper--remove-details labels)
          (mindmapper--remove-tags labels)
          (mindmapper--remove-links labels)
          (mindmapper--remove-bookmarks labels)
          (mindmapper--remove-todo labels))
        (setq mindmapper--marked nil)
        (dolist (path (sort (copy-sequence paths)
                            (lambda (a b)
                              (if (= (length a) (length b))
                                  (mindmapper-view--path-lessp b a)
                                (> (length a) (length b))))))
          (mindmapper-view--tree-delete-path path))
        (mindmapper--jump-cache-note-change)
        (mindmapper-view--refresh-other-views)
        (let ((focus (or (ignore-errors
                           (mindmapper--path-for-labels focus-labels))
                         mindmapper--root-path)))
          (setq mindmapper-view--focus-canonical nil)
          (mindmapper--expand-ancestors focus)
          (mindmapper-view--redraw focus)
          (mindmapper-view--goto-path focus))
        (message "Deleted %d node(s)" count))))

(defun mindmapper-view-move-marked-nodes ()
  "Move marked subtrees, or the active subtree, under a chosen node."
  (interactive)
  (mindmapper-view--ensure-source-current)
  (let* ((marked (mindmapper-view--scoped-marked-paths))
         (moving (or marked
                     (let ((path (mindmapper-view--active-path)))
                       (when (equal path (mindmapper-view--scope-root))
                         (user-error "Cannot move the root node"))
                       (list path))))
         (candidates
          (cl-remove-if
           (lambda (entry)
             (let ((path (append (cdr entry) nil)))
               (or (not (mindmapper-view--in-scope-p path))
                   (cl-some (lambda (m)
                              (mindmapper--path-prefix-p m path))
                            moving))))
           (mindmapper--node-alist))))
    (unless candidates
      (user-error "No destination node available"))
    (let* ((choice (completing-read "Move to node: " candidates nil t))
           (dest (append (cdr (assoc choice candidates)) nil))
           (dest-labels (mindmapper--path-labels dest)))
      (unless dest
        (user-error "No destination selected"))
      (when (and mindmapper-move-confirm
                 (not (y-or-n-p
                       (format "Move %d subtree(s) under \"%s\"? "
                               (length moving)
                               (mindmapper-node-label
                                (mindmapper--node-at dest))))))
        (user-error "Move cancelled"))
      (let ((node-labels (mapcar #'mindmapper--path-labels moving)))
        (mindmapper--move-nodes-to node-labels dest-labels moving dest))
      (setq mindmapper--marked nil)
      (mindmapper-view-refresh)
      (let ((path (mindmapper--path-for-labels dest-labels)))
        (mindmapper--expand-ancestors path)
        (mindmapper-view--redraw path)
        (mindmapper-view--goto-path path))
      (message "Moved %d subtree(s)" (length moving)))))

(defun mindmapper-view--check-insert-capacity (count)
  "Signal an error if inserting COUNT nodes would reach the node limit."
  (let ((current (cl-loop for node in mindmapper-view--nodes
                          count (mindmapper-view-node-path node))))
    (when (>= (+ current count) mindmapper-view-max-expanded-nodes)
      (user-error "Expansion limit reached (%d visible nodes)"
                  mindmapper-view-max-expanded-nodes))))

(defun mindmapper-view-add-child (label)
  "Add a child labelled LABEL under the active node."
  (interactive
   (progn
     (mindmapper-view--ensure-source-current)
     (mindmapper-view--ensure-point-on-node)
     (list (read-string "New child: "))))
  (mindmapper-view--ensure-source-current)
  (setq label (mindmapper--clean-label label))
  (when (string-empty-p label)
    (user-error "A node needs a label"))
  (mindmapper-view--ensure-point-on-node)
  (let ((path (mindmapper-view--path-at-point)))
    (unless path
      (user-error "Point is not on a node"))
    (mindmapper-view--check-insert-capacity 1)
    (let ((labels (let ((mindmapper--edit-occurrences
                        (mindmapper--path-occurrences path))
                       (mindmapper--inhibit-refresh t))
                    (mindmapper--insert-child-node label))))
      (mindmapper-view--after-insert labels)))
  (message "Added child \"%s\"" label))

(defun mindmapper-view-add-sibling (label)
  "Add a sibling labelled LABEL after the active node."
  (interactive
   (progn
     (mindmapper-view--ensure-source-current)
     (mindmapper-view--ensure-point-on-node)
     (let ((path (or (mindmapper-view--path-at-point)
                     mindmapper-view--active)))
       (unless path
         (user-error "Point is not on a node"))
       (when (= (length path) 1)
         (user-error "Cannot add a sibling to the root node")))
     (list (read-string "New sibling: "))))
  (mindmapper-view--ensure-source-current)
  (setq label (mindmapper--clean-label label))
  (when (string-empty-p label)
    (user-error "A node needs a label"))
  (mindmapper-view--ensure-point-on-node)
  (let ((path (mindmapper-view--path-at-point)))
    (unless path
      (user-error "Point is not on a node"))
    (mindmapper-view--check-insert-capacity 1)
    (let ((labels (let ((mindmapper--edit-occurrences
                        (mindmapper--path-occurrences path))
                       (mindmapper--inhibit-refresh t))
                    (mindmapper--insert-sibling-node label))))
      (mindmapper-view--after-insert labels)))
  (message "Added sibling \"%s\"" label))

(defconst mindmapper-view--list-item-regexp
  (concat
   "\\`\\([ \t]*\\)"
   "\\(?:"
   "\\(?:[-*+–—−]\\|"
   "\\(?:[0-9]+\\(?:\\.[0-9]+\\)*[.):]\\|([0-9]+)\\|"
   "[A-Za-z][.):]\\|([A-Za-z])\\|"
   "[ivxlcdmIVXLCDM]+[.):]\\|"
   "\\[[ xX]\\]\\)\\)\\s-+"
   "\\|"
   "\\(?:[◦•‣▪▫▸▹▷►▻➢➣➤➔➜➡→⇒●○◎◉◆◇◈■□▣▤▥▦▧▨▩★☆✓✔✗✘☐☑·∙⦁⦿①-⑳❶-❿]\\)\\s-*"
   "\\)"
   "\\(?:\\[[ xX]\\]\\|☐\\|☑\\)?\\s-*"
   "\\(.+\\)\\'")
  "Regexp matching a pasted list item line.
Group 1 is the indentation and group 2 is the item text after the
bullet, number or checkbox marker.")

(defun mindmapper-view--parse-pasted-list (text)
  "Parse pasted TEXT as a bulleted list and return mind map nodes.
Bullet glyphs, dashes, numbered/lettered items and checkboxes are
stripped.  Indentation defines nesting.  Return nil when TEXT is not
a list."
  (let ((lines (split-string
                (replace-regexp-in-string "\t" "  " (or text ""))
                "\n"))
        (entries nil)
        (saw-item nil)
        (invalid nil))
    (dolist (line lines)
      (cond
       ((string-match-p "\\`\\s-*\\'" line))
       ((string-match mindmapper-view--list-item-regexp line)
        (let ((indent (length (match-string 1 line)))
              (label (mindmapper--clean-label (match-string 2 line))))
          (unless (string-empty-p label)
            (setq saw-item t)
            (push (cons indent label) entries))))
       (saw-item
        ;; Continuation line of the previous item (for wrapped bullets).
        (let ((tail (mindmapper--clean-label line)))
          (unless (string-empty-p tail)
            (setcdr (car entries)
                    (concat (cdr (car entries)) " " tail)))))
       (t
        (setq invalid t))))
    (when (and saw-item (not invalid))
      (mindmapper--entries-to-tree (nreverse entries)))))

(defun mindmapper-view-yank (&optional _arg)
  "Paste clipboard list items as child nodes of the node at point.
Bulleted and numbered lists are normalized: markers and indentation
are removed and nested items become nested subnodes.  Non-list
clipboard text is rejected with a message."
  (interactive "P")
  (mindmapper-view--ensure-source-current)
  (let ((text (and kill-ring (current-kill 0))))
    (when (or (null text) (string-empty-p text))
      (user-error "Kill ring is empty"))
    (mindmapper-view--ensure-point-on-node)
    (let ((path (or (mindmapper-view--path-at-point)
                    mindmapper-view--active)))
      (unless path
        (user-error "Point is not on a node"))
      (let ((nodes (mindmapper-view--parse-pasted-list
                    (substring-no-properties text))))
        (unless nodes
          (user-error "Clipboard does not contain a bulleted list"))
        (mindmapper-view--check-insert-capacity
         (mindmapper--count-tree nodes))
        (let* ((parent-labels (mindmapper--path-labels path))
               (parent-node (mindmapper--node-at path))
               (first-index (length (mindmapper-node-children parent-node)))
               (count (let ((mindmapper--edit-occurrences
                            (mindmapper--path-occurrences path))
                           (mindmapper--inhibit-refresh t))
                        (mindmapper--insert-node-tree
                         parent-labels nodes nil nil t))))
          (mindmapper--jump-cache-note-change)
          (mindmapper-view--refresh-other-views)
          (mindmapper-view-refresh)
          (let ((focus (append path (list first-index))))
            (when (ignore-errors (mindmapper--node-at focus) t)
              (mindmapper--expand-ancestors focus)
              (setq mindmapper-view--focus-canonical nil)
              (mindmapper-view--redraw focus)
              (mindmapper-view--goto-path focus)))
          (message "Pasted %d node(s) under \"%s\""
                   count (mindmapper-node-label parent-node)))))))

(defalias 'mindmapper-view-paste-list #'mindmapper-view-yank
  "Paste clipboard list items as child nodes.")

(defun mindmapper-view-link-node (arg)
  "Link the active node to another node.
With a prefix argument keep prompting; RET with an empty input finishes.
Links are undirected and stored as node ID links in the map metadata."
  (interactive "P")
  (mindmapper-view--ensure-source-current)
  (let* ((source (mindmapper-view--active-path))
         (source-labels (mindmapper--path-labels source))
         (source-occ (mindmapper--path-occurrences source))
         (targets nil)
         (done nil))
    (while (not done)
      (let ((entry (mindmapper-view--read-node-jump
                    arg
                    (if arg
                        "Link to node (t: tags; RET finishes): "
                      "Link to node (t: tags): "))))
        (cond
         ((null entry)
          (setq done t))
         (t
          (let ((path (append (cdr entry) nil)))
            (cond
             ((equal path source)
              (message "Cannot link a node to itself"))
             ((member path targets)
              (message "Already selected"))
             (t
              (push path targets)))
            (unless arg
              (setq done t)))))))
    (if (null targets)
        (message "No node selected")
      (dolist (path targets)
        (let ((labels (mindmapper--path-labels path)))
          (setq mindmapper--links
                (mindmapper--add-link
                 mindmapper--file source-labels labels
                 source-occ (mindmapper--path-occurrences path)))))
      (mindmapper-view--redraw source)
      (message "Linked %d node(s)" (length targets)))))

(defun mindmapper-view-quit ()
  "Leave the link graph if one is shown, otherwise quit the window."
  (interactive)
  (if mindmapper-view--link-view
      (mindmapper-view-toggle-links)
    (quit-window)))

(defun mindmapper-view--link-jump (path)
  "Leave the link graph and focus PATH in the full map."
  (setq mindmapper-view--link-view nil)
  (mindmapper--focus-path path)
  (setq mindmapper-view--focus-canonical path)
  (mindmapper-view--redraw path)
  (mindmapper-view--goto-path path)
  (mindmapper--nav-record path))

(defun mindmapper-view-ret ()
  "Jump to the selected link node, or to the source buffer.
In the link graph RET selects the active node and returns to the full
map focused on it; elsewhere RET keeps its source-buffer meaning."
  (interactive)
  (if mindmapper-view--link-view
      (mindmapper-view--link-jump (mindmapper-view--active-path))
    (mindmapper-view-source)))

(defun mindmapper-view-toggle-links ()
  "Show only the active node and its linked nodes, or return to the full map.
Moving to a linked node leaves the link graph and focuses that node in
the full map."
  (interactive)
  (let ((path (mindmapper-view--active-path)))
    (if mindmapper-view--link-view
        (progn
          (setq mindmapper-view--link-view nil)
          (mindmapper-view--redraw path)
          (mindmapper-view--goto-path path)
          (message "Link graph off"))
      (let* ((labels (mindmapper--path-labels path))
             (links (mindmapper--node-links labels)))
        (cond
         ((null links)
          (message "This node has no links; press / to add one"))
         ((= 1 (length links))
          (let ((other (ignore-errors
                         (mindmapper--path-for-labels (car links)))))
            (if other
                (progn
                  (mindmapper-view--link-jump other)
                  (message "Jumped to the linked node"))
              (message "The linked node no longer exists"))))
         (t
          (setq mindmapper-view--link-view path)
          (mindmapper-view--redraw path)
          (mindmapper-view--goto-path path)
          (message "Link graph: %d node(s)" (1+ (length links)))))))))

(defun mindmapper-view-tag-node ()
  "Tag the active view node without leaving the horizontal view.
Prefix arguments are handled exactly like `mindmapper-tag-node':
`C-u' removes selected tags and `C-u C-u' removes every tag."
  (interactive)
  (mindmapper-view--ensure-source-current)
  (let ((buffer (current-buffer))
        (window (selected-window))
        (path (mindmapper-view--active-path))
        (inhibit-read-only t))
    (unwind-protect
        (let ((mindmapper--edit-occurrences
               (mindmapper--path-occurrences path)))
          (call-interactively #'mindmapper-tag-node))
      (when (buffer-live-p buffer)
        (unless (eq buffer (current-buffer))
          (set-buffer buffer))
        (when (and (window-live-p window)
                   (not (eq window (selected-window))))
          (select-window window))))))

(defun mindmapper-view-bookmark-node ()
  "Toggle a bookmark on the active view node."
  (interactive)
  (mindmapper-view--ensure-source-current)
  (let* ((path (or (mindmapper-view--path-at-point)
                   mindmapper-view--active))
         (labels (mindmapper--path-labels path))
         (entry (gethash labels mindmapper--bookmarks))
         (bookmarked (and entry
                          (equal (mindmapper--bookmark-path labels entry)
                                 path))))
    (unless mindmapper--bookmarks
      (setq-local mindmapper--bookmarks (make-hash-table :test 'equal)))
    (let ((mindmapper--edit-occurrences
           (mindmapper--path-occurrences path)))
      (if bookmarked
          (progn
            (remhash labels mindmapper--bookmarks)
            (mindmapper--remove-bookmark mindmapper--file labels)
            (setf (mindmapper-node-bookmark (mindmapper--node-at path)) nil)
            (message "Removed bookmark from \"%s\"" (car (last labels))))
        (let ((key-labels (mindmapper--bookmark-labels-with-path labels path)))
          (remhash labels mindmapper--bookmarks)
          (puthash key-labels path mindmapper--bookmarks)
          (mindmapper--add-bookmark mindmapper--file key-labels)
          (setf (mindmapper-node-bookmark (mindmapper--node-at path)) t))
        (message "Bookmarked \"%s\"" (car (last labels)))))
    (mindmapper-view--redraw path)))

(defun mindmapper-view-todo-toggle ()
  "Cycle the active node's state: none -> TODO -> DONE -> none."
  (interactive)
  (mindmapper-view--ensure-source-current)
  (let* ((path (or (mindmapper-view--path-at-point) mindmapper-view--active))
         (labels (mindmapper--path-labels path))
         (current (and mindmapper--todo
                       (gethash labels mindmapper--todo)))
         (next (cond ((null current) "TODO")
                     ((equal current "TODO") "DONE")
                     (t nil)))
         (old-node (cl-find path mindmapper-view--nodes
                            :key #'mindmapper-view-node-path
                            :test #'equal))
         (old-lines (gethash path mindmapper-view--line-ranges))
         (line-index (and old-lines
                          (cl-position-if
                           (lambda (range)
                             (and (<= (car range) (point))
                                  (<= (point) (cdr range))))
                           old-lines)))
         (column (and line-index
                      (- (point) (car (nth line-index old-lines)))))
         (on-label-line
          (and old-node line-index
               (= line-index
                  (mindmapper-view-node-label-start old-node))))
         (old-prefix (if current 5 0))
         (new-prefix (if next 5 0))
         (window (get-buffer-window (current-buffer) t))
         (old-start (and window (window-start window)))
         (old-hscroll (and window (window-hscroll window)))
         (old-screen-col
          (and window (- (current-column) old-hscroll)))
         (old-row-offset
          (and old-start
               (- (line-number-at-pos (point))
                  (line-number-at-pos old-start)))))
    (unless mindmapper--todo
      (setq-local mindmapper--todo (make-hash-table :test 'equal)))
    (if next
        (puthash labels next mindmapper--todo)
      (remhash labels mindmapper--todo))
    (let ((mindmapper--edit-occurrences
           (mindmapper--path-occurrences path)))
      (mindmapper--set-todo mindmapper--file labels next))
    (setf (mindmapper-node-todo (mindmapper--node-at path)) next)
    (if old-node
        (progn
          (mindmapper-view--redraw path)
          (let* ((new-lines (gethash path mindmapper-view--line-ranges))
                 (new-range (or (and line-index
                                     (nth line-index new-lines))
                                (car new-lines))))
            (when new-range
              (let ((target-column
                     (if (and on-label-line (>= column old-prefix))
                         (+ column (- new-prefix old-prefix))
                       column)))
                (goto-char
                 (max (car new-range)
                      (min (+ (car new-range) (or target-column 0))
                           (max (car new-range) (1- (cdr new-range)))))))
              (setq mindmapper-view--active path)
              (mindmapper-view--apply-active path)
              (setq header-line-format (mindmapper-view--header))))
          (when (and window (window-live-p window) old-start)
            (let ((start-line (- (line-number-at-pos (point))
                                 old-row-offset)))
              (set-window-hscroll
               window (max 0 (- (current-column) old-screen-col)))
              (save-excursion
                (goto-char (point-min))
                (forward-line (max 0 (1- (max 1 start-line))))
                (set-window-start window (line-beginning-position)))
              (set-window-point window (point)))))
      (mindmapper--refresh-view path))
    (message "%s"
             (if next
                 (format "%s \"%s\"" next (car (last labels)))
               (format "Cleared TODO on \"%s\"" (car (last labels)))))))

(defun mindmapper-view-bookmark-jump (&optional arg)
  "Jump to a bookmarked node.
With prefix ARG, restrict candidates to the active node's subtree."
  (interactive "P")
  (mindmapper--nav-note-current)
  (let* ((scope (if arg mindmapper-view--active
                  mindmapper-view--narrow-path))
         (entries (mindmapper--bookmarked-candidates scope t)))
    (unless entries
      (user-error "%s"
                  (if scope
                      "No bookmarks in this subtree"
                    "No bookmarks in this map")))
    (let* ((entry (if (= 1 (length entries))
                      (car entries)
                    (let ((choice (completing-read
                                   (if scope
                                       "Bookmark in subtree: "
                                     "Bookmark: ")
                                   (mapcar #'car entries) nil t)))
                      (or (assoc choice entries)
                          (user-error "No such bookmark")))))
           (path (append (cdr entry) nil)))
      (mindmapper--expand-ancestors path)
      (setq mindmapper-view--focus-canonical nil
            mindmapper-view--active path)
      (mindmapper-view--redraw path)
      (mindmapper-view--goto-path path)
      (mindmapper--nav-record path)
      (message "Jumped to %s" (car entry)))))

(defun mindmapper-view-refresh ()
  "Refresh the horizontal view from its source buffer."
  (interactive)
  (unless (buffer-live-p mindmapper--source)
    (user-error "Source buffer is gone"))
  (let* ((annotations (mindmapper--read-view-annotations mindmapper--file))
         (tree (or (and (not (with-current-buffer mindmapper--source
                               (buffer-modified-p)))
                        (plist-get annotations :tree))
                   (with-current-buffer mindmapper--source
                     (save-restriction
                       (widen)
                       (mindmapper-parse-string (buffer-string)))))))
    (setq mindmapper--tree tree
          mindmapper--details (plist-get annotations :details)
          mindmapper--links (plist-get annotations :links)
          mindmapper--tags (plist-get annotations :tags)
          mindmapper--bookmarks (plist-get annotations :bookmarks)
          mindmapper--todo (plist-get annotations :todo)
          mindmapper-view--focus-canonical nil)
    (mindmapper-view--remember-source-state))
  (when (and mindmapper-view--narrow-path
             (not (ignore-errors
                    (mindmapper--node-at mindmapper-view--narrow-path)
                    t)))
    (setq mindmapper-view--narrow-path nil))
  (when (and mindmapper-view--narrow-path
             (not (mindmapper-view--in-scope-p mindmapper-view--active)))
    (setq mindmapper-view--active mindmapper-view--narrow-path))
  (unless (ignore-errors
            (mindmapper--node-at mindmapper-view--active)
            t)
    (setq mindmapper-view--active (mindmapper-view--scope-root)))
  (mindmapper-view--redraw mindmapper-view--active)
  (mindmapper--jump-cache-invalidate))

(defun mindmapper-view--refresh-source-views ()
  "Refresh horizontal views built from the current source buffer."
  (unless mindmapper--inhibit-refresh
    (let ((source (current-buffer)))
    (dolist (buffer (buffer-list))
      (with-current-buffer buffer
        (when (and (derived-mode-p 'mindmapper-view-mode)
                   (eq mindmapper--source source))
          (mindmapper-view-refresh)))))))

;;; Desktop save and restore

(defun mindmapper-view--desktop-save (desktop-dirname)
  "Return the desktop state of the current horizontal view.
DESKTOP-DIRNAME is the directory holding the desktop file."
  (when (and mindmapper--file
             (buffer-live-p mindmapper--source))
    (let ((collapsed nil)
          (marked nil))
      (when (hash-table-p mindmapper--collapsed)
        (maphash (lambda (key _value)
                   (let ((labels (ignore-errors
                                   (mindmapper--path-labels key))))
                     (when labels (push labels collapsed))))
                 mindmapper--collapsed))
      (when (hash-table-p mindmapper--marked)
        (maphash (lambda (key _value)
                   (let ((labels (ignore-errors
                                   (mindmapper--path-labels key))))
                     (when labels (push labels marked))))
                 mindmapper--marked))
      (list :file (desktop-file-name (expand-file-name mindmapper--file)
                                     desktop-dirname)
            :active (ignore-errors
                      (mindmapper--path-labels mindmapper-view--active))
            :active-path (copy-sequence mindmapper-view--active)
            :collapsed (nreverse collapsed)
            :marked (nreverse marked)
            :freeform mindmapper-view--freeform
            :link-view (and mindmapper-view--link-view
                            (ignore-errors
                              (mindmapper--path-labels
                               mindmapper-view--link-view)))
            :narrow (and mindmapper-view--narrow-path
                         (ignore-errors
                           (mindmapper--path-labels
                            mindmapper-view--narrow-path)))
            :detail-view mindmapper-view-detail-view
            :detail-current-only mindmapper-view-detail-current-only
            :nav-history (copy-sequence mindmapper--nav-history)
            :nav-index mindmapper--nav-index))))

(defun mindmapper-view--desktop-restore (_file-name _buffer-name misc)
  "Restore an horizontal view from desktop record MISC.
Return the restored view buffer."
  (let* ((stored (plist-get misc :file))
         (dirname (if (and (boundp 'desktop-dirname) desktop-dirname)
                      desktop-dirname
                    default-directory))
         (path (and stored (expand-file-name stored dirname))))
    (unless (and path (file-readable-p path))
      (user-error "Mind map file is not accessible: %s" stored))
    (let* ((source (find-file-noselect path))
           (view (mindmapper-view source t)))
      (with-current-buffer view
        (when (plist-member misc :detail-view)
          (setq-local mindmapper-view-detail-view
                      (plist-get misc :detail-view)))
        (when (plist-member misc :detail-current-only)
          (setq-local mindmapper-view-detail-current-only
                      (plist-get misc :detail-current-only)))
        (when (plist-member misc :collapsed)
          (setq mindmapper--collapsed (make-hash-table :test 'equal))
          (dolist (labels (plist-get misc :collapsed))
            (let ((saved (ignore-errors
                           (mindmapper--path-for-labels labels))))
              (when (and saved
                         (ignore-errors
                           (mindmapper-node-children
                            (mindmapper--node-at saved))))
                (puthash saved t mindmapper--collapsed)))))
        (setq mindmapper--marked nil)
        (dolist (labels (plist-get misc :marked))
          (let ((saved (ignore-errors
                         (mindmapper--path-for-labels labels))))
            (when saved
              (unless mindmapper--marked
                (setq-local mindmapper--marked
                            (make-hash-table :test 'equal)))
              (puthash saved t mindmapper--marked))))
        (setq mindmapper-view--freeform (and (plist-get misc :freeform) t)
              mindmapper-view--link-view
              (let ((labels (plist-get misc :link-view)))
                (and labels
                     (ignore-errors
                       (mindmapper--path-for-labels labels))))
              mindmapper-view--narrow-path
              (let ((labels (plist-get misc :narrow)))
                (and labels
                     (ignore-errors
                       (mindmapper--path-for-labels labels)))))
        (setq mindmapper--nav-history
              (or (plist-get misc :nav-history) nil)
              mindmapper--nav-index
              (or (plist-get misc :nav-index) -1))
        (let* ((labels (plist-get misc :active))
               (active (or (and labels
                                (ignore-errors
                                  (mindmapper--path-for-labels labels)))
                           (and (plist-get misc :active-path)
                                (ignore-errors
                                  (mindmapper--node-at
                                   (plist-get misc :active-path))
                                  (plist-get misc :active-path)))
                           mindmapper-view--narrow-path
                           mindmapper--root-path)))
          (setq mindmapper-view--active active
                mindmapper-view--focus-canonical nil)
          (mindmapper-view--redraw active)
          (ignore-errors (mindmapper-view--goto-path active))))
      view)))

(add-to-list 'desktop-buffer-mode-handlers
             '(mindmapper-view-mode . mindmapper-view--desktop-restore))

(define-derived-mode mindmapper-view-mode special-mode "Mindmap-View"
  "Major mode for the horizontal tree mind map view.

\\{mindmapper-view-mode-map}"
  (setq-local truncate-lines t)
  ;; The view has its own header line and imenu index; don't let
  ;; which-function-mode take over the mode line or build imenu eagerly.
  (setq-local which-func-mode nil)
  ;; The horizontal index can have tens of thousands of entries.  Keep imenu
  ;; from splitting it into one-letter submenus or truncating paths.
  (setq-local imenu-max-items 1000000)
  (setq-local imenu-max-item-length nil)
  (setq-local desktop-save-buffer #'mindmapper-view--desktop-save)
  (setq-local imenu-create-index-function #'mindmapper-view--imenu-index)
  (when (fboundp 'hl-line-mode)
    (hl-line-mode -1))
  (add-hook 'post-command-hook #'mindmapper-view--sync-from-source-point nil t)
  (add-hook 'post-command-hook #'mindmapper-view--update-overlay nil t)
  (add-hook 'post-command-hook #'mindmapper-view--recenter-view nil t)
  (add-hook 'window-selection-change-functions
            #'mindmapper-view--sync-from-source-point nil t)
  (add-hook 'window-buffer-change-functions
            #'mindmapper-view--sync-from-source-point nil t)
  (add-hook 'kill-buffer-hook #'mindmapper--jump-cache-cancel nil t))

(keymap-set mindmapper-view-mode-map "h" #'mindmapper-view-parent)
(keymap-set mindmapper-view-mode-map "l" #'mindmapper-view-child)
(keymap-set mindmapper-view-mode-map "u" #'mindmapper-view-parent)
(keymap-set mindmapper-view-mode-map "n" #'mindmapper-view-next-node)
(keymap-set mindmapper-view-mode-map "p" #'mindmapper-view-previous-node)
(keymap-set mindmapper-view-mode-map "C-n" #'mindmapper-view-next-sibling-only)
(keymap-set mindmapper-view-mode-map "C-p" #'mindmapper-view-previous-sibling-only)
(keymap-set mindmapper-view-mode-map "C-f" #'mindmapper-view-next-sibling-only)
(keymap-set mindmapper-view-mode-map "C-b" #'mindmapper-view-previous-sibling-only)
(keymap-set mindmapper-view-mode-map "M-n" #'mindmapper-view-nav-forward)
(keymap-set mindmapper-view-mode-map "M-p" #'mindmapper-view-nav-back)
(keymap-set mindmapper-view-mode-map "M-g i" #'mindmapper-view-imenu)
(keymap-set mindmapper-view-mode-map "M-g o" #'ignore)
(keymap-set mindmapper-view-mode-map "j" #'mindmapper-view-next-sibling)
(keymap-set mindmapper-view-mode-map "k" #'mindmapper-view-previous-sibling)
(keymap-set mindmapper-view-mode-map "<left>" #'mindmapper-view-parent)
(keymap-set mindmapper-view-mode-map "<right>" #'mindmapper-view-child)
(keymap-set mindmapper-view-mode-map "<down>" #'mindmapper-view-next-sibling)
(keymap-set mindmapper-view-mode-map "<up>" #'mindmapper-view-previous-sibling)
(keymap-set mindmapper-view-mode-map "g" #'mindmapper-view-root)
(keymap-set mindmapper-view-mode-map "G" #'mindmapper-view-last)
(keymap-set mindmapper-view-mode-map "TAB" #'mindmapper-view-toggle-node)
(keymap-set mindmapper-view-mode-map "SPC" #'mindmapper-view-toggle-node)
(keymap-set mindmapper-view-mode-map "S-TAB" #'mindmapper-view-toggle-all)
(keymap-set mindmapper-view-mode-map "C-c C-a" #'mindmapper-view-expand-all)
(keymap-set mindmapper-view-mode-map "E" #'mindmapper-view-expand-subtree)
(keymap-set mindmapper-view-mode-map "C-c C-f" #'mindmapper-view-fold-all)
(keymap-set mindmapper-view-mode-map "f" #'mindmapper-view-focus)
(keymap-set mindmapper-view-mode-map "s" #'mindmapper-view-narrow-to-subtree)
(keymap-set mindmapper-view-mode-map "S" #'mindmapper-view-widen)
(keymap-set mindmapper-view-mode-map "C-c C-n" #'mindmapper-view-narrow-to-subtree)
(keymap-set mindmapper-view-mode-map "C-c C-w" #'mindmapper-view-widen)
(keymap-set mindmapper-view-mode-map "C" #'mindmapper-view--center)
(keymap-set mindmapper-view-mode-map "e" #'mindmapper-view-rename-node)
(keymap-set mindmapper-view-mode-map "x" #'mindmapper-view-delete-node)
(keymap-set mindmapper-view-mode-map "m" #'mindmapper-view-toggle-mark)
(keymap-set mindmapper-view-mode-map "r" #'mindmapper-view-move-marked-nodes)
(keymap-set mindmapper-view-mode-map "V" #'mindmapper-view-toggle-freeform)
(keymap-set mindmapper-view-mode-map "C-c V" #'mindmapper-view-toggle-detail-current)
(keymap-set mindmapper-view-mode-map "v" #'mindmapper-view-toggle-detail-view)
(keymap-set mindmapper-view-mode-map "d" #'mindmapper-edit-detail)
(keymap-set mindmapper-view-mode-map "y" #'mindmapper-view-copy-node)
(keymap-set mindmapper-view-mode-map "C-y" #'mindmapper-view-yank)
(keymap-set mindmapper-view-mode-map "b" #'mindmapper-view-bookmark-node)
(keymap-set mindmapper-view-mode-map "C-c C-t" #'mindmapper-view-todo-toggle)
(keymap-set mindmapper-view-mode-map "t" #'mindmapper-view-tag-node)
(keymap-set mindmapper-view-mode-map "/" #'mindmapper-view-link-node)
(keymap-set mindmapper-view-mode-map "L" #'mindmapper-view-toggle-links)
(keymap-set mindmapper-view-mode-map "M-g b" #'mindmapper-view-bookmark-jump)
(keymap-set mindmapper-view-mode-map "a" #'mindmapper-view-add-sibling)
(keymap-set mindmapper-view-mode-map "c" #'mindmapper-view-add-child)
(keymap-set mindmapper-view-mode-map "M-RET" #'mindmapper-view-add-sibling)
(keymap-set mindmapper-view-mode-map "RET" #'mindmapper-view-ret)
(keymap-set mindmapper-view-mode-map "o" #'mindmapper-show-detail)
(keymap-set mindmapper-view-mode-map "q" #'mindmapper-view-quit)

(defun mindmapper-view--nav-goto ()
  "Jump to the current navigation-history entry."
  (let ((labels (nth mindmapper--nav-index mindmapper--nav-history)))
    (unless labels
      (user-error "No navigation entry"))
    (let ((path (ignore-errors (mindmapper--path-for-labels labels))))
      (unless path
        (user-error "Navigation target no longer exists"))
      (mindmapper--expand-ancestors path)
      (setq mindmapper-view--focus-canonical nil
            mindmapper-view--active path)
      (let ((mindmapper--nav-suppress t))
        (mindmapper-view--redraw path)
        (mindmapper-view--goto-path path)))))

(defun mindmapper-view-nav-forward ()
  "Go forward in horizontal navigation history."
  (interactive)
  (unless (< mindmapper--nav-index (1- (length mindmapper--nav-history)))
    (user-error "No next jump"))
  (setq mindmapper--nav-index (1+ mindmapper--nav-index))
  (mindmapper-view--nav-goto))

(defun mindmapper-view-nav-back ()
  "Go back in horizontal navigation history."
  (interactive)
  (unless (> mindmapper--nav-index 0)
    (user-error "No previous jump"))
  (setq mindmapper--nav-index (1- mindmapper--nav-index))
  (mindmapper-view--nav-goto))

(defun mindmapper-view--imenu-index ()
  "Return imenu entries for the visible view nodes."
  (when (hash-table-p mindmapper-view--ranges)
    (let (entries)
      (maphash (lambda (path range)
                 (push (cons (mindmapper--breadcrumb-reverse path) (car range))
                       entries))
               mindmapper-view--ranges)
      (nreverse entries))))

(defun mindmapper-view--jump-candidates ()
  "Return jump candidates within the narrowed subtree, or nil for all nodes."
  (when mindmapper-view--narrow-path
    (let ((scope mindmapper-view--narrow-path))
      (cl-remove-if-not
       (lambda (entry)
         (mindmapper--path-prefix-p scope (append (cdr entry) nil)))
       (mindmapper--jump-index)))))

(defun mindmapper-view--read-node-jump (&optional allow-empty prompt)
  "Prompt for a node, restricted to the current narrow scope when set.
PROMPT overrides the default completion prompt."
  (mindmapper--read-node-jump (mindmapper-view--jump-candidates)
                              allow-empty prompt))

(defun mindmapper-view-imenu ()
  "Jump to a node chosen by its path, with standard tag filtering.
Completion shows nodes from the node up to the root.  Type `t:' to pick
tags and narrow the node list."
  (interactive)
  (mindmapper--nav-note-current)
  (let* ((entry (mindmapper-view--read-node-jump))
         (path (append (cdr entry) nil)))
    (mindmapper--expand-ancestors path)
    (setq mindmapper-view--focus-canonical nil
          mindmapper-view--active path)
    (mindmapper-view--redraw path)
    (mindmapper-view--goto-path path)
    (mindmapper--nav-record path)
    (message "Jumped to %s" (car entry))))

;;;###autoload
(defun mindmapper-view (&optional source no-display)
  "Open a horizontal view for SOURCE or the current map.
When NO-DISPLAY is non-nil, create and return the view buffer without
selecting a window for it."
  (interactive)
  (let* ((source (or source
                     (and (buffer-file-name) (current-buffer))
                     (find-file-noselect
                      (read-file-name "Mind map: " nil nil t))))
         (file (buffer-file-name source))
         (_save (mindmapper-view--maybe-save-source source))
         (annotations (mindmapper--read-view-annotations file))
         (org-path (with-current-buffer source (save-excursion
                     (mindmapper--org-point-path))))
         (source-point (with-current-buffer source (save-excursion (point)))))
    (unless file
      (user-error "The mind map is not visiting a file"))
    (let ((buffer (get-buffer-create
                   (format "*Mindmap View: %s*" (buffer-name source)))))
      (with-current-buffer buffer
        (unless (derived-mode-p 'mindmapper-view-mode)
          (mindmapper-view-mode)
          (setq mindmapper--nav-history nil
                mindmapper--nav-index -1
                mindmapper--nav-suppress nil))
        (setq mindmapper--source source
              mindmapper--file file
              mindmapper--tree
              (or (and (not (with-current-buffer source (save-excursion
                              (buffer-modified-p))))
                       (plist-get annotations :tree))
                  (with-current-buffer source (save-excursion
                    (save-restriction
                      (widen)
                      (mindmapper-parse-string (buffer-string))))))
              mindmapper--details (plist-get annotations :details)
              mindmapper--links (plist-get annotations :links)
              mindmapper--tags (plist-get annotations :tags)
              mindmapper--bookmarks (plist-get annotations :bookmarks)
              mindmapper--todo (plist-get annotations :todo)
              mindmapper-view--focus-canonical nil
              mindmapper-view--last-source-point source-point
              mindmapper-view--last-source-path org-path
              mindmapper-view--active (or org-path
                                         mindmapper-view--active
                                         '(root)))
        (mindmapper-view--remember-source-state)
        (let ((focus (if (and org-path
                              (ignore-errors (mindmapper--node-at org-path) t))
                         org-path
                       mindmapper--root-path)))
          (setq mindmapper--collapsed (make-hash-table :test 'equal))
          (mindmapper--focus-path focus)
          (setq mindmapper-view--focus-canonical focus))
        (mindmapper-view--redraw mindmapper-view--active)
        (mindmapper--jump-cache-schedule)
        (when (< mindmapper--nav-index 0)
          (mindmapper--nav-record mindmapper-view--active)))
      (with-current-buffer source (save-excursion
        (add-hook 'after-save-hook #'mindmapper-view--refresh-source-views nil t)
        (add-hook 'after-revert-hook #'mindmapper-view--refresh-source-views nil t)))
      (unless no-display
        (switch-to-buffer buffer)
        ;; The first draw happens before the buffer is displayed; recenter
        ;; it now that its window size is known.
        (with-current-buffer buffer
          (mindmapper-view--recenter-view)))
      buffer)))

(provide 'mindmapper)
;;; mindmapper.el ends here
