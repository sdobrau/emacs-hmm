;;; emacs-hmm.el --- Browse and fold text mind maps  -*- lexical-binding: t; -*-

;; Author: Serban Dobrau
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1"))
;; Keywords: outlines, tools
;; URL: https://example.invalid/emacs-hmm

;;; Commentary:

;; Mind maps are Org or Markdown heading outlines.  `emacs-hmm-org-mode'
;; and `emacs-hmm-markdown-mode' open the source modes, and visiting a
;; map opens the horizontal view defined in this file.

;;; Code:

(require 'cl-lib)
(require 'imenu)

(defvar emacs-hmm--inhibit-refresh nil
  "When non-nil, save/revert hooks skip refreshing views.")

(defvar emacs-hmm--file)
(defvar emacs-hmm-view--source-file-state)
(defvar emacs-hmm--edit-occurrences)


(defun emacs-hmm--refresh-view (&optional path)
  "Redraw the horizontal view, keeping PATH active when non-nil."
  (when (derived-mode-p 'emacs-hmm-view-mode)
    (emacs-hmm-view--redraw path)
    (when path
      (ignore-errors (emacs-hmm-view--goto-path path)))))

(require 'outline)
(require 'subr-x)

(defgroup emacs-hmm nil
  "Browse and fold text mind maps."
  :group 'tools
  :prefix "emacs-hmm-")

(defcustom emacs-hmm-open-view-on-visit t
  "Whether visiting a mind map file immediately opens its horizontal view.
The source buffer stays available in the background for editing and
saving; set this to nil to visit Org/Markdown files in their source mode
only."
  :type 'boolean
  :group 'emacs-hmm)


(defcustom emacs-hmm-tag-display-limit 30
  "Maximum characters of the inline tag list shown after a node.
When the `#tag` list is longer it is truncated and an ellipsis is
appended.  Set to nil to show every tag."
  :type '(choice (const :tag "No limit" nil) integer)
  :safe (lambda (value) (or (null value) (integerp value))))

(defcustom emacs-hmm-move-confirm t
  "Whether moving marked subtrees asks for confirmation."
  :type 'boolean
  :group 'emacs-hmm)


(defcustom emacs-hmm-large-map-size 4000000
  "Source size in bytes above which expensive view maintenance is skipped.
Large maps are not auto-refreshed in other views.  Nil disables the
check."
  :type '(choice (const :tag "No limit" nil) integer)
  :group 'emacs-hmm)

(defcustom emacs-hmm-save-idle-delay 10
  "Seconds of idle time before saving pending source buffers.
When nil, source buffers are saved immediately instead of after an
idle delay."
  :type '(choice (const :tag "Save immediately" nil) number)
  :group 'emacs-hmm)


(defcustom emacs-hmm-delete-confirm t
  "Whether deleting nodes asks for confirmation.
The deletion edits the mind map file immediately, so confirmation is on
by default."
  :type 'boolean
  :safe #'booleanp)


(defcustom emacs-hmm-code-block-languages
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
  :group 'emacs-hmm)


(defface emacs-hmm-bookmark
  '((t :inherit bold :foreground "dodger blue" :underline t))
  "Face for bookmarked nodes."
  :group 'emacs-hmm)


(defface emacs-hmm-tag
  '((t :inherit font-lock-constant-face))
  "Face for the inline #tag list shown after a node."
  :group 'emacs-hmm)


(defface emacs-hmm-code-block
  '((t :inherit fixed-pitch))
  "Base face for code lines in a rendered code block."
  :group 'emacs-hmm)


;;; Nodes and parsing


(cl-defstruct (emacs-hmm-node (:constructor emacs-hmm-node-create))
  "A single mind map node."
  label children id detail tags links bookmark todo size)

(defun emacs-hmm-node-leaf-p (node)
  "Return non-nil if NODE has no children."
  (null (emacs-hmm-node-children node)))

(defun emacs-hmm--compute-subtree-sizes (tree)
  "Set the cached subtree size on every node in TREE and return it."
  (let ((stack (list tree))
        (order nil))
    (while stack
      (let ((node (pop stack)))
        (push node order)
        (dolist (child (emacs-hmm-node-children node))
          (push child stack))))
    (dolist (node order)
      (setf (emacs-hmm-node-size node)
            (1+ (cl-loop for child in (emacs-hmm-node-children node)
                         sum (or (emacs-hmm-node-size child) 0)))))
    (emacs-hmm-node-size tree)))

(defun emacs-hmm--string-format (string)
  "Return `org', `markdown' or nil for mind map source STRING.
The mode cookie wins; otherwise the first heading line decides, so a
detail line starting with `*' or `#' cannot switch the format."
  (let ((case-fold-search nil))
    (cond
     ((string-match-p "mode:[ \t]*emacs-hmm-org" string) 'org)
     ((string-match-p "mode:[ \t]*emacs-hmm-markdown" string) 'markdown)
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

(defun emacs-hmm--org-string-p (string)
  "Return non-nil when STRING looks like an Org outline."
  (eq (emacs-hmm--string-format string) 'org))

(defun emacs-hmm--markdown-string-p (string)
  "Return non-nil when STRING looks like a Markdown mind map."
  (eq (emacs-hmm--string-format string) 'markdown))

(defun emacs-hmm--org-split-heading (line)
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

(defun emacs-hmm--org-parse-links (value)
  "Extract target IDs from Org link text VALUE."
  (let ((pos 0)
        (result nil))
    (while (string-match
            "\\[\\[id:\\([^][\n]+\\)\\(?:\\[[^]\n]*\\]\\)?\\]\\]"
            value pos)
      (push (match-string 1 value) result)
      (setq pos (match-end 0)))
    (nreverse result)))

(defun emacs-hmm--org-parse-body (lines)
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

(defun emacs-hmm--parse-org-string (string)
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
                          (emacs-hmm--org-parse-body
                           (nreverse current-body))))
               (setf (emacs-hmm-node-detail current)
                     (and detail (not (string-empty-p detail)) detail))
               (setf (emacs-hmm-node-id current)
                     (cdr (assoc "ID" props)))
               (setf (emacs-hmm-node-links current)
                     (emacs-hmm--org-parse-links
                      (or (cdr (assoc "LINKS" props)) "")))
               (setf (emacs-hmm-node-bookmark current)
                     (member (downcase (or (cdr (assoc "BOOKMARK" props)) ""))
                             '("t" "true" "yes" "1")))
               (setf (emacs-hmm-node-tags current)
                     (emacs-hmm-node-tags current)))
             (setq current nil
                   current-body nil))))
      (dolist (line lines)
        (setq line-number (1+ line-number))
        (let ((heading (emacs-hmm--org-split-heading line)))
          (if (not heading)
              (when current
                (push line current-body))
            (flush-current)
            (pcase-let* ((`(,level ,title ,tags ,todo) heading)
                         (node (emacs-hmm-node-create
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
                  (setf (emacs-hmm-node-children parent)
                        (append (emacs-hmm-node-children parent)
                                (list node)))))
              (push (cons level node) stack)
              (setq current node
                    current-body nil)))))
      (flush-current))
    (or root (user-error "Empty mind map"))))

(defun emacs-hmm--markdown-split-heading (line)
  "Parse Markdown ATX heading LINE into (LEVEL TITLE), or nil."
  (let ((case-fold-search nil))
    (when (string-match "\\`\\(#+\\)[ \t]+\\(.*\\)\\'" line)
      (let* ((level (length (match-string 1 line)))
             (title (match-string 2 line))
             (title (replace-regexp-in-string
                     "[ \t]+#+[ \t]*\\'" "" title)))
        (list level (string-trim title))))))

(defun emacs-hmm--markdown-update-fence (line fence)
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

(defun emacs-hmm--markdown-unescape-detail (text)
  "Unescape Markdown detail TEXT heading-like lines."
  (mapconcat
   (lambda (line)
     (if (string-match "\\`\\\\\\(#+[ \t].*\\)\\'" line)
         (match-string 1 line)
       line))
   (split-string text "\n")
   "\n"))

(defun emacs-hmm--markdown-parse-body (lines)
  "Parse Markdown metadata comment and body LINES.
Return (PROPERTIES-ALIST . DETAIL-TEXT)."
  (let ((rest (copy-sequence lines))
        (props nil))
    (while (and rest (string-match-p "\\`[ \t]*\\'" (car rest)))
      (pop rest))
    (when (and rest
               (string-match-p "\\`[ \t]*<!--[ \t]*emacs-hmm\\b"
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
                (emacs-hmm--markdown-unescape-detail
                 (mapconcat #'identity rest "\n"))
                "\n")))))

(defun emacs-hmm--parse-markdown-string (string)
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
                          (emacs-hmm--markdown-parse-body
                           (nreverse current-body))))
               (setf (emacs-hmm-node-detail current)
                     (and detail (not (string-empty-p detail)) detail))
               (setf (emacs-hmm-node-id current)
                     (cdr (assoc "ID" props)))
               (setf (emacs-hmm-node-links current)
                     (emacs-hmm--org-parse-links
                      (or (cdr (assoc "LINKS" props)) "")))
               (setf (emacs-hmm-node-bookmark current)
                     (member (downcase (or (cdr (assoc "BOOKMARK" props)) ""))
                             '("t" "true" "yes" "1")))
               (setf (emacs-hmm-node-tags current)
                     (and (cdr (assoc "TAGS" props))
                          (split-string
                           (cdr (assoc "TAGS" props)) "[ \t,]+" t)))
               (let ((value (cdr (assoc "TODO" props))))
                 (setf (emacs-hmm-node-todo current)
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
               (next-fence (emacs-hmm--markdown-update-fence line fence))
               (heading (and (null old-fence) (null next-fence)
                             (emacs-hmm--markdown-split-heading line))))
          (setq fence next-fence)
          (if (not heading)
              (when current
                (push line current-body))
            (flush-current)
            (pcase-let* ((`(,level ,title) heading)
                         (node (emacs-hmm-node-create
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
                  (setf (emacs-hmm-node-children parent)
                        (append (emacs-hmm-node-children parent)
                                (list node)))))
              (push (cons level node) stack)
              (setq current node
                    current-body nil)))))
      (flush-current))
    (or root (user-error "Empty mind map"))))

(defun emacs-hmm-parse-string (string)
  "Parse STRING as an Org or Markdown mind map and return its root node."
  (let ((root
         (cond
          ((emacs-hmm--org-string-p string)
           (emacs-hmm--parse-org-string string))
          ((emacs-hmm--markdown-string-p string)
           (emacs-hmm--parse-markdown-string string))
          (t
           (user-error "Unsupported mind map format; use Org or Markdown")))))
    (when root
      (emacs-hmm--compute-subtree-sizes root))
    root))

(defun emacs-hmm-count-nodes (tree)
  "Return the number of nodes in TREE, including the root."
  (or (emacs-hmm-node-size tree)
      (emacs-hmm--compute-subtree-sizes tree)))

(defun emacs-hmm-parse-file (file)
  "Parse FILE as a mind map and return its root node."
  (with-temp-buffer
    (insert-file-contents file)
    (emacs-hmm-parse-string (buffer-string))))

;;; Org source helpers

(defvar emacs-hmm--source)
(defvar emacs-hmm--tree)

(defvar emacs-hmm--uuid-counter 0)

(defun emacs-hmm--new-uuid ()
  "Return a new random RFC 4122 version 4 UUID string."
  (let ((hex (secure-hash
              'md5
              (format "%s:%s:%s:%s"
                      (random most-positive-fixnum)
                      (float-time)
                      (emacs-pid)
                      (setq emacs-hmm--uuid-counter
                            (1+ emacs-hmm--uuid-counter))))))
    (format "%s-%s-4%s-%x%s-%s"
            (substring hex 0 8)
            (substring hex 8 12)
            (substring hex 13 16)
            (+ 8 (logand (string-to-number (substring hex 16 17) 16) 3))
            (substring hex 17 20)
            (substring hex 20 32))))

(defun emacs-hmm--org-file-p (file)
  "Return non-nil when FILE is an Org-format mind map."
  (and file
       (if (string-match-p "\\.\\(?:md\\|markdown\\)\\'" file)
           nil
         (or (string-match-p "\\.org\\'" file)
             (and (file-readable-p file)
                  (with-temp-buffer
                    (insert-file-contents file nil 0 4096)
                    (emacs-hmm--org-string-p (buffer-string))))))))

(defun emacs-hmm--org-source-p (&optional buffer)
  "Return non-nil when BUFFER or the current buffer is an Org map source."
  (with-current-buffer (or buffer (current-buffer))
    (and buffer-file-name (emacs-hmm--org-file-p buffer-file-name))))

(defun emacs-hmm--markdown-file-p (file)
  "Return non-nil when FILE is a Markdown-format mind map."
  (and file
       (if (string-match-p "\\.org\\'" file)
           nil
         (or (string-match-p "\\.\\(?:md\\|markdown\\)\\'" file)
             (and (file-readable-p file)
                  (with-temp-buffer
                    (insert-file-contents file nil 0 4096)
                    (emacs-hmm--markdown-string-p (buffer-string))))))))

(defun emacs-hmm--markdown-source-p (&optional buffer)
  "Return non-nil when BUFFER or the current buffer is a Markdown source."
  (with-current-buffer (or buffer (current-buffer))
    (and buffer-file-name (emacs-hmm--markdown-file-p buffer-file-name))))

(defun emacs-hmm--structured-file-p (file)
  "Return non-nil when FILE stores map metadata inline."
  (or (emacs-hmm--org-file-p file)
      (emacs-hmm--markdown-file-p file)))

(defun emacs-hmm--structured-source-p (&optional buffer)
  "Return non-nil when BUFFER or current buffer stores metadata inline."
  (or (emacs-hmm--org-source-p buffer)
      (emacs-hmm--markdown-source-p buffer)))

(defun emacs-hmm--org-tag-name (tag)
  "Return TAG normalized for a native Org tag."
  (replace-regexp-in-string "[^[:alnum:]_@#%]" "_" tag))

(defun emacs-hmm--org-links-string (ids)
  "Format link target IDS as dedicated Org link property text."
  (mapconcat (lambda (id) (format "[[id:%s]]" id)) ids " "))

(defun emacs-hmm--org-heading-level-at (pos)
  "Return the Org heading level at POS, or 0."
  (save-excursion
    (goto-char pos)
    (beginning-of-line)
    (let ((case-fold-search nil))
      (if (looking-at "^\\(\\*+\\)[ \t]")
          (length (match-string 1))
        0))))

(defun emacs-hmm--org-subtree-end-at (line-start level)
  "Return the buffer position where the heading at LINE-START ends."
  (save-excursion
    (goto-char line-start)
    (forward-line 1)
    (let ((case-fold-search nil))
      (if (re-search-forward
           (format "^\\*\\{1,%d\\}[ \t]" level) nil t)
          (match-beginning 0)
        (point-max)))))

(defun emacs-hmm--org-goto-heading (labels &optional occurrences)
  "Move point to the heading line for LABELS in the current Org buffer.
Return the position of the heading line start.  OCCURRENCES disambiguates
duplicate sibling labels, defaulting to `emacs-hmm--edit-occurrences'."
  (goto-char (point-min))
  (let ((search-start (point-min))
        (limit (point-max))
        (level 1)
        (target nil)
        (occurrences (or occurrences emacs-hmm--edit-occurrences))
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
                   (parsed (emacs-hmm--org-split-heading line)))
              (when (equal (nth 1 parsed) label)
                (if (= seen wanted)
                    (setq target line-start)
                  (setq seen (1+ seen)))
                (when target
                  (throw 'found t)))))))
      (unless target
        (user-error "Cannot find node %S in the source" label))
      (when (< (1+ label-index) (length labels))
        (let ((subtree-end (emacs-hmm--org-subtree-end-at target level)))
          (setq search-start
                (save-excursion
                  (goto-char target)
                  (forward-line 1)
                  (point))
                limit subtree-end)))
      (setq level (1+ level)
            label-index (1+ label-index)))
    (goto-char target)
    (beginning-of-line)
    (point)))

(defun emacs-hmm--org-heading-body-region (line-start _level)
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

(defun emacs-hmm--org-property-drawer-bounds (line-start)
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

(defun emacs-hmm--org-get-properties-at (line-start)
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

(defun emacs-hmm--org-set-property-at (line-start key value)
  "Set property KEY to VALUE at heading LINE-START.
Remove KEY when VALUE is nil."
  (let* ((key (upcase key))
         (props (emacs-hmm--org-get-properties-at line-start))
         (cell (assoc key props))
         (bounds (emacs-hmm--org-property-drawer-bounds line-start)))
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

(defun emacs-hmm--org-ensure-id-at (line-start)
  "Return heading LINE-START's ID, creating one when missing."
  (let ((id (cdr (assoc "ID" (emacs-hmm--org-get-properties-at line-start)))))
    (unless (and id (not (string-empty-p id)))
      (setq id (emacs-hmm--new-uuid))
      (emacs-hmm--org-set-property-at line-start "ID" id))
    id))

(defun emacs-hmm--org-format-detail (text)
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

(defun emacs-hmm--org-format-heading
    (label level &optional id detail tags links bookmark todo)
  "Return an Org heading string for LABEL at LEVEL with properties."
  (let* ((tag-suffix
          (if tags
              (concat " :"
                      (mapconcat #'emacs-hmm--org-tag-name tags ":")
                      ":")
            ""))
         (props nil))
    (when id (push (cons "ID" id) props))
    (when links
      (push (cons "LINKS" (emacs-hmm--org-links-string links)) props))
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
     (or (emacs-hmm--org-format-detail detail) ""))))

(defun emacs-hmm-view--file-state (file)
  "Return a comparable state tuple for FILE, or nil when unreadable."
  (let ((attrs (and file (file-attributes file))))
    (when attrs
      (list (file-attribute-modification-time attrs)
            (file-attribute-size attrs)
            (file-attribute-inode-number attrs)))))

(defun emacs-hmm-view--remember-source-state ()
  "Record the current on-disk state of this view's source file."
  (setq emacs-hmm-view--source-file-state
        (and emacs-hmm--file
             (file-readable-p emacs-hmm--file)
             (emacs-hmm-view--file-state emacs-hmm--file))))

(defun emacs-hmm--note-source-saved (file)
  "Update source file state in views showing FILE after a save."
  (when file
    (let ((file (expand-file-name file))
          (state (emacs-hmm-view--file-state file)))
      (dolist (buffer (buffer-list))
        (with-current-buffer buffer
          (when (and (derived-mode-p 'emacs-hmm-view-mode)
                     emacs-hmm--file
                     (equal (expand-file-name emacs-hmm--file) file))
            (setq emacs-hmm-view--source-file-state state)))))))

(defvar emacs-hmm--pending-save-buffers nil
  "Source buffers with Emacs-HMM edits waiting for a deferred save.")

(defvar emacs-hmm--save-timer nil
  "Idle timer scheduling `emacs-hmm-save-pending-buffers'.")

(defvar-local emacs-hmm--pending-save-tick nil
  "Modification tick of pending Emacs-HMM edits in this buffer.")

(defun emacs-hmm--pending-save-p (&optional buffer)
  "Return non-nil when BUFFER has pending Emacs-HMM edits to save."
  (let ((buffer (or buffer (current-buffer))))
    (and (buffer-live-p buffer)
         (buffer-modified-p buffer)
         (let ((tick (buffer-local-value 'emacs-hmm--pending-save-tick buffer)))
           (and tick
                (eq tick
                    (with-current-buffer buffer
                      (buffer-chars-modified-tick))))))))

(defun emacs-hmm--source-unsaved-p (&optional buffer)
  "Return non-nil when BUFFER has unsaved changes not pending from Emacs-HMM."
  (let ((buffer (or buffer (current-buffer))))
    (and (buffer-live-p buffer)
         (buffer-modified-p buffer)
         (not (emacs-hmm--pending-save-p buffer)))))

(defun emacs-hmm--cancel-save-timer-if-idle ()
  "Cancel the pending save timer when no buffers are waiting."
  (when (and (timerp emacs-hmm--save-timer)
             (null emacs-hmm--pending-save-buffers))
    (cancel-timer emacs-hmm--save-timer)
    (setq emacs-hmm--save-timer nil)))

(defun emacs-hmm--save-source-now (source)
  "Save SOURCE immediately without refreshing views."
  (when (buffer-live-p source)
    (with-current-buffer source
      (let ((file (buffer-file-name source)))
        (when (buffer-modified-p)
          (let ((emacs-hmm--inhibit-refresh t))
            (save-buffer)))
        (setq-local emacs-hmm--pending-save-tick nil)
        (setq emacs-hmm--pending-save-buffers
              (delq (current-buffer) emacs-hmm--pending-save-buffers))
        (when file
          (emacs-hmm--note-source-saved file))))
    (emacs-hmm--cancel-save-timer-if-idle)))

(defun emacs-hmm--schedule-pending-save ()
  "Schedule an idle save for pending source buffers."
  (when (and emacs-hmm-save-idle-delay
             emacs-hmm--pending-save-buffers
             (not (timerp emacs-hmm--save-timer)))
    (setq emacs-hmm--save-timer
          (run-with-idle-timer emacs-hmm-save-idle-delay nil
                               #'emacs-hmm-save-pending-buffers))))

(defun emacs-hmm-save-pending-buffers ()
  "Save all source buffers with pending Emacs-HMM edits immediately.
This is normally called by the idle timer, but can also be invoked
manually."
  (interactive)
  (setq emacs-hmm--save-timer nil)
  (let ((pending emacs-hmm--pending-save-buffers)
        (remaining nil))
    (setq emacs-hmm--pending-save-buffers nil)
    (dolist (buffer pending)
      (when (buffer-live-p buffer)
        (with-current-buffer buffer
          (cond
           ((not (buffer-modified-p))
            (setq-local emacs-hmm--pending-save-tick nil))
           ((emacs-hmm--pending-save-p buffer)
            (condition-case err
                (emacs-hmm--save-source-now buffer)
              (error
               (setq-local emacs-hmm--pending-save-tick
                           (buffer-chars-modified-tick))
               (push buffer remaining)
               (message "Emacs-HMM save failed: %s"
                        (error-message-string err)))))
           (t
            ;; The source was edited outside Emacs-HMM; leave it alone.
            (setq-local emacs-hmm--pending-save-tick nil))))))
    (setq emacs-hmm--pending-save-buffers (nreverse remaining))
    (emacs-hmm--schedule-pending-save)))

(defun emacs-hmm--flush-source-buffer (source)
  "Save SOURCE immediately when it has pending Emacs-HMM changes."
  (when (and (buffer-live-p source)
             (emacs-hmm--pending-save-p source))
    (emacs-hmm--save-source-now source)))

(add-hook 'kill-emacs-hook #'emacs-hmm-save-pending-buffers)

(defun emacs-hmm-view--ensure-source-current ()
  "Signal an error when the view's source changed since it was refreshed."
  (when (derived-mode-p 'emacs-hmm-view-mode)
    (let ((source emacs-hmm--source))
      (unless (and (buffer-live-p source) (buffer-file-name source))
        (user-error
         "Source buffer is gone; reopen the map before editing"))
      (unless (and emacs-hmm--file (file-readable-p emacs-hmm--file))
        (user-error
         "Source file is missing or unreadable; revert the file and refresh the view before editing"))
      (when (emacs-hmm--source-unsaved-p source)
        (user-error
         "Source buffer has unsaved changes; save or revert it before editing"))
      (let ((current (emacs-hmm-view--file-state emacs-hmm--file)))
        (when (and emacs-hmm-view--source-file-state
                   (not (equal current emacs-hmm-view--source-file-state)))
          (user-error
           "Source file changed since the view was last refreshed; revert the file and refresh the view before editing"))))))

(defun emacs-hmm--save-source-buffer (source)
  "Save SOURCE without refreshing views, or defer if idle saving is on."
  (when (buffer-live-p source)
    (with-current-buffer source
      (when (buffer-file-name source)
        (if (and emacs-hmm-save-idle-delay (buffer-modified-p))
            (progn
              (setq-local emacs-hmm--pending-save-tick
                          (buffer-chars-modified-tick))
              (unless (memq (current-buffer) emacs-hmm--pending-save-buffers)
                (push (current-buffer) emacs-hmm--pending-save-buffers))
              (emacs-hmm--schedule-pending-save))
          (emacs-hmm--save-source-now source))))))

(defun emacs-hmm--org-save-source (source)
  "Save SOURCE buffer without triggering recursive view refreshes."
  (emacs-hmm--save-source-buffer source))

(defun emacs-hmm--org-edit-source (file fn)
  "Edit FILE's Org source after calling FN in the source buffer."
  (emacs-hmm-view--ensure-source-current)
  (let ((source (or (and (buffer-live-p emacs-hmm--source)
                         (equal (buffer-file-name emacs-hmm--source) file)
                         emacs-hmm--source)
                    (find-file-noselect file))))
    (with-current-buffer source (save-excursion
      (when (emacs-hmm--source-unsaved-p source)
        (user-error "Source buffer has unsaved changes; save it first"))
      (funcall fn)
      (emacs-hmm--org-save-source source)))
    source))

(defun emacs-hmm--org-set-detail-at (line-start level text)
  "Set heading LINE-START at LEVEL to have detail body TEXT."
  (let* ((region (emacs-hmm--org-heading-body-region line-start level))
         (formatted (emacs-hmm--org-format-detail text)))
    (goto-char (car region))
    (delete-region (car region) (cdr region))
    (when formatted
      (insert formatted))))

(defun emacs-hmm--org-set-tags-at (line-start level tags)
  "Set native Org heading tags at LINE-START with LEVEL to TAGS."
  (let* ((line-end (save-excursion
                     (goto-char line-start)
                     (line-end-position)))
         (line (buffer-substring-no-properties line-start line-end))
         (parsed (emacs-hmm--org-split-heading line))
         (title (nth 1 parsed))
         (todo (nth 3 parsed))
         (tag-suffix
          (if tags
              (concat " :"
                      (mapconcat #'emacs-hmm--org-tag-name tags ":")
                      ":")
            ""))
         (new-line (concat (make-string level ?*) " "
                           (if todo (concat todo " ") "")
                           title tag-suffix)))
    (goto-char line-start)
    (delete-region line-start line-end)
    (insert new-line)))

(defun emacs-hmm--org-insert-heading
    (position level label &optional detail tags links bookmark id todo)
  "Insert a new heading for LABEL at POSITION on LEVEL.
Return the new heading's structural path segment data as a plist."
  (let ((id (or id (emacs-hmm--new-uuid))))
    (goto-char position)
    (unless (bolp)
      (insert "\n"))
    (insert (emacs-hmm--org-format-heading
             label level id detail tags links bookmark todo))
    (list :id id :label label :level level)))

(defun emacs-hmm--org-insert-child-at-buffer (parent-labels label)
  "Insert a new child heading LABEL under PARENT-LABELS in this buffer."
  (let* ((pos (emacs-hmm--org-goto-heading parent-labels))
         (level (emacs-hmm--org-heading-level-at pos))
         (end (emacs-hmm--org-subtree-end-at pos level)))
    (emacs-hmm--org-insert-heading end (1+ level) label)
    (append parent-labels (list label))))

(defun emacs-hmm--org-insert-sibling-at-buffer (labels label)
  "Insert a sibling heading LABEL after heading LABELS in this buffer."
  (let* ((pos (emacs-hmm--org-goto-heading labels))
         (level (emacs-hmm--org-heading-level-at pos)))
    (when (= level 1)
      (user-error "Cannot add a sibling to the root node"))
    (let ((end (emacs-hmm--org-subtree-end-at pos level)))
      (emacs-hmm--org-insert-heading end level label)
      (append (butlast labels) (list label)))))

(defun emacs-hmm--org-find-heading-for-edit (labels)
  "Move to heading LABELS in the current Org buffer.
Return (LINE-START . LEVEL)."
  (let ((pos (emacs-hmm--org-goto-heading labels)))
    (cons pos (emacs-hmm--org-heading-level-at pos))))

(defun emacs-hmm--markdown-heading-level-at (pos)
  "Return the Markdown heading level at POS, or 0."
  (save-excursion
    (goto-char pos)
    (beginning-of-line)
    (let ((parsed (emacs-hmm--markdown-split-heading
                   (buffer-substring-no-properties
                    (line-beginning-position) (line-end-position)))))
      (or (nth 0 parsed) 0))))

(defun emacs-hmm--markdown-subtree-end-at (line-start level)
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
               (next-fence (emacs-hmm--markdown-update-fence line fence))
               (heading (and (null old-fence) (null next-fence)
                             (emacs-hmm--markdown-split-heading line))))
          (setq fence next-fence)
          (if (and heading (<= (nth 0 heading) level))
              (setq end (line-beginning-position))
            (forward-line 1))))
      (or end (point-max)))))

(defun emacs-hmm--markdown-goto-heading (labels &optional occurrences)
  "Move to the Markdown heading for LABELS in the current buffer.
Return the heading line start.  OCCURRENCES disambiguates duplicate
sibling labels, defaulting to `emacs-hmm--edit-occurrences'."
  (goto-char (point-min))
  (let ((search-start (point-min))
        (limit (point-max))
        (level 1)
        (target nil)
        (occurrences (or occurrences emacs-hmm--edit-occurrences))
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
                   (next-fence (emacs-hmm--markdown-update-fence line fence))
                   (heading (and (null old-fence) (null next-fence)
                                 (emacs-hmm--markdown-split-heading line))))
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
      (when (< (1+ label-index) (length labels))
        (let ((subtree-end
               (emacs-hmm--markdown-subtree-end-at target level)))
          (setq search-start
                (save-excursion
                  (goto-char target)
                  (forward-line 1)
                  (point))
                limit subtree-end)))
      (setq level (1+ level)
            label-index (1+ label-index)))
    (goto-char target)
    (beginning-of-line)
    (point)))

(defun emacs-hmm--markdown-metadata-bounds (line-start)
  "Return (START . END) of the Markdown metadata comment after heading."
  (save-excursion
    (goto-char line-start)
    (forward-line 1)
    (while (and (not (eobp)) (looking-at-p "^[ \t]*$"))
      (forward-line 1))
    (when (looking-at-p "^[ \t]*<!--[ \t]*emacs-hmm\\b")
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

(defun emacs-hmm--markdown-heading-body-region (line-start)
  "Return (BODY-START . BODY-END) for Markdown heading at LINE-START."
  (save-excursion
    (let* ((bounds (emacs-hmm--markdown-metadata-bounds line-start))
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
               (next-fence (emacs-hmm--markdown-update-fence line fence))
               (heading (and (null old-fence) (null next-fence)
                             (emacs-hmm--markdown-split-heading line))))
          (setq fence next-fence)
          (if heading
              (setq end (line-beginning-position))
            (forward-line 1))))
      (cons start (or end (point-max))))))

(defun emacs-hmm--markdown-get-properties-at (line-start)
  "Return the metadata property alist at Markdown heading LINE-START."
  (let ((bounds (emacs-hmm--markdown-metadata-bounds line-start)))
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

(defun emacs-hmm--markdown-format-properties (props)
  "Return a hidden Markdown metadata comment for PROPS."
  (when props
    (concat "<!-- emacs-hmm\n"
            (mapconcat (lambda (entry)
                         (format ":%s: %s" (car entry) (cdr entry)))
                       props "\n")
            "\n:END: -->\n")))

(defun emacs-hmm--markdown-set-property-at (line-start key value)
  "Set property KEY to VALUE at Markdown heading LINE-START."
  (let* ((key (upcase key))
         (props (emacs-hmm--markdown-get-properties-at line-start))
         (cell (assoc key props))
         (bounds (emacs-hmm--markdown-metadata-bounds line-start)))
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
            (insert (emacs-hmm--markdown-format-properties props))))
      (when value
        (goto-char line-start)
        (end-of-line)
        (insert "\n\n"
                (emacs-hmm--markdown-format-properties props))))))

(defun emacs-hmm--markdown-ensure-id-at (line-start)
  "Return Markdown heading LINE-START's ID, creating one when missing."
  (let ((id (cdr (assoc "ID"
                        (emacs-hmm--markdown-get-properties-at line-start)))))
    (unless (and id (not (string-empty-p id)))
      (setq id (emacs-hmm--new-uuid))
      (emacs-hmm--markdown-set-property-at line-start "ID" id))
    id))

(defun emacs-hmm--markdown-format-detail (text)
  "Return TEXT formatted as Markdown heading body text."
  (when (and text (not (string-empty-p (string-trim text))))
    (let ((fence nil)
          (lines nil))
      (dolist (line (split-string (string-trim-right text "\n") "\n"))
        (let* ((old-fence fence)
               (next-fence (emacs-hmm--markdown-update-fence line fence)))
          (setq fence next-fence)
          (push (if (and (null old-fence) (null next-fence)
                         (string-match-p "\\`#+[ \t]" line))
                    (concat "\\" line)
                  line)
                lines)))
      (concat (mapconcat #'identity (nreverse lines) "\n") "\n"))))

(defun emacs-hmm--markdown-format-heading
    (label level id detail tags links bookmark &optional todo)
  "Return a Markdown heading string with hidden metadata properties."
  (let ((props nil))
    (when id (push (cons "ID" id) props))
    (when tags
      (push (cons "TAGS"
                  (mapconcat #'emacs-hmm--org-tag-name tags " "))
            props))
    (when links
      (push (cons "LINKS" (emacs-hmm--org-links-string links)) props))
    (when bookmark (push (cons "BOOKMARK" "t") props))
    (when todo (push (cons "TODO" todo) props))
    (concat
     (make-string level ?#) " " label "\n\n"
     (emacs-hmm--markdown-format-properties (nreverse props))
     (if detail
         (concat "\n" (emacs-hmm--markdown-format-detail detail))
       ""))))

(defun emacs-hmm--markdown-edit-source (file fn)
  "Edit Markdown word FILE's source buffer after calling FN."
  (emacs-hmm--org-edit-source file fn))

(defun emacs-hmm--markdown-set-detail-at (line-start text)
  "Set Markdown heading LINE-START to have detail body TEXT."
  (let* ((bounds (emacs-hmm--markdown-metadata-bounds line-start))
         (region (emacs-hmm--markdown-heading-body-region line-start))
         (formatted (emacs-hmm--markdown-format-detail text)))
    (goto-char (car region))
    (delete-region (car region) (cdr region))
    (when formatted
      (insert (if bounds "\n" "") formatted))))

(defun emacs-hmm--markdown-insert-heading (position level label)
  "Insert a Markdown heading for LABEL at POSITION on LEVEL.
Return the generated ID."
  (let ((id (emacs-hmm--new-uuid)))
    (goto-char position)
    (unless (bolp)
      (insert "\n"))
    (insert (emacs-hmm--markdown-format-heading label level id nil nil nil nil))
    id))

(defun emacs-hmm--markdown-insert-child-at-buffer (parent-labels label)
  "Insert a new Markdown child heading LABEL under PARENT-LABELS."
  (let* ((pos (emacs-hmm--markdown-goto-heading parent-labels))
         (level (emacs-hmm--markdown-heading-level-at pos))
         (end (emacs-hmm--markdown-subtree-end-at pos level)))
    (emacs-hmm--markdown-insert-heading end (1+ level) label)
    (append parent-labels (list label))))

(defun emacs-hmm--markdown-insert-sibling-at-buffer (labels label)
  "Insert a sibling Markdown heading LABEL after heading LABELS."
  (let* ((pos (emacs-hmm--markdown-goto-heading labels))
         (level (emacs-hmm--markdown-heading-level-at pos)))
    (when (= level 1)
      (user-error "Cannot add a sibling to the root node"))
    (let ((end (emacs-hmm--markdown-subtree-end-at pos level)))
      (emacs-hmm--markdown-insert-heading end level label)
      (append (butlast labels) (list label)))))

(defun emacs-hmm--markdown-insert-tree-headings (nodes level)
  "Insert NODES as Markdown headings at LEVEL in the current buffer."
  (dolist (node nodes)
    (let ((id (emacs-hmm--new-uuid)))
      (insert (emacs-hmm--markdown-format-heading
               (car node) level id nil nil nil nil))
      (emacs-hmm--markdown-insert-tree-headings (cdr node) (1+ level)))))

(defun emacs-hmm--markdown-write-tags (file labels tags)
  "Write tags TAGS into Markdown metadata for heading LABELS in FILE."
  (emacs-hmm--markdown-edit-source
   file
   (lambda ()
     (save-excursion
       (let ((pos (emacs-hmm--markdown-goto-heading labels)))
         (emacs-hmm--markdown-set-property-at
          pos "TAGS"
          (and tags
               (mapconcat #'emacs-hmm--org-tag-name tags " "))))))))

(defun emacs-hmm--markdown-write-bookmark (file labels bookmarked)
  "Set or clear BOOKMARK metadata for Markdown heading LABELS in FILE."
  (emacs-hmm--markdown-edit-source
   file
   (lambda ()
     (save-excursion
       (let ((pos (emacs-hmm--markdown-goto-heading labels)))
         (emacs-hmm--markdown-set-property-at
          pos "BOOKMARK" (and bookmarked "t")))))))

(defun emacs-hmm--markdown-update-links-at (line-start fn)
  "Update LINKS metadata at Markdown heading LINE-START using FN on IDs."
  (let* ((props (emacs-hmm--markdown-get-properties-at line-start))
         (ids (emacs-hmm--org-parse-links
               (or (cdr (assoc "LINKS" props)) "")))
         (new (funcall fn (delete-dups (copy-sequence ids)))))
    (emacs-hmm--markdown-set-property-at
     line-start "LINKS"
     (and new (emacs-hmm--org-links-string new)))))

(defun emacs-hmm--markdown-add-link-file (file a-labels b-labels
                                                &optional a-occ b-occ)
  "Add a reciprocal Markdown metadata link between A-LABELS and B-LABELS.
A-OCC and B-OCC disambiguate duplicate labels."
  (unless (equal a-labels b-labels)
    (emacs-hmm--markdown-edit-source
     file
     (lambda ()
       (save-excursion
         (let* ((emacs-hmm--edit-occurrences a-occ)
                (pos (emacs-hmm--markdown-goto-heading a-labels))
                (a-id (emacs-hmm--markdown-ensure-id-at pos))
                (emacs-hmm--edit-occurrences b-occ)
                (pos (emacs-hmm--markdown-goto-heading b-labels))
                (b-id (emacs-hmm--markdown-ensure-id-at pos)))
           (unless (equal a-id b-id)
             (let ((emacs-hmm--edit-occurrences a-occ)
                   (pos (emacs-hmm--markdown-goto-heading a-labels)))
               (emacs-hmm--markdown-update-links-at
                pos (lambda (ids)
                      (if (member b-id ids) ids
                        (append ids (list b-id))))))
             (let ((emacs-hmm--edit-occurrences b-occ)
                   (pos (emacs-hmm--markdown-goto-heading b-labels)))
               (emacs-hmm--markdown-update-links-at
                pos (lambda (ids)
                      (if (member a-id ids) ids
                        (append ids (list a-id)))))))))))))
(defun emacs-hmm--markdown-remove-id-from-links (id)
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
                   (next-fence (emacs-hmm--markdown-update-fence line fence)))
              (setq fence next-fence)
              (when (and (null old-fence) (null next-fence)
                         (emacs-hmm--markdown-split-heading line))
                (push line-start positions)))
            (forward-line 1))))
      (dolist (pos (sort positions #'>))
        (save-excursion
          (emacs-hmm--markdown-update-links-at
           pos (lambda (ids) (delete id ids))))))))

(defun emacs-hmm--markdown-point-path ()
  "Return the structural path of the Markdown heading containing point."
  (when (emacs-hmm--markdown-source-p)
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
                     (next-fence (emacs-hmm--markdown-update-fence line fence))
                     (heading (and (null old-fence) (null next-fence)
                                   (emacs-hmm--markdown-split-heading line))))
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

(defun emacs-hmm--org-point-path ()
  "Return the structural path of the heading containing point.
Works for both Org and Markdown mind map buffers."
  (if (emacs-hmm--markdown-source-p)
      (emacs-hmm--markdown-point-path)
    (when (emacs-hmm--org-source-p)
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

(defun emacs-hmm--org-write-tags (file labels tags)
  "Write native Org tags TAGS on heading LABELS in FILE."
  (emacs-hmm--org-edit-source
   file
   (lambda ()
     (save-excursion
       (pcase-let ((`(,pos . ,level)
                    (emacs-hmm--org-find-heading-for-edit labels)))
         (emacs-hmm--org-set-tags-at pos level tags))))))

(defun emacs-hmm--tree-annotations (tree)
  "Return annotation hashes derived from TREE.
The plist contains :tree, :details, :tags, :links, :bookmarks and
:todo."
  (let* (
         (details (make-hash-table :test 'equal))
         (tags (make-hash-table :test 'equal))
         (links (make-hash-table :test 'equal))
         (bookmarks (make-hash-table :test 'equal))
         (todo (make-hash-table :test 'equal))
         (id-map (make-hash-table :test 'equal))
         (node-links (make-hash-table :test 'equal))
         (root-label (emacs-hmm-node-label tree)))
    (cl-labels
        ((walk (node path labels)
           (when (emacs-hmm-node-detail node)
             (puthash labels (emacs-hmm-node-detail node) details))
           (when (emacs-hmm-node-tags node)
             (puthash labels (copy-sequence (emacs-hmm-node-tags node)) tags))
           (when (emacs-hmm-node-bookmark node)
             (puthash labels path bookmarks))
           (when (emacs-hmm-node-todo node)
             (puthash labels (emacs-hmm-node-todo node) todo))
           (when (emacs-hmm-node-id node)
             (puthash (emacs-hmm-node-id node) labels id-map))
           (when (emacs-hmm-node-links node)
             (puthash labels (copy-sequence (emacs-hmm-node-links node))
                      node-links))
           (let ((index 0))
             (dolist (child (emacs-hmm-node-children node))
               (walk child
                     (append path (list index))
                     (append labels (list (emacs-hmm-node-label child))))
               (setq index (1+ index))))))
      (walk tree '(root) (list root-label)))
    (maphash
     (lambda (labels ids)
       (dolist (id ids)
         (let ((target (gethash id id-map)))
           (when (and target (not (equal target labels)))
             (cl-pushnew target (gethash labels links) :test #'equal)
             (cl-pushnew labels (gethash target links) :test #'equal)))))
     node-links)
    (list :tree tree
          :details details :tags tags :links links :bookmarks bookmarks
          :todo todo)))

(defun emacs-hmm--org-tree-annotations (file)
  "Return annotation hashes derived from structured map FILE.
The plist contains :details, :tags, :links, :bookmarks and :todo."
  (emacs-hmm--tree-annotations (emacs-hmm-parse-file file)))

(defun emacs-hmm--parse-source-buffer (buffer)
  "Parse mind map contents of BUFFER."
  (with-current-buffer buffer
    (save-restriction
      (widen)
      (save-excursion
        (emacs-hmm-parse-string (buffer-string))))))

(defun emacs-hmm--read-view-annotations (file)
  "Return all view annotation tables for FILE.
Org/Markdown metadata is parsed once from FILE."
  (if (and file (emacs-hmm--structured-file-p file))
      (let ((source (find-buffer-visiting file)))
        (if (and source (emacs-hmm--pending-save-p source))
            (emacs-hmm--tree-annotations
             (emacs-hmm--parse-source-buffer source))
          (emacs-hmm--org-tree-annotations file)))
    (list :tree nil
          :details (make-hash-table :test 'equal)
          :tags (make-hash-table :test 'equal)
          :links (make-hash-table :test 'equal)
          :bookmarks (make-hash-table :test 'equal)
          :todo (make-hash-table :test 'equal))))

(defun emacs-hmm--org-update-links-at (line-start fn)
  "Update LINKS property at heading LINE-START using FN on IDs."
  (let* ((props (emacs-hmm--org-get-properties-at line-start))
         (ids (emacs-hmm--org-parse-links
               (or (cdr (assoc "LINKS" props)) "")))
         (new (funcall fn (delete-dups (copy-sequence ids)))))
    (emacs-hmm--org-set-property-at
     line-start "LINKS"
     (and new (emacs-hmm--org-links-string new)))))

(defun emacs-hmm--org-add-link-file (file a-labels b-labels
                                           &optional a-occ b-occ)
  "Add a reciprocal Org link between A-LABELS and B-LABELS in FILE.
A-OCC and B-OCC disambiguate duplicate labels."
  (unless (equal a-labels b-labels)
    (emacs-hmm--org-edit-source
     file
     (lambda ()
       (save-excursion
         (let* ((emacs-hmm--edit-occurrences a-occ)
                (pos (emacs-hmm--org-goto-heading a-labels))
                (a-id (emacs-hmm--org-ensure-id-at pos))
                (emacs-hmm--edit-occurrences b-occ)
                (pos (emacs-hmm--org-goto-heading b-labels))
                (b-id (emacs-hmm--org-ensure-id-at pos)))
           (unless (equal a-id b-id)
             (let ((emacs-hmm--edit-occurrences a-occ)
                   (pos (emacs-hmm--org-goto-heading a-labels)))
               (emacs-hmm--org-update-links-at
                pos (lambda (ids)
                      (if (member b-id ids) ids
                        (append ids (list b-id))))))
             (let ((emacs-hmm--edit-occurrences b-occ)
                   (pos (emacs-hmm--org-goto-heading b-labels)))
               (emacs-hmm--org-update-links-at
                pos (lambda (ids)
                      (if (member a-id ids) ids
                        (append ids (list a-id)))))))))))))

(defun emacs-hmm--org-remove-id-from-links (id)
  "Remove target ID from all LINKS properties in the current Org buffer."
  (when id
    (let (positions)
      (save-excursion
        (goto-char (point-min))
        (while (re-search-forward "^\\*+[ \t]" nil t)
          (push (match-beginning 0) positions)))
      (dolist (pos (sort positions #'>))
        (save-excursion
          (emacs-hmm--org-update-links-at
           pos (lambda (ids) (delete id ids))))))))

(defun emacs-hmm--org-write-bookmark (file labels bookmarked)
  "Set or clear the BOOKMARK heading property for LABELS in FILE."
  (emacs-hmm--org-edit-source
   file
   (lambda ()
     (save-excursion
       (let ((pos (emacs-hmm--org-goto-heading labels)))
         (emacs-hmm--org-set-property-at
          pos "BOOKMARK" (and bookmarked "t")))))))

;;; Shared tree and view helpers

(defconst emacs-hmm--root-path '(root)
  "Path of the root node.  Paths are lists of child indices.")


(defvar-local emacs-hmm--marked nil
  "Hash table of paths marked for moving, deleting and freeform views.")

(defvar-local emacs-hmm--tree nil
  "Root node of the map shown in the current buffer.")

(defvar-local emacs-hmm--details nil
  "Hash table of node detail texts, keyed by label paths.")

(defvar-local emacs-hmm--links nil
  "Hash table of label paths to lists of linked label paths.")


(defvar-local emacs-hmm--tags nil
  "Hash table of node tag lists, keyed by label paths.")

(defvar-local emacs-hmm--bookmarks nil
  "Hash table of bookmarked label paths in the current map.")

(defvar-local emacs-hmm--todo nil
  "Hash table mapping label paths to \"TODO\" or \"DONE\" states.")


(defvar-local emacs-hmm-detail--context nil
  "Node context for the detail buffer being viewed.")

(defun emacs-hmm--path-labels (path)
  "Return the labels from the root down to PATH."
  (let ((node emacs-hmm--tree)
        (labels (list (emacs-hmm-node-label emacs-hmm--tree))))
    (dolist (index (cdr path))
      (setq node (nth index (emacs-hmm-node-children node)))
      (push (emacs-hmm-node-label node) labels))
    (nreverse labels)))


(defun emacs-hmm--path-occurrences (path)
  "Return per-level duplicate-label occurrence indices for structural PATH.
Each element counts earlier siblings with the same label as the node at
that level; the root entry is always 0."
  (when (and emacs-hmm--tree path)
    (let ((node emacs-hmm--tree)
          (occurrences (list 0)))
      (dolist (index (cdr path) (nreverse occurrences))
        (let* ((children (emacs-hmm-node-children node))
               (child (nth index children))
               (label (emacs-hmm-node-label child))
               (occurrence
                (cl-loop for i from 0 below index
                         count (equal (emacs-hmm-node-label
                                       (nth i children))
                                      label))))
          (push occurrence occurrences)
          (setq node child))))))


(defun emacs-hmm-view--labels-ambiguous-p (path)
  "Return non-nil when PATH has a duplicate-label sibling at any level."
  (let ((node emacs-hmm--tree)
        (ambiguous nil))
    (dolist (index (cdr path) ambiguous)
      (let* ((children (emacs-hmm-node-children node))
             (label (emacs-hmm-node-label (nth index children)))
             (matches (cl-count-if
                       (lambda (child)
                         (equal (emacs-hmm-node-label child) label))
                       children)))
        (when (> matches 1)
          (setq ambiguous t))
        (setq node (nth index children))))))

(defun emacs-hmm--child-path (path index)
  "Return the path of child INDEX of the node at PATH."
  (append path (list index)))

(defun emacs-hmm--tree-node-from-alist (entry)
  "Create an `emacs-hmm-node' from ENTRY, a (LABEL . CHILDREN) alist."
  (let ((node (emacs-hmm-node-create
               :label (car entry)
               :children (mapcar #'emacs-hmm--tree-node-from-alist
                                 (cdr entry)))))
    (emacs-hmm--compute-subtree-sizes node)
    node))

(defun emacs-hmm--tree-insert-nodes (parent-path index nodes)
  "Insert NODES at INDEX in the children of the node at PARENT-PATH.
Update cached subtree sizes along PATH.  Return the number of inserted
nodes."
  (let* ((parent (emacs-hmm--node-at parent-path))
         (children (emacs-hmm-node-children parent))
         (index (max 0 (min index (length children))))
         (count (cl-loop for node in nodes
                         sum (or (emacs-hmm-node-size node)
                                 (emacs-hmm--compute-subtree-sizes node)))))
    (when nodes
      (setf (emacs-hmm-node-children parent)
            (append (cl-subseq children 0 index)
                    nodes
                    (nthcdr index children)))
      (let ((path emacs-hmm--root-path))
        (setf (emacs-hmm-node-size (emacs-hmm--node-at path))
              (+ (or (emacs-hmm-node-size (emacs-hmm--node-at path)) 0)
                 count))
        (dolist (child-index (cdr parent-path))
          (setq path (append path (list child-index)))
          (let ((node (emacs-hmm--node-at path)))
            (setf (emacs-hmm-node-size node)
                  (+ (or (emacs-hmm-node-size node) 0) count))))))
    count))

(defun emacs-hmm--code-block-at (path)
  "Return the code block entry for the node at PATH, or nil."
  (when emacs-hmm--tree
    (let* ((node (ignore-errors (emacs-hmm--node-at path)))
           (language (and node
                          (emacs-hmm--code-block-language
                           (emacs-hmm-node-label node)))))
      (when language
        (list :language language
              :text (mapconcat
                     (lambda (child)
                       (emacs-hmm--code-line-text
                        (emacs-hmm-node-label child)))
                     (emacs-hmm-node-children node)
                     "\n"))))))
(defun emacs-hmm--wrap-text (text width)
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

(defun emacs-hmm--path-prefix-p (prefix path)
  "Return non-nil when PREFIX is PATH or one of its ancestors."
  (and (<= (length prefix) (length path))
       (equal prefix (cl-subseq path 0 (length prefix)))))


(defun emacs-hmm--code-block-language (label)
  "Return the language of code block LABEL, or nil if LABEL is not one.
LABEL is a code block when it is `Code' or `Code: LANGUAGE'."
  (when (string-match "\\`Code\\(?::[[:space:]]*\\(.*\\)\\)?\\'" label)
    (let ((language (match-string 1 label)))
      (if (or (null language) (string-empty-p (string-trim language)))
          "text"
        (string-trim language)))))

(defun emacs-hmm--code-line-text (label)
  "Return code line LABEL without its `| ' source marker."
  (cond
   ((string= label "|") "")
   ((string-prefix-p "| " label) (substring label 2))
   (t label)))

(defun emacs-hmm--code-mode (language)
  "Return the major mode used to fontify LANGUAGE."
  (let* ((entry (assoc language emacs-hmm-code-block-languages))
         (mode (cdr entry)))
    (cond
     ((and mode (fboundp mode)) mode)
     ((let ((candidate (intern-soft (concat language "-mode"))))
        (and candidate (fboundp candidate)))
      (intern-soft (concat language "-mode")))
     (t 'fundamental-mode))))

(defun emacs-hmm--fontify-code-block-1 (language lines)
  "Fontify LINES as LANGUAGE and return propertized line strings."
  (let ((mode (emacs-hmm--code-mode language)))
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
                                          'emacs-hmm-code-block t line)
                  (push line result))
                (forward-line 1))
              (nreverse result))))
      (error
       (mapcar (lambda (line)
                 (let ((copy (copy-sequence line)))
                   (add-face-text-property 0 (length copy)
                                           'emacs-hmm-code-block t copy)
                   copy))
               lines)))))


(defun emacs-hmm--tag-suffix (tags path)
  "Return the propertized inline tag suffix for TAGS at PATH."
  (when tags
    (let ((text (mapconcat (lambda (tag) (concat "#" tag)) tags " ")))
      (when (and emacs-hmm-tag-display-limit
                 (> (length text) emacs-hmm-tag-display-limit))
        (setq text (truncate-string-to-width
                    text emacs-hmm-tag-display-limit nil nil "…")))
      (concat " " (propertize text
                              'face 'emacs-hmm-tag
                              'emacs-hmm-path path)))))


;;; View state and commands

(defvar-local emacs-hmm--collapsed nil
  "Hash table of collapsed node paths in the current buffer.")

(defvar-local emacs-hmm--source nil
  "Source buffer the view was built from.")

(defvar-local emacs-hmm--file nil
  "File the view was built from, if any.")


(defvar-local emacs-hmm--nav-history nil
  "Label paths visited by jumps in this view.")
(defvar-local emacs-hmm--nav-index -1
  "Current position in `emacs-hmm--nav-history'.")
(defvar-local emacs-hmm--nav-suppress nil
  "Non-nil while moving through navigation history.")


(defun emacs-hmm--breadcrumb (path)
  "Return a readable breadcrumb for the node at PATH.
Return a dash when PATH no longer names a node."
  (if (null path)
      "—"
    (condition-case nil
        (let ((node emacs-hmm--tree)
              (parts (list (emacs-hmm-node-label emacs-hmm--tree))))
          (dolist (index (cdr path))
            (setq node (nth index (emacs-hmm-node-children node)))
            (push (emacs-hmm-node-label node) parts))
          (mapconcat #'identity (nreverse parts) " › "))
      (error "—"))))


(defun emacs-hmm--path-at-point ()
  "Return the node path at point, or nil."
  (or (get-text-property (point) 'emacs-hmm-path)
      (and (> (point) (point-min))
           (get-text-property (1- (point)) 'emacs-hmm-path))))

(defun emacs-hmm--find-path (path)
  "Return the buffer position where the node at PATH starts, or nil."
  (let ((position (point-min))
        (limit (point-max))
        (found nil))
    (while (and (< position limit) (not found))
      (if (equal (get-text-property position 'emacs-hmm-path) path)
          (setq found position)
        (setq position (next-single-property-change
                        position 'emacs-hmm-path nil limit))))
    found))

(defun emacs-hmm--node-at (path)
  "Return the node at PATH in the current map."
  (let ((node emacs-hmm--tree))
    (dolist (index (cdr path))
      (setq node (nth index (emacs-hmm-node-children node))))
    (or node (user-error "No such node"))))


(defun emacs-hmm--subtree-paths (node path)
  "Return PATH and the paths of all NODE's descendants."
  (let (paths)
    (cl-labels ((walk (n p)
                  (push p paths)
                  (let ((index 0))
                    (dolist (child (emacs-hmm-node-children n))
                      (walk child (emacs-hmm--child-path p index))
                      (setq index (1+ index))))))
      (walk node path))
    (nreverse paths)))


(defun emacs-hmm--marked-paths ()
  "Return valid marked paths, dropping marks nested under other marks."
  (let ((paths nil))
    (when emacs-hmm--marked
      (maphash (lambda (path _value)
                 (when (and (not (equal path emacs-hmm--root-path))
                            (ignore-errors (emacs-hmm--node-at path) t))
                   (push path paths)))
               emacs-hmm--marked))
    (let ((sorted (sort paths (lambda (a b) (< (length a) (length b)))))
          (result nil))
      (dolist (path sorted)
        (unless (cl-some (lambda (other)
                           (emacs-hmm--path-prefix-p other path))
                         result)
          (push path result)))
      (nreverse result))))

(defun emacs-hmm--markdown-shift-headings (text delta)
  "Shift Markdown heading levels in TEXT by DELTA, preserving fences."
  (let ((fence nil)
        (lines nil))
    (dolist (line (split-string text "\n"))
      (let* ((old-fence fence)
             (next-fence (emacs-hmm--markdown-update-fence line fence))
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

(defun emacs-hmm--move-nodes-to (nodes dest-labels &optional node-paths dest-path)
  "Move NODES, a list of label paths, under the node DEST-LABELS.
NODE-PATHS and DEST-PATH disambiguate duplicate labels.  The source file
is edited and saved; every view is refreshed."
  (emacs-hmm-view--ensure-source-current)
  (let ((node-pairs
         (cl-loop for labels in nodes
                  for path in node-paths
                  collect (list labels
                                (and path
                                     (emacs-hmm--path-occurrences path)))))
        (dest-occ (and dest-path
                       (emacs-hmm--path-occurrences dest-path)))
        (source (emacs-hmm--live-source)))
    (unless source
      (user-error "Source buffer is gone"))
    (with-current-buffer source (save-excursion
      (when (emacs-hmm--source-unsaved-p source)
        (user-error "Source buffer has unsaved changes; save it first"))
      (emacs-hmm--sync-source-buffer source)
      (cond
       ((emacs-hmm--org-source-p)
        (let ((records nil))
          (dolist (pair node-pairs)
            (let* ((labels (car pair))
                   (emacs-hmm--edit-occurrences (cadr pair))
                   (pos (emacs-hmm--org-goto-heading labels))
                   (level (emacs-hmm--org-heading-level-at pos))
                   (end (emacs-hmm--org-subtree-end-at pos level)))
              (push (list (line-beginning-position) end level
                          (buffer-substring-no-properties
                           (line-beginning-position) end))
                    records)))
          (dolist (record (sort (copy-sequence records)
                                (lambda (a b) (> (car a) (car b)))))
            (delete-region (nth 0 record) (nth 1 record)))
          (let* ((emacs-hmm--edit-occurrences dest-occ)
                 (dest-pos (emacs-hmm--org-goto-heading dest-labels))
                 (dest-level (emacs-hmm--org-heading-level-at dest-pos))
                 (insert-at (emacs-hmm--org-subtree-end-at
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
       ((emacs-hmm--markdown-source-p)
        (let ((records nil))
          (dolist (pair node-pairs)
            (let* ((labels (car pair))
                   (emacs-hmm--edit-occurrences (cadr pair))
                   (pos (emacs-hmm--markdown-goto-heading labels))
                   (level (emacs-hmm--markdown-heading-level-at pos))
                   (end (emacs-hmm--markdown-subtree-end-at pos level)))
              (push (list (line-beginning-position) end level
                          (buffer-substring-no-properties
                           (line-beginning-position) end))
                    records)))
          (dolist (record (sort (copy-sequence records)
                                (lambda (a b) (> (car a) (car b)))))
            (delete-region (nth 0 record) (nth 1 record)))
          (let* ((emacs-hmm--edit-occurrences dest-occ)
                 (dest-pos (emacs-hmm--markdown-goto-heading dest-labels))
                 (dest-level (emacs-hmm--markdown-heading-level-at dest-pos))
                 (insert-at (emacs-hmm--markdown-subtree-end-at
                             dest-pos dest-level)))
            (goto-char insert-at)
            (unless (bolp)
              (insert "\n"))
            (dolist (record (sort records
                                  (lambda (a b) (< (car a) (car b)))))
              (let* ((old-level (nth 2 record))
                     (delta (- (1+ dest-level) old-level))
                     (text (emacs-hmm--markdown-shift-headings
                            (nth 3 record) delta)))
                (unless (string-suffix-p "\n" text)
                  (setq text (concat text "\n")))
                (insert text))))))
       (t (user-error "Unsupported map format")))
      (emacs-hmm--save-source-buffer source)
      (setq emacs-hmm--marked nil)))
    (dolist (old nodes)
      (let ((new (append dest-labels (list (car (last old))))))
        (emacs-hmm--remap-details old new)
        (emacs-hmm--remap-tags old new)
        (emacs-hmm--remap-links old new)
        (emacs-hmm--remap-bookmarks old new)
        (emacs-hmm--remap-todo old new)))
    (ignore-errors (emacs-hmm--path-for-labels dest-labels))))

(defun emacs-hmm--clean-label (label)
  "Return LABEL trimmed, with tabs and newlines folded into spaces."
  (string-trim (replace-regexp-in-string "[\t\n\r]+" " " (or label ""))))


(defun emacs-hmm--insert-child-node (label)
  "Insert LABEL as the last child of the node at point and save.
Return the new node's label path."
  (emacs-hmm-view--ensure-source-current)
  (let* ((parent-labels (emacs-hmm--path-labels
                         (emacs-hmm--path-at-point)))
         (source (emacs-hmm--live-source)))
    (unless source
      (user-error "Source buffer is gone"))
    (with-current-buffer source (save-excursion
      (when (emacs-hmm--source-unsaved-p source)
        (user-error "Source buffer has unsaved changes; save it first"))
      (emacs-hmm--sync-source-buffer source)
      (cond
       ((emacs-hmm--org-source-p)
        (emacs-hmm--org-insert-child-at-buffer parent-labels label))
       ((emacs-hmm--markdown-source-p)
        (emacs-hmm--markdown-insert-child-at-buffer parent-labels label))
       (t (user-error "Unsupported map format")))
      (emacs-hmm--save-source-buffer source)))
    (append parent-labels (list label))))

(defun emacs-hmm--insert-sibling-node (label)
  "Insert LABEL as the next sibling of the node at point and save.
Return the new node's label path."
  (emacs-hmm-view--ensure-source-current)
  (unless (emacs-hmm--path-at-point)
    (user-error "Point is not on a node"))
  (let* ((labels (emacs-hmm--path-labels
                  (emacs-hmm--path-at-point)))
         (source (emacs-hmm--live-source)))
    (when (= (length labels) 1)
      (user-error "Cannot add a sibling to the root node"))
    (unless source
      (user-error "Source buffer is gone"))
    (with-current-buffer source (save-excursion
      (when (emacs-hmm--source-unsaved-p source)
        (user-error "Source buffer has unsaved changes; save it first"))
      (emacs-hmm--sync-source-buffer source)
      (cond
       ((emacs-hmm--org-source-p)
        (emacs-hmm--org-insert-sibling-at-buffer labels label))
       ((emacs-hmm--markdown-source-p)
        (emacs-hmm--markdown-insert-sibling-at-buffer labels label))
       (t (user-error "Unsupported map format")))
      (emacs-hmm--save-source-buffer source)))
    (append (butlast labels) (list label))))

(defun emacs-hmm--count-tree (nodes)
  "Return the number of nodes in NODES."
  (cl-loop for (_label . children) in nodes
           sum (1+ (emacs-hmm--count-tree children))))

(defun emacs-hmm--prepare-insert-nodes (nodes raw)
  "Prepare NODES for insertion.
When RAW is non-nil, do not extract explanation leaves.  Return
\(CLEAN PARENT-DETAIL ENTRIES) where CLEAN is the tree to insert,
PARENT-DETAIL is an optional detail for the insertion parent, and
ENTRIES is an alist of relative label paths to extracted details."
  (let* ((leading (and (not raw)
                       nodes
                       (null (cdr (car nodes)))
                       (emacs-hmm--explanation-label-p (caar nodes))
                       (emacs-hmm--explanation-text (caar nodes))))
         (nodes (if leading (cdr nodes) nodes))
         (parent-detail (and (not raw) leading))
         (extracted (if raw
                        (cons nodes nil)
                      (emacs-hmm--extract-explanation-details nodes))))
    (list (car extracted) parent-detail (cdr extracted))))

(defun emacs-hmm--org-insert-tree-headings (nodes level)
  "Insert NODES as Org headings at LEVEL in the current buffer."
  (dolist (node nodes)
    (let ((id (emacs-hmm--new-uuid)))
      (insert (emacs-hmm--org-format-heading (car node) level id))
      (emacs-hmm--org-insert-tree-headings (cdr node) (1+ level)))))

(defun emacs-hmm--explanation-label-p (label)
  "Return non-nil when LABEL starts with \"Explanation:\" or \"Detail:\"."
  (or (string-prefix-p "Explanation:" label)
      (string-prefix-p "Detail:" label)))

(defun emacs-hmm--explanation-text (label)
  "Return LABEL without its \"Explanation:\" or \"Detail:\" prefix."
  (cond
   ((string-prefix-p "Explanation:" label)
    (string-trim (substring label (length "Explanation:"))))
   ((string-prefix-p "Detail:" label)
    (string-trim (substring label (length "Detail:"))))
   (t label)))

(defun emacs-hmm--split-first-explanation (children)
  "Split the first explanation leaf off CHILDREN.
Return (TEXT . REST).  TEXT is nil when the first child is not a leaf."
  (let ((first (car children)))
    (if (and first
             (null (cdr first))
             (emacs-hmm--explanation-label-p (car first)))
        (cons (emacs-hmm--explanation-text (car first))
              (cdr children))
      (cons nil children))))

(defun emacs-hmm--extract-explanation-details (nodes)
  "Extract first-child explanation leaves from NODES.
Return (CLEAN-NODES . DETAILS), where DETAILS is an alist of relative
label paths to explanation text."
  (let (details)
    (cl-labels ((walk (node path)
                  (let* ((label (car node))
                         (split (emacs-hmm--split-first-explanation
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

(defun emacs-hmm--store-details (file entries)
  "Store ENTRIES, an alist of label paths to text, in FILE."
  (when (and file entries)
    (dolist (entry entries)
      (emacs-hmm--set-detail file (car entry) (cdr entry)))))

(defun emacs-hmm--insert-node-tree
    (parent-labels nodes &optional file parent-detail raw _view)
  "Insert NODES as children of the node named PARENT-LABELS.
FILE is used when the current buffer has no view source.
PARENT-DETAIL, when non-nil, is stored as the parent's detail.  First
child explanation leaves in NODES become details for their parents and
are not inserted as nodes.  RAW means insert every node label as-is and
do not extract explanation or detail nodes.  The source file is saved.
Return the number of inserted nodes."
  (emacs-hmm-view--ensure-source-current)
  (let* ((prepared (emacs-hmm--prepare-insert-nodes nodes raw))
         (clean (nth 0 prepared))
         (parent-detail (and (not raw) (or parent-detail (nth 1 prepared))))
         (entries (mapcar (lambda (entry)
                            (cons (append parent-labels (car entry))
                                  (cdr entry)))
                          (nth 2 prepared)))
         (source (or (emacs-hmm--live-source)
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
        (when (emacs-hmm--source-unsaved-p source)
          (user-error "Source buffer has unsaved changes; save it first"))
        (emacs-hmm--sync-source-buffer source)
        (cond
         ((emacs-hmm--org-source-p)
          (let* ((pos (emacs-hmm--org-goto-heading parent-labels))
                 (level (emacs-hmm--org-heading-level-at pos))
                 (end (emacs-hmm--org-subtree-end-at pos level)))
            (goto-char end)
            (unless (bolp)
              (insert "\n"))
            (emacs-hmm--org-insert-tree-headings clean (1+ level))))
         ((emacs-hmm--markdown-source-p)
          (let* ((pos (emacs-hmm--markdown-goto-heading parent-labels))
                 (level (emacs-hmm--markdown-heading-level-at pos))
                 (end (emacs-hmm--markdown-subtree-end-at pos level)))
            (goto-char end)
            (unless (bolp)
              (insert "\n"))
            (emacs-hmm--markdown-insert-tree-headings clean (1+ level))))
         (t (user-error "Unsupported map format")))
        (emacs-hmm--save-source-buffer source))))
    (emacs-hmm--store-details
     (or (and source (buffer-file-name source)) file)
     entries)
    (emacs-hmm--jump-cache-note-change)
    (emacs-hmm--count-tree clean)))

(defun emacs-hmm--rename-node (label)
  "Rename the node at point to LABEL and save the source file.
Return the node's new label path."
  (emacs-hmm-view--ensure-source-current)
  (let* ((labels (emacs-hmm--path-labels (emacs-hmm--path-at-point)))
         (source (emacs-hmm--live-source)))
    (unless source
      (user-error "Source buffer is gone"))
    (with-current-buffer source (save-excursion
      (when (emacs-hmm--source-unsaved-p source)
        (user-error "Source buffer has unsaved changes; save it first"))
      (emacs-hmm--sync-source-buffer source)
      (cond
       ((emacs-hmm--org-source-p)
        (save-excursion
          (let* ((pos (emacs-hmm--org-goto-heading labels))
                 (level (emacs-hmm--org-heading-level-at pos))
                 (line-end (line-end-position))
                 (line (buffer-substring-no-properties pos line-end))
                 (parsed (emacs-hmm--org-split-heading line))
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
       ((emacs-hmm--markdown-source-p)
        (save-excursion
          (let* ((pos (emacs-hmm--markdown-goto-heading labels))
                 (level (emacs-hmm--markdown-heading-level-at pos))
                 (line-end (line-end-position)))
            (goto-char pos)
            (delete-region pos line-end)
            (insert (concat (make-string level ?#) " " label)))))
       (t (user-error "Unsupported map format")))
      (emacs-hmm--save-source-buffer source)))
    (let ((new (append (butlast labels) (list label))))
      (emacs-hmm--remap-details labels new)
      (emacs-hmm--remap-tags labels new)
      (emacs-hmm--remap-links labels new)
      (emacs-hmm--remap-bookmarks labels new)
      (emacs-hmm--remap-todo labels new)
      new)))


(defun emacs-hmm--collapse-branches (node path)
  "Collapse every branch below NODE at PATH."
  (let ((index 0))
    (dolist (child (emacs-hmm-node-children node))
      (let ((child-path (emacs-hmm--child-path path index)))
        (unless (emacs-hmm-node-leaf-p child)
          (puthash child-path t emacs-hmm--collapsed)
          (emacs-hmm--collapse-branches child child-path)))
      (setq index (1+ index)))))

(defun emacs-hmm--focus-path (path)
  "Fold everything except PATH and its immediate children.
Every branch in the map is collapsed; the ancestors of PATH and PATH
itself are then opened, so only PATH's direct children show.  PATH's
children keep their own branches folded."
  (clrhash emacs-hmm--collapsed)
  (emacs-hmm--collapse-branches emacs-hmm--tree emacs-hmm--root-path)
  (let ((current emacs-hmm--root-path))
    (remhash current emacs-hmm--collapsed)
    (dolist (index (cdr path))
      (setq current (append current (list index)))
      (remhash current emacs-hmm--collapsed))))

(defun emacs-hmm--path-for-labels (labels)
  "Return the node path for LABELS, a list of labels from the root down."
  (let ((node emacs-hmm--tree)
        (path emacs-hmm--root-path))
    (dolist (label (cdr labels) path)
      (let ((index (cl-position label (emacs-hmm-node-children node)
                                :test #'string=
                                :key #'emacs-hmm-node-label)))
        (unless index
          (user-error "Cannot find node %S" label))
        (setq node (nth index (emacs-hmm-node-children node))
              path (append path (list index)))))))


(defun emacs-hmm--breadcrumb-reverse (path)
  "Return PATH as labels from the node up to the root, joined by \" ‹ \".
This is the order used by jump completions: the target node comes first,
then its ancestors."
  (if (null path)
      "—"
    (condition-case nil
        (mapconcat #'identity (reverse (emacs-hmm--path-labels path)) " ‹ ")
      (error "—"))))

(defun emacs-hmm--node-alist (&optional reverse)
  "Return an alist of (FULL-PATH . PATH-VECTOR) for every node.
FULL-PATH joins the labels from the root with \"›\".  With REVERSE,
it joins them from the node up to the root with \" ‹ \" instead."
  (let ((entries nil))
    (cl-labels ((walk (node path)
                  (push (cons (if reverse
                                  (emacs-hmm--breadcrumb-reverse path)
                                (emacs-hmm--breadcrumb path))
                              (vconcat path))
                        entries)
                  (let ((index 0))
                    (dolist (child (emacs-hmm-node-children node))
                      (walk child (emacs-hmm--child-path path index))
                      (setq index (1+ index))))))
      (walk emacs-hmm--tree emacs-hmm--root-path))
    (nreverse entries)))


(defun emacs-hmm--jump-tag-filter (input)
  "Return the comma-separated tag names in INPUT when it starts with `t:'.
A bare `t:' returns nil, which means every tagged node."
  (when (string-prefix-p "t:" input)
    (delq nil
          (mapcar (lambda (tag) (string-trim tag))
                  (split-string (substring input 2) "," t)))))

(defun emacs-hmm--jump-candidate-tags (entry)
  "Return the tag list for completion ENTRY, or nil."
  (and emacs-hmm--tags emacs-hmm--tree
       (gethash (emacs-hmm--path-labels (append (cdr entry) nil))
                emacs-hmm--tags)))

(defun emacs-hmm--jump-tag-map (candidates)
  "Return a hash table mapping completion CANDIDATE to its tag list."
  (let ((table (make-hash-table :test 'equal)))
    (dolist (entry candidates)
      (puthash (car entry) (emacs-hmm--jump-candidate-tags entry) table))
    table))

(defun emacs-hmm--jump-candidate-matches-p (entry tags tag-map)
  "Return non-nil when ENTRY carries every tag in TAGS.
TAG-MAP maps candidate breadcrumbs to tag lists.  With no TAGS, any
tagged node matches."
  (let ((node-tags (gethash (car entry) tag-map)))
    (and node-tags
         (cl-every (lambda (tag) (member tag node-tags)) tags))))

(defun emacs-hmm--jump-annotation (tag-map)
  "Return an annotation function over TAG-MAP."
  (lambda (candidate)
    (cond
     ((and (minibufferp) (equal candidate (minibuffer-contents)))
      "  Done")
     ((when-let* ((tags (gethash candidate tag-map)))
        (concat "  " (mapconcat (lambda (tag) (concat "#" tag)) tags " ")))))))

(defun emacs-hmm--jump-tag-candidates (string all-tags)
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

(defun emacs-hmm--jump-collection (candidates tag-map all-tags node-phase)
  "Return a completion collection over CANDIDATES.
TAG-MAP maps candidate breadcrumbs to tag lists and ALL-TAGS is the
captured tag list.  While NODE-PHASE is nil, an input starting with
`t:' offers tag names; once NODE-PHASE is non-nil, `t:tag1,tag2'
filters nodes carrying all listed tags, in any order."
  (lambda (string pred action)
    (cond
     ((eq action 'metadata)
      '(metadata (category . emacs-hmm-node)))
     ((and (not node-phase) (string-prefix-p "t:" string))
      (let ((names (emacs-hmm--jump-tag-candidates string all-tags)))
        (cond
         ((null action) string)
         ((eq action t) names)
         ((eq action 'lambda) (and (member string names) t))
         (t names))))
     ((string-prefix-p "t:" string)
      (let* ((tags (emacs-hmm--jump-tag-filter string))
             (matching (cl-remove-if-not
                        (lambda (entry)
                          (emacs-hmm--jump-candidate-matches-p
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

(defun emacs-hmm--expand-ancestors (path)
  "Unfold every ancestor of PATH."
  (let ((current emacs-hmm--root-path))
    (remhash current emacs-hmm--collapsed)
    (dolist (index (cdr path))
      (setq current (append current (list index)))
      (remhash current emacs-hmm--collapsed))))

(defun emacs-hmm--nav-record (path)
  "Record PATH as a navigation-history jump."
  (unless emacs-hmm--nav-suppress
    (let ((labels (ignore-errors (emacs-hmm--path-labels path))))
      (when labels
        (let* ((index emacs-hmm--nav-index)
               (current (and (>= index 0)
                             (nth index emacs-hmm--nav-history))))
          (unless (equal labels current)
            (when (and (>= index 0)
                       (< index (1- (length emacs-hmm--nav-history))))
              (setq emacs-hmm--nav-history
                    (cl-subseq emacs-hmm--nav-history 0 (1+ index))))
            (setq emacs-hmm--nav-history
                  (append emacs-hmm--nav-history (list labels)))
            (when (> (length emacs-hmm--nav-history) 50)
              (setq emacs-hmm--nav-history
                    (cl-subseq emacs-hmm--nav-history
                               (- (length emacs-hmm--nav-history) 50))))
            (setq emacs-hmm--nav-index
                  (1- (length emacs-hmm--nav-history)))))))))

(defun emacs-hmm--nav-note-current ()
  "Record the node at point as the start of a jump."
  (when-let* ((path (emacs-hmm--path-at-point)))
    (emacs-hmm--nav-record path)))


(defcustom emacs-hmm-jump-cache-chunk-size 4000
  "Nodes processed per idle tick while building the jump index."
  :type 'natnum
  :group 'emacs-hmm)

(defvar-local emacs-hmm--jump-cache nil
  "Cached jump candidates: (BREADCRUMB . PATH-VECTOR) entries.")
(defvar-local emacs-hmm--jump-cache-tag-map nil
  "Cached hash mapping jump breadcrumbs to their tag lists.")
(defvar-local emacs-hmm--jump-cache-all-tags nil
  "Cached sorted list of every tag in the map.")
(defvar-local emacs-hmm--jump-cache-timer nil
  "Idle timer driving the incremental jump-index build.")
(defvar-local emacs-hmm--jump-build-stack nil)
(defvar-local emacs-hmm--jump-build-entries nil)
(defvar-local emacs-hmm--jump-build-tag-map nil)
(defvar-local emacs-hmm--jump-build-all-tags nil)
(defvar-local emacs-hmm--jump-build-tree nil)

(defun emacs-hmm--jump-cache-cancel ()
  "Stop an in-progress jump-index build."
  (when (timerp emacs-hmm--jump-cache-timer)
    (cancel-timer emacs-hmm--jump-cache-timer))
  (setq emacs-hmm--jump-cache-timer nil
        emacs-hmm--jump-build-stack nil
        emacs-hmm--jump-build-entries nil
        emacs-hmm--jump-build-tag-map nil
        emacs-hmm--jump-build-all-tags nil
        emacs-hmm--jump-build-tree nil))

(defun emacs-hmm--jump-cache-step (&optional budget)
  "Process up to BUDGET nodes of the pending jump-index build."
  (let ((budget (or budget emacs-hmm-jump-cache-chunk-size)))
    (when (and emacs-hmm--jump-build-stack
               (not (eq emacs-hmm--jump-build-tree emacs-hmm--tree)))
      (emacs-hmm--jump-cache-schedule))
    (while (and emacs-hmm--jump-build-stack (> budget 0))
      (let* ((item (pop emacs-hmm--jump-build-stack))
             (node (car item))
             (path (cdr item))
             (labels (emacs-hmm--path-labels path))
             (crumb (mapconcat #'identity (reverse labels) " ‹ ")))
        (push (cons crumb (vconcat path)) emacs-hmm--jump-build-entries)
        (when emacs-hmm--tags
          (let ((tags (gethash labels emacs-hmm--tags)))
            (when tags
              (puthash crumb tags emacs-hmm--jump-build-tag-map)
              (dolist (tag tags)
                (puthash tag t emacs-hmm--jump-build-all-tags)))))
        (let ((pairs nil)
              (index 0))
          (dolist (child (emacs-hmm-node-children node))
            (push (cons child (append path (list index))) pairs)
            (setq index (1+ index)))
          (dolist (pair pairs)
            (push pair emacs-hmm--jump-build-stack))))
      (setq budget (1- budget)))
    (when (and emacs-hmm--jump-build-tree
               (null emacs-hmm--jump-build-stack))
      (let (tags)
        (maphash (lambda (tag _) (push tag tags))
                 emacs-hmm--jump-build-all-tags)
        (setq emacs-hmm--jump-cache
              (nreverse emacs-hmm--jump-build-entries)
              emacs-hmm--jump-cache-tag-map emacs-hmm--jump-build-tag-map
              emacs-hmm--jump-cache-all-tags (sort tags #'string<)))
      (emacs-hmm--jump-cache-cancel))))

(defun emacs-hmm--jump-cache-schedule ()
  "Start building the jump index in small idle-timer slices."
  (emacs-hmm--jump-cache-cancel)
  (when emacs-hmm--tree
    (setq emacs-hmm--jump-build-tree emacs-hmm--tree
          emacs-hmm--jump-build-stack
          (list (cons emacs-hmm--tree emacs-hmm--root-path))
          emacs-hmm--jump-build-entries nil
          emacs-hmm--jump-build-tag-map (make-hash-table :test 'equal)
          emacs-hmm--jump-build-all-tags (make-hash-table :test 'equal))
    (let ((buffer (current-buffer)))
      (setq emacs-hmm--jump-cache-timer
            (run-with-idle-timer
             0.05 t
             (lambda ()
               (when (buffer-live-p buffer)
                 (with-current-buffer buffer
                   (emacs-hmm--jump-cache-step)))))))))

(defun emacs-hmm--jump-cache-invalidate ()
  "Discard the jump cache and rebuild it in the background."
  (emacs-hmm--jump-cache-cancel)
  (setq emacs-hmm--jump-cache nil
        emacs-hmm--jump-cache-tag-map nil
        emacs-hmm--jump-cache-all-tags nil)
  (emacs-hmm--jump-cache-schedule))

(defun emacs-hmm--jump-cache-note-change ()
  "Invalidate the jump cache when this buffer has a map tree."
  (when emacs-hmm--tree
    (emacs-hmm--jump-cache-invalidate)))

(defun emacs-hmm--jump-cache-build-sync ()
  "Build the jump cache synchronously and return it."
  (emacs-hmm--jump-cache-schedule)
  (emacs-hmm--jump-cache-step most-positive-fixnum)
  emacs-hmm--jump-cache)

(defun emacs-hmm--jump-index ()
  "Return the jump candidates, building them synchronously if needed."
  (or emacs-hmm--jump-cache
      (emacs-hmm--jump-cache-build-sync)
      (emacs-hmm--node-alist t)))

(defun emacs-hmm--read-node-jump (&optional candidates allow-empty prompt)
  "Prompt for a node with tag-aware completion and return its entry.
CANDIDATES defaults to the cached whole-map node alist.  A `t:' input
opens the tag table; `t:tag1,tag2' keeps nodes carrying all tags.  With
ALLOW-EMPTY, RET on an empty input returns nil instead of erroring; this
lets callers build multi-node selections.  The returned value is one
(BREADCRUMB . PATH) entry from CANDIDATES.  PROMPT overrides the
default completion prompt."
  (let* ((cached (null candidates))
         (candidates (or candidates (emacs-hmm--jump-index)))
         (tag-map (or (and cached emacs-hmm--jump-cache-tag-map)
                      (emacs-hmm--jump-tag-map candidates)))
         (all-tags (or (and cached emacs-hmm--jump-cache-all-tags)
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
              (list :annotation-function (emacs-hmm--jump-annotation tag-map)))
             (choice (completing-read
                      (or prompt
                          (if allow-empty
                              "Jump to node (t: tags; RET finishes): "
                            "Jump to node (t: tags): "))
                      (emacs-hmm--jump-collection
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


(defun emacs-hmm--entries-to-tree (entries)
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

(defun emacs-hmm--markdown-to-tree (text)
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
      (emacs-hmm--entries-to-tree (nreverse entries)))))

(defun emacs-hmm--source-subtree-end ()
  "Return the position where the source subtree at point ends."
  (cond
   ((and (emacs-hmm--org-source-p)
         (looking-at-p "^\\*+[ \t]"))
    (emacs-hmm--org-subtree-end-at
     (line-beginning-position)
     (emacs-hmm--org-heading-level-at (line-beginning-position))))
   ((and (emacs-hmm--markdown-source-p)
         (emacs-hmm--markdown-split-heading
          (buffer-substring-no-properties
           (line-beginning-position) (line-end-position))))
    (emacs-hmm--markdown-subtree-end-at
     (line-beginning-position)
     (emacs-hmm--markdown-heading-level-at (line-beginning-position))))
   (t (user-error "Unsupported map format"))))

(defun emacs-hmm--source-goto-node (labels)
  "Move point to the source line for LABELS, from the root down."
  (cond
   ((emacs-hmm--org-source-p)
    (emacs-hmm--org-goto-heading labels))
   ((emacs-hmm--markdown-source-p)
    (emacs-hmm--markdown-goto-heading labels))
   (t (user-error "Unsupported map format"))))


(defun emacs-hmm--all-tags ()
  "Return all tags used in the current map, sorted."
  (let (tags)
    (when emacs-hmm--tags
      (maphash (lambda (_labels values)
                 (dolist (tag values)
                   (cl-pushnew tag tags :test #'equal)))
               emacs-hmm--tags))
    (sort tags #'string<)))


(defun emacs-hmm-tag-node (tag &optional remove-all)
  "Add TAG to the node at point.
With a prefix argument, TAG is a list of tags to remove.  With two
prefix arguments, remove every tag from the node."
  (interactive
   (let* ((path (emacs-hmm--path-at-point))
          (labels (and path (emacs-hmm--path-labels path)))
          (current (and path
                        (if (emacs-hmm-view--labels-ambiguous-p path)
                            (emacs-hmm-node-tags
                             (emacs-hmm--node-at path))
                          (and labels emacs-hmm--tags
                               (gethash labels emacs-hmm--tags))))))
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
       (list (completing-read "Tag: " (emacs-hmm--all-tags)) nil)))))
  (let ((path (emacs-hmm--path-at-point)))
    (unless path
      (user-error "Point is not on a node"))
    (let* ((labels (emacs-hmm--path-labels path))
           (ambiguous (emacs-hmm-view--labels-ambiguous-p path))
           (current (if ambiguous
                        (emacs-hmm-node-tags (emacs-hmm--node-at path))
                      (and emacs-hmm--tags
                           (gethash labels emacs-hmm--tags)))))
      (cond
       (remove-all
        (unless current
          (user-error "This node has no tags"))
        (remhash labels emacs-hmm--tags)
        (setf (emacs-hmm-node-tags (emacs-hmm--node-at path)) nil)
        (when emacs-hmm--file
          (emacs-hmm--replace-tags emacs-hmm--file labels nil))
        (emacs-hmm--refresh-view path)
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
                (puthash labels remaining emacs-hmm--tags)
              (remhash labels emacs-hmm--tags))
            (setf (emacs-hmm-node-tags (emacs-hmm--node-at path))
                  remaining)
            (when emacs-hmm--file
              (emacs-hmm--replace-tags emacs-hmm--file labels remaining))
            (emacs-hmm--refresh-view path)
            (message "Removed %s"
                     (mapconcat (lambda (value) (concat "#" value))
                                wanted " ")))))
       (t
        (setq tag (string-trim (replace-regexp-in-string "\\`#+" "" tag)))
        (when (string-empty-p tag)
          (user-error "A tag needs a name"))
        (if (member tag current)
            (message "Already tagged #%s" tag)
          (unless emacs-hmm--tags
            (setq-local emacs-hmm--tags (make-hash-table :test 'equal)))
          (puthash labels (append current (list tag)) emacs-hmm--tags)
          (setf (emacs-hmm-node-tags (emacs-hmm--node-at path))
                (append current (list tag)))
          (emacs-hmm--add-tag emacs-hmm--file labels tag)
          (emacs-hmm--refresh-view path)
          (message "Tagged #%s" tag)))))))


(defun emacs-hmm--read-bookmarks (file)
  "Return a hash table of bookmarked label paths for FILE."
  (if (and file (emacs-hmm--structured-file-p file))
      (plist-get (emacs-hmm--read-view-annotations file) :bookmarks)
    (make-hash-table :test 'equal)))

(defconst emacs-hmm--bookmark-path-property 'emacs-hmm-bookmark-path
  "Text property storing a bookmark's structural node path.")

(defun emacs-hmm--bookmark-labels-path (labels)
  "Return the structural node path stored on bookmark LABELS, if any."
  (catch 'found
    (dolist (label labels)
      (when (and (stringp label) (> (length label) 0))
        (let ((path (get-text-property
                     0 emacs-hmm--bookmark-path-property label)))
          (when path
            (throw 'found path)))))
    nil))

(defun emacs-hmm--bookmark-labels-with-path (labels path)
  "Return a copy of LABELS annotated with structural PATH."
  (let ((copy (mapcar #'copy-sequence labels)))
    (when path
      (dolist (label copy)
        (when (> (length label) 0)
          (put-text-property 0 (length label)
                             emacs-hmm--bookmark-path-property path
                             label))))
    copy))

(defun emacs-hmm--bookmark-path (labels &optional value)
  "Return the structural path for bookmark LABELS and VALUE.
VALUE may be a stored path list or `t'.  Fall back to resolving LABELS
by label when no valid structural path is stored."
  (let ((stored (if (consp value)
                    value
                  (emacs-hmm--bookmark-labels-path labels))))
    (if (and stored
             (ignore-errors (emacs-hmm--node-at stored) t)
             (equal (emacs-hmm--path-labels stored) labels))
        stored
      (ignore-errors (emacs-hmm--path-for-labels labels)))))

(defun emacs-hmm--add-bookmark (file labels)
  "Add LABELS to FILE's bookmarks."
  (when file
    (cond
     ((emacs-hmm--org-file-p file)
      (emacs-hmm--org-write-bookmark file labels t))
     ((emacs-hmm--markdown-file-p file)
      (emacs-hmm--markdown-write-bookmark file labels t)))))

(defun emacs-hmm--remove-bookmark (file labels)
  "Remove LABELS from FILE's bookmarks."
  (when file
    (cond
     ((emacs-hmm--org-file-p file)
      (emacs-hmm--org-write-bookmark file labels nil))
     ((emacs-hmm--markdown-file-p file)
      (emacs-hmm--markdown-write-bookmark file labels nil)))))

(defun emacs-hmm--remap-bookmarks (old new)
  "Move bookmark entries under label prefix OLD to NEW."
  (when emacs-hmm--bookmarks
    (let ((entries nil))
      (maphash (lambda (labels _value)
                 (when (emacs-hmm--path-prefix-p old labels)
                   (push labels entries)))
               emacs-hmm--bookmarks)
      (dolist (labels entries)
        (let* ((path (emacs-hmm--bookmark-labels-path labels))
               (moved (emacs-hmm--bookmark-labels-with-path
                       (append new (nthcdr (length old) labels))
                       path)))
          (remhash labels emacs-hmm--bookmarks)
          (puthash moved (or path t) emacs-hmm--bookmarks))))))

(defun emacs-hmm--remove-bookmarks (prefix)
  "Remove bookmark entries under label prefix PREFIX."
  (when emacs-hmm--bookmarks
    (let ((keys nil))
      (maphash (lambda (labels _value)
                 (when (emacs-hmm--path-prefix-p prefix labels)
                   (push labels keys)))
               emacs-hmm--bookmarks)
      (dolist (labels keys)
        (remhash labels emacs-hmm--bookmarks)))))

(defun emacs-hmm--org-set-todo-at (line-start level state)
  "Set heading LINE-START at LEVEL to TODO STATE, or clear when nil."
  (let* ((line-end (save-excursion
                     (goto-char line-start)
                     (line-end-position)))
         (line (buffer-substring-no-properties line-start line-end))
         (parsed (emacs-hmm--org-split-heading line))
         (title (nth 1 parsed))
         (tags (nth 2 parsed))
         (tag-suffix
          (if tags
              (concat " :"
                      (mapconcat #'emacs-hmm--org-tag-name tags ":")
                      ":")
            "")))
    (goto-char line-start)
    (delete-region line-start line-end)
    (insert (concat (make-string level ?*) " "
                    (if state (concat state " ") "")
                    title tag-suffix))))

(defun emacs-hmm--set-todo (file labels state)
  "Persist TODO STATE for LABELS in FILE; nil removes the state."
  (emacs-hmm--jump-cache-note-change)
  (when file
    (cond
     ((emacs-hmm--org-file-p file)
      (emacs-hmm--org-edit-source
       file
       (lambda ()
         (save-excursion
           (let* ((pos (emacs-hmm--org-goto-heading labels))
                  (level (emacs-hmm--org-heading-level-at pos)))
             (emacs-hmm--org-set-todo-at pos level state))))))
     ((emacs-hmm--markdown-file-p file)
      (emacs-hmm--markdown-edit-source
       file
       (lambda ()
         (save-excursion
           (let ((pos (emacs-hmm--markdown-goto-heading labels)))
             (emacs-hmm--markdown-set-property-at pos "TODO" state)))))))))

(defun emacs-hmm--remap-todo (old new)
  "Move TODO entries under label prefix OLD to NEW."
  (when emacs-hmm--todo
    (let ((entries nil))
      (maphash (lambda (labels state)
                 (when (emacs-hmm--path-prefix-p old labels)
                   (push (cons labels state) entries)))
               emacs-hmm--todo)
      (dolist (entry entries)
        (let ((moved (append new (nthcdr (length old) (car entry)))))
          (remhash (car entry) emacs-hmm--todo)
          (puthash moved (cdr entry) emacs-hmm--todo))))))

(defun emacs-hmm--remove-todo (prefix)
  "Remove TODO entries under label prefix PREFIX."
  (when emacs-hmm--todo
    (let ((keys nil))
      (maphash (lambda (labels _state)
                 (when (emacs-hmm--path-prefix-p prefix labels)
                   (push labels keys)))
               emacs-hmm--todo)
      (dolist (labels keys)
        (remhash labels emacs-hmm--todo)))))

(defun emacs-hmm--bookmarked-candidates (&optional scope reverse)
  "Return completion candidates for bookmarked nodes.
When SCOPE is non-nil, include only bookmarks inside its subtree.
With REVERSE, order each candidate from the node up to the root."
  (let (entries)
    (when emacs-hmm--bookmarks
      (maphash (lambda (labels value)
                 (let ((path (emacs-hmm--bookmark-path labels value)))
                   (when (and path
                              (or (null scope)
                                  (emacs-hmm--path-prefix-p scope path)))
                     (push (cons (if reverse
                                     (emacs-hmm--breadcrumb-reverse path)
                                   (emacs-hmm--breadcrumb path))
                                 (vconcat path))
                           entries))))
               emacs-hmm--bookmarks))
    (sort entries (lambda (a b) (string< (car a) (car b))))))


(defun emacs-hmm--live-source ()
  "Return the source buffer for the current map, or nil."
  (cond
   ((buffer-live-p emacs-hmm--source) emacs-hmm--source)
   ((and emacs-hmm--file (file-readable-p emacs-hmm--file))
    (find-file-noselect emacs-hmm--file))
   (t nil)))

(defun emacs-hmm--read-links (file)
  "Return a symmetric hash of label paths to linked label paths for FILE."
  (if (and file (emacs-hmm--structured-file-p file))
      (plist-get (emacs-hmm--read-view-annotations file) :links)
    (make-hash-table :test 'equal)))

(defun emacs-hmm--add-link (file a b &optional a-occ b-occ)
  "Link label paths A and B and return the updated link table.
A-OCC and B-OCC disambiguate duplicate labels."
  (cond
   ((and file (emacs-hmm--org-file-p file))
    (emacs-hmm--org-add-link-file file a b a-occ b-occ)
    (emacs-hmm--read-links file))
   ((and file (emacs-hmm--markdown-file-p file))
    (emacs-hmm--markdown-add-link-file file a b a-occ b-occ)
    (emacs-hmm--read-links file))
   (t (make-hash-table :test 'equal))))

(defun emacs-hmm--remove-links (labels)
  "Remove every link involving LABELS from the current map."
  (when emacs-hmm--file
    (let* ((node (ignore-errors
                   (emacs-hmm--node-at
                    (emacs-hmm--path-for-labels labels))))
           (id (and node (emacs-hmm-node-id node)))
           (table (make-hash-table :test 'equal))
           (source (or emacs-hmm--links
                       (emacs-hmm--read-links emacs-hmm--file))))
      (when id
        (if (emacs-hmm--org-file-p emacs-hmm--file)
            (emacs-hmm--org-edit-source
             emacs-hmm--file
             (lambda ()
               (emacs-hmm--org-remove-id-from-links id)))
          (emacs-hmm--markdown-edit-source
           emacs-hmm--file
           (lambda ()
             (emacs-hmm--markdown-remove-id-from-links id)))))
      (maphash (lambda (a linked)
                 (unless (equal a labels)
                   (puthash
                    a
                    (cl-remove-if (lambda (b) (equal b labels)) linked)
                    table)))
               source)
      (remhash labels table)
      (setq emacs-hmm--links table))))

(defun emacs-hmm--remap-links (old new)
  "Move link entries under label prefix OLD to NEW."
  (when emacs-hmm--links
    (let ((table (make-hash-table :test 'equal)))
      (maphash
       (lambda (a linked)
         (let ((new-a (if (emacs-hmm--path-prefix-p old a)
                          (append new (nthcdr (length old) a))
                        a))
               (new-linked
                (mapcar (lambda (b)
                          (if (emacs-hmm--path-prefix-p old b)
                              (append new (nthcdr (length old) b))
                            b))
                        linked)))
           (puthash new-a new-linked table)))
       emacs-hmm--links)
      (setq emacs-hmm--links table))))

(defun emacs-hmm--node-links (labels)
  "Return LABELS' linked label paths, if any."
  (and emacs-hmm--links (gethash labels emacs-hmm--links)))

(defun emacs-hmm--read-details (file)
  "Return a hash table of label path to detail text for FILE."
  (if (and file (emacs-hmm--structured-file-p file))
      (plist-get (emacs-hmm--read-view-annotations file) :details)
    (make-hash-table :test 'equal)))

(defun emacs-hmm--set-detail (file labels text)
  "Store TEXT as the detail for node LABELS in FILE."
  (when file
    (cond
     ((emacs-hmm--org-file-p file)
      (emacs-hmm--org-edit-source
       file
       (lambda ()
         (save-excursion
           (pcase-let ((`(,pos . ,level)
                        (emacs-hmm--org-find-heading-for-edit labels)))
             (emacs-hmm--org-set-detail-at pos level text))))))
     ((emacs-hmm--markdown-file-p file)
      (emacs-hmm--markdown-edit-source
       file
       (lambda ()
         (save-excursion
           (let ((pos (emacs-hmm--markdown-goto-heading labels)))
             (emacs-hmm--markdown-set-detail-at pos text)))))))))

(defun emacs-hmm--remove-detail (file labels)
  "Remove the detail entry for LABELS from FILE."
  (when file
    (emacs-hmm--set-detail file labels nil)))

(defun emacs-hmm--read-tags (file)
  "Return a hash table of label path to tag list for FILE."
  (if (and file (emacs-hmm--structured-file-p file))
      (plist-get (emacs-hmm--read-view-annotations file) :tags)
    (make-hash-table :test 'equal)))

(defun emacs-hmm--union-tags (a b)
  "Return the union of tag lists A and B."
  (let ((result (copy-sequence a)))
    (dolist (tag b result)
      (cl-pushnew tag result :test #'equal))))

(defun emacs-hmm--add-tag (file labels tag)
  "Add TAG to LABELS in FILE."
  (emacs-hmm--jump-cache-note-change)
  (when file
    (cond
     ((emacs-hmm--org-file-p file)
      (let* ((table (emacs-hmm--read-tags file))
             (tags (gethash labels table)))
        (unless (member tag tags)
          (emacs-hmm--org-write-tags file labels
                                      (append tags (list tag))))))
     ((emacs-hmm--markdown-file-p file)
      (let* ((table (emacs-hmm--read-tags file))
             (tags (gethash labels table)))
        (unless (member tag tags)
          (emacs-hmm--markdown-write-tags file labels
                                           (append tags (list tag)))))))))

(defun emacs-hmm--replace-tags (file labels tags)
  "Set LABELS to TAGS in FILE.
A nil TAGS removes the entry."
  (emacs-hmm--jump-cache-note-change)
  (cond
   ((and file (emacs-hmm--org-file-p file))
    (emacs-hmm--org-write-tags file labels tags))
   ((and file (emacs-hmm--markdown-file-p file))
    (emacs-hmm--markdown-write-tags file labels tags))))

(defun emacs-hmm--remap-tags (old new)
  "Move tag entries under label prefix OLD to NEW."
  (when emacs-hmm--tags
    (let ((entries nil))
      (maphash (lambda (labels tags)
                 (when (emacs-hmm--path-prefix-p old labels)
                   (push (cons labels tags) entries)))
               emacs-hmm--tags)
      (dolist (entry entries)
        (let* ((labels (car entry))
               (tags (cdr entry))
               (moved (append new (nthcdr (length old) labels))))
          (remhash labels emacs-hmm--tags)
          (puthash moved
                   (emacs-hmm--union-tags
                    (gethash moved emacs-hmm--tags) tags)
                   emacs-hmm--tags))))))

(defun emacs-hmm--remove-tags (prefix)
  "Remove tag entries under label prefix PREFIX."
  (when emacs-hmm--tags
    (let ((keys nil))
      (maphash (lambda (labels _tags)
                 (when (emacs-hmm--path-prefix-p prefix labels)
                   (push labels keys)))
               emacs-hmm--tags)
      (dolist (labels keys)
        (remhash labels emacs-hmm--tags)))))

(defun emacs-hmm--remap-details (old new)
  "Move detail entries under label prefix OLD to NEW."
  (when emacs-hmm--details
    (let ((entries nil))
      (maphash (lambda (labels text)
                 (when (emacs-hmm--path-prefix-p old labels)
                   (push (cons labels text) entries)))
               emacs-hmm--details)
      (dolist (entry entries)
        (let* ((labels (car entry))
               (text (cdr entry))
               (moved (append new (nthcdr (length old) labels))))
          (remhash labels emacs-hmm--details)
          (puthash moved text emacs-hmm--details))))))

(defun emacs-hmm--remove-details (prefix)
  "Remove detail entries under label prefix PREFIX."
  (when emacs-hmm--details
    (let ((keys nil))
      (maphash (lambda (labels _text)
                 (when (emacs-hmm--path-prefix-p prefix labels)
                   (push labels keys)))
               emacs-hmm--details)
      (dolist (labels keys)
        (remhash labels emacs-hmm--details)))))

(defvar emacs-hmm-detail-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map special-mode-map)
    map)
  "Keymap for `emacs-hmm-detail-mode'.")

(define-derived-mode emacs-hmm-detail-mode special-mode "Emacs-HMM-Detail"
  "Major mode for the node detail viewer."
  (setq-local truncate-lines nil)
  (setq-local word-wrap t))

(keymap-set emacs-hmm-detail-mode-map "q" #'quit-window)

(defun emacs-hmm--show-detail-buffer (text title context)
  "Show detail TEXT under TITLE in a read-only buffer."
  (let ((buffer (get-buffer-create
                 (format "*Emacs-HMM Detail: %s*" title))))
    (with-current-buffer buffer
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (emacs-hmm-view--strip-emoji text))
        (unless (bolp)
          (insert "\n")))
      (emacs-hmm-detail-mode)
      (setq-local emacs-hmm-detail--context context)
      (setq header-line-format
            (format " %s" (emacs-hmm-view--strip-emoji title)))
      (goto-char (point-min)))
    (display-buffer buffer)))

(defun emacs-hmm-show-detail ()
  "Show the code block or detail data stored for the node at point.
A code block takes precedence."
  (interactive)
  (let* ((path (emacs-hmm--path-at-point))
         (labels (and path (emacs-hmm--path-labels path)))
         (text (and labels emacs-hmm--details
                    (gethash labels emacs-hmm--details))))
    (unless path
      (user-error "Point is not on a node"))
    (if (emacs-hmm--code-block-at path)
        (emacs-hmm--show-code-block path (selected-window) (copy-marker (point)) nil)
      (when (or (null text) (string-empty-p text))
        (user-error "No detail for this node"))
      (let* ((view (current-buffer))
             (file emacs-hmm--file)
             (title (emacs-hmm--breadcrumb path))
             (context (list :file file :labels labels :text text :view view)))
        (emacs-hmm--show-detail-buffer text title context)))))

(defun emacs-hmm-edit-detail ()
  "Edit the stored detail for the node at point.
Details are commentary or metadata kept in the heading body; the
node label is never changed.  An empty input
removes the detail."
  (interactive)
  (emacs-hmm-view--ensure-source-current)
  (let* ((path (emacs-hmm--path-at-point))
         (labels (and path (emacs-hmm--path-labels path))))
    (unless path
      (user-error "Point is not on a node"))
    (unless (hash-table-p emacs-hmm--details)
      (setq-local emacs-hmm--details (make-hash-table :test 'equal)))
    (let* ((current (gethash labels emacs-hmm--details))
           (text (read-string "Detail (empty removes): " current)))
      (let ((emacs-hmm--edit-occurrences
             (emacs-hmm--path-occurrences path)))
        (if (string-empty-p (string-trim (or text "")))
            (progn
              (when emacs-hmm--file
                (emacs-hmm--remove-detail emacs-hmm--file labels))
              (remhash labels emacs-hmm--details)
              (setf (emacs-hmm-node-detail (emacs-hmm--node-at path)) nil)
              (message "Detail removed"))
          (when emacs-hmm--file
            (emacs-hmm--set-detail emacs-hmm--file labels text))
          (puthash labels text emacs-hmm--details)
          (setf (emacs-hmm-node-detail (emacs-hmm--node-at path)) text)
          (message "Detail saved")))
      (emacs-hmm--refresh-view path)
      (when (and (derived-mode-p 'emacs-hmm-view-mode)
                 (fboundp 'emacs-hmm-view--refresh-other-views))
        (emacs-hmm-view--refresh-other-views)))))


(defun emacs-hmm--code-block-display-text (entry)
  "Return the fontified display text for code block ENTRY."
  (let ((language (plist-get entry :language))
        (text (emacs-hmm-view--strip-emoji (plist-get entry :text))))
    (mapconcat #'identity
               (emacs-hmm--fontify-code-block-1
                language (split-string text "\n"))
               "\n")))

(defun emacs-hmm--show-code-block (path _window _anchor &optional _hover)
  "Show the code block at PATH."
  (let ((entry (emacs-hmm--code-block-at path)))
    (unless entry
      (user-error "No code block for this node"))
    (let* ((language (plist-get entry :language))
           (title (emacs-hmm-view--strip-emoji
                   (format "%s — %s code"
                           (emacs-hmm--breadcrumb path) language)))
           (code (emacs-hmm--code-block-display-text entry)))
      (emacs-hmm--show-detail-buffer code title nil))))

(defun emacs-hmm--large-map-p (&optional file)
  "Return non-nil when FILE (or this view's map) exceeds the size threshold."
  (let ((file (cond
               ((bufferp file) (buffer-file-name file))
               (file (or file emacs-hmm--file))
               (t emacs-hmm--file))))
    (and emacs-hmm-large-map-size
         file
         (file-readable-p file)
         (let ((attrs (file-attributes file)))
           (and attrs
                (> (file-attribute-size attrs) emacs-hmm-large-map-size))))))


(defun emacs-hmm--sync-source-buffer (source)
  "Revert SOURCE only when its file changed on disk since visited."
  (when (and (buffer-file-name source)
             (not (verify-visited-file-modtime source)))
    (revert-buffer t t t)))


;;; The source buffer

;;;###autoload
(define-derived-mode emacs-hmm-org-mode org-mode "Emacs-HMM-Org"
  "Major mode for mind maps stored as Org files.
The heading hierarchy is the map; heading body text is node detail,
native Org tags are node tags, and the `:LINKS:' property points at
other headings by `:ID:'."
  (setq-local imenu-max-items 1000000)
  (setq-local imenu-max-item-length nil))

;;;###autoload
(define-derived-mode emacs-hmm-markdown-mode text-mode "Emacs-HMM-Markdown"
  "Major mode for mind maps stored as Markdown files.
Heading hierarchy is the map; heading body text is node detail, and
metadata lives in hidden HTML comments."
  (setq-local comment-start "<!-- ")
  (setq-local comment-end " -->"))

(defun emacs-hmm--org-labels-key (labels)
  "Return a stable hash key for LABELS."
  (mapconcat #'identity labels "\0"))

(defun emacs-hmm-migrate-to-org (source &optional target)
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
         (tree (emacs-hmm-parse-string text))
         (annotations (emacs-hmm--read-view-annotations source))
         (details (plist-get annotations :details))
         (tags (plist-get annotations :tags))
         (links (plist-get annotations :links))
         (bookmarks (plist-get annotations :bookmarks))
         (todo (plist-get annotations :todo))
         (ids (make-hash-table :test 'equal)))
    (cl-labels
        ((assign-ids (node labels)
           (puthash (emacs-hmm--org-labels-key labels)
                    (emacs-hmm--new-uuid)
                    ids)
           (let ((index 0))
             (dolist (child (emacs-hmm-node-children node))
               (assign-ids child
                           (append labels (list (emacs-hmm-node-label child))))
               (setq index (1+ index))))))
      (assign-ids tree (list (emacs-hmm-node-label tree))))
    (cl-labels
        ((render (node labels level)
           (let* ((key (emacs-hmm--org-labels-key labels))
                  (id (gethash key ids))
                  (linked-ids
                   (delq nil
                         (mapcar
                          (lambda (other)
                            (unless (equal other labels)
                              (gethash (emacs-hmm--org-labels-key other)
                                       ids)))
                          (gethash labels links))))
                  (heading
                   (emacs-hmm--org-format-heading
                    (emacs-hmm-node-label node)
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
                                                (emacs-hmm-node-label child)))
                                (1+ level)))
                      (emacs-hmm-node-children node)
                      "")))))
      (let ((coding-system-for-write 'utf-8))
        (with-temp-file target
          (insert "# -*- mode: emacs-hmm-org; -*-\n")
          (insert (render tree (list (emacs-hmm-node-label tree)) 1)))))
    (message "Migrated %s -> %s" source target)
    target))

(defun emacs-hmm-migrate-to-markdown (source &optional target)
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
    (let ((tree (emacs-hmm-parse-file source))
          (ids (make-hash-table :test 'equal)))
      (cl-labels
          ((collect-ids (node)
             (when-let* ((id (emacs-hmm-node-id node)))
               (puthash id t ids))
             (dolist (child (emacs-hmm-node-children node))
               (collect-ids child)))
           (render (node level)
             (let* ((id (or (emacs-hmm-node-id node)
                            (emacs-hmm--new-uuid)))
                    (links (cl-remove-if-not
                            (lambda (link) (gethash link ids))
                            (emacs-hmm-node-links node))))
               (concat
                (emacs-hmm--markdown-format-heading
                 (emacs-hmm-node-label node)
                 level
                 id
                 (emacs-hmm-node-detail node)
                 (emacs-hmm-node-tags node)
                 links
                 (emacs-hmm-node-bookmark node)
                 (emacs-hmm-node-todo node))
                (mapconcat (lambda (child)
                             (render child (1+ level)))
                           (emacs-hmm-node-children node)
                           "")))))
        (collect-ids tree)
        (let ((coding-system-for-write 'utf-8))
          (with-temp-file target
            (insert "<!-- -*- mode: emacs-hmm-markdown; -*- -->\n")
            (insert (render tree 1))))))
    (message "Copied %s -> %s" source target)
    target))

(defun emacs-hmm--open-visited-map-in-view (buffer display)
  "Open BUFFER's horizontal view using DISPLAY when it is a mind map file."
  (when (and emacs-hmm-open-view-on-visit
             (buffer-live-p buffer)
             (with-current-buffer buffer
               (and (derived-mode-p 'emacs-hmm-org-mode
                                    'emacs-hmm-markdown-mode)
                    (not (derived-mode-p 'emacs-hmm-view-mode))
                    (buffer-file-name)
                    (string-match-p
                     "\\.\\(?:org\\|md\\|markdown\\)\\'"
                     (buffer-file-name)))))
    (let ((view (emacs-hmm-view buffer t)))
      (funcall display view)
      view)))

(defun emacs-hmm--find-file-open-view (original &rest args)
  "Run ORIGINAL with ARGS, then show a mind map's horizontal view."
  (let ((result (apply original args)))
    (or (and (bufferp result)
             (emacs-hmm--open-visited-map-in-view
              result #'switch-to-buffer))
        result)))

(defun emacs-hmm--find-file-other-window-open-view (original &rest args)
  "Run ORIGINAL with ARGS, then show a mind map's horizontal view elsewhere."
  (let ((result (apply original args)))
    (or (and (bufferp result)
             (emacs-hmm--open-visited-map-in-view
              result #'switch-to-buffer-other-window))
        result)))

(defun emacs-hmm--find-file-other-frame-open-view (original &rest args)
  "Run ORIGINAL with ARGS, then show a mind map's horizontal view in a frame."
  (let ((result (apply original args)))
    (or (and (bufferp result)
             (emacs-hmm--open-visited-map-in-view
              result #'switch-to-buffer-other-frame))
        result)))

(advice-add 'find-file :around #'emacs-hmm--find-file-open-view)
(advice-add 'find-file-other-window :around
            #'emacs-hmm--find-file-other-window-open-view)
(advice-add 'find-file-other-frame :around
            #'emacs-hmm--find-file-other-frame-open-view)


;;; Horizontal tree view and commands

(defvar desktop-save-buffer)
(defvar desktop-buffer-mode-handlers)
(declare-function desktop-file-name "desktop" (filename dirname))

(defgroup emacs-hmm-view nil
  "Horizontal view for emacs-hmm."
  :group 'emacs-hmm
  :prefix "emacs-hmm-view-")

(defcustom emacs-hmm-view-max-label-width 36
  "Maximum label width in the horizontal view."
  :type 'integer
  :group 'emacs-hmm-view)

(defconst emacs-hmm-view--key-separator-regexp
  (concat "\\(?:"
          ":[ \t]+"
          "\\|[ \t]+-[ \t]+"
          "\\)")
  "Internal regexp for strict `A: B' and `A - B' key separators.")

(defcustom emacs-hmm-view-gap 6
  "Horizontal gap between a node and its children."
  :type 'integer
  :group 'emacs-hmm-view)

(defcustom emacs-hmm-view-line-spacing 1
  "Blank rows left between leaf nodes."
  :type 'integer
  :group 'emacs-hmm-view)

(defcustom emacs-hmm-view-auto-expand-child t
  "Whether moving to a folded node expands its immediate children.
Only one level is opened; deeper folded descendants stay folded."
  :type 'boolean
  :group 'emacs-hmm-view)

(defcustom emacs-hmm-view-autosave-on-switch t
  "Whether switching from an Org source buffer to the horizontal view saves it.
When non-nil, a modified Org source buffer is saved automatically before
the view is opened or synced, so the rendered details, tags, links and
IDs match the file on disk."
  :type 'boolean
  :group 'emacs-hmm-view)

(defcustom emacs-hmm-view-detail-view t
  "Whether view nodes show stored details inline as NODE: DETAIL."
  :type 'boolean
  :group 'emacs-hmm-view)

(defcustom emacs-hmm-view-detail-current-only t
  "Whether only the active view node shows its inline detail.
When non-nil, moving to another node moves the detail with it.  Set
to nil to show stored details under every node."
  :type 'boolean
  :group 'emacs-hmm-view)

(defcustom emacs-hmm-view-detail-max-lines 20
  "Maximum number of inline detail lines rendered under a node.
The last line is replaced with an ellipsis when truncated.  Set to nil
for no limit; `o' always shows the full detail."
  :type '(choice (const :tag "No limit" nil) integer)
  :group 'emacs-hmm-view)

(defcustom emacs-hmm-view-folded-count t
  "Whether folded nodes show a child/descendant counter beside `[+]'."
  :type 'boolean
  :group 'emacs-hmm-view)

(defcustom emacs-hmm-view-folded-count-scope 'descendants
  "What `emacs-hmm-view-folded-count' counts.
`descendants' counts every hidden node below the folded node;
`children' counts only its immediate children."
  :type '(choice (const :tag "All descendants" descendants)
                 (const :tag "Immediate children" children))
  :group 'emacs-hmm-view)

(defcustom emacs-hmm-view-folded-count-format "[+%d]"
  "Format string for a folded node's counter.
It must contain one `%d' conversion.  The default renders `[+3]'."
  :type 'string
  :group 'emacs-hmm-view)

(defcustom emacs-hmm-view-breadcrumb-parent t
  "Whether an over-wide view replaces ancestors with a breadcrumb node.
When the rendered tree is wider than the window, the parent chain of the
active node is shown as one pseudo node whose ancestor labels are
stacked vertically and joined by the normal `│` connector glyphs, so
the current node and its children fit without horizontal scrolling.
The connector rail ends at the last ancestor and continues below it to
branch the parent's children in source order.  Set to nil to keep the
full tree and scroll instead."
  :type 'boolean
  :group 'emacs-hmm-view)

(defcustom emacs-hmm-view-center-view t
  "Whether the whole horizontal view is padded and centred in the window.
When non-nil, the rendered tree (or link graph) is drawn with blank
margins on the left, right, top and bottom so the complete display is
centred, independent of which node is active.  Default on."
  :type 'boolean
  :group 'emacs-hmm-view)

(defcustom emacs-hmm-view-center-selected t
  "Whether the active node is always kept centred.
When non-nil, moving to a node or redrawing the view scrolls the
window both horizontally and vertically so the active node sits in the
middle of the horizontal window.  This applies in the normal tree and in the
link graph alike.  Default on."
  :type 'boolean
  :group 'emacs-hmm-view)

(defface emacs-hmm-view-active
  '((t :inherit hl-line :extend nil))
  "Face for the active node in the horizontal view."
  :group 'emacs-hmm-view)

(defface emacs-hmm-view-node
  '((t :inherit default))
  "Face for ordinary nodes in the horizontal view."
  :group 'emacs-hmm-view)

(defface emacs-hmm-view-key
  '((t :inherit font-lock-keyword-face :weight bold))
  "Face for the text before the first key separator in an view node label."
  :group 'emacs-hmm-view)

(defface emacs-hmm-view-detail
  '((t :inherit shadow :slant italic))
  "Face for stored detail/commentary lines in the horizontal view."
  :group 'emacs-hmm-view)

(defface emacs-hmm-view-bookmark
  '((t :inherit emacs-hmm-bookmark))
  "Face for bookmarked nodes in the horizontal view."
  :group 'emacs-hmm-view)

(defface emacs-hmm-view-todo
  '((t :foreground "red" :weight bold))
  "Face for TODO markers in the horizontal view."
  :group 'emacs-hmm-view)

(defface emacs-hmm-view-done
  '((t :foreground "green"))
  "Face for DONE markers in the horizontal view."
  :group 'emacs-hmm-view)

(defface emacs-hmm-view-root
  '((t :inherit bold))
  "Face for the root node in the horizontal view."
  :group 'emacs-hmm-view)

(defface emacs-hmm-view-connector
  '((t :inherit shadow))
  "Face for tree connectors in the horizontal view."
  :group 'emacs-hmm-view)

(defface emacs-hmm-view-marker
  '((t :inherit shadow))
  "Face for folded markers and navigation hints."
  :group 'emacs-hmm-view)

(cl-defstruct (emacs-hmm-view-node
               (:constructor emacs-hmm-view-node-create))
  "A visible node in the view layout."
  path label lines children x y w h label-h label-start todo)

(defvar-local emacs-hmm-view--active '(root)
  "Path of the active node.")

(defvar-local emacs-hmm-view--narrow-path nil
  "Path of the subtree root shown in this view, or nil for the whole map.")

(defvar-local emacs-hmm-view--ranges nil
  "Hash table mapping paths to their first/last buffer range.")

(defvar-local emacs-hmm-view--line-ranges nil
  "Hash table mapping paths to one buffer range per rendered line.")

(defvar-local emacs-hmm-view--nodes nil
  "Visible view nodes in the current layout.")

(defvar-local emacs-hmm-view--order nil
  "Visible view nodes ordered top-to-bottom.")

(defvar-local emacs-hmm-view--overlays nil
  "Overlays highlighting the active node, one per label line.")

(defvar-local emacs-hmm-view--overlay nil
  "First active-node overlay, retained for compatibility and tests.")

(defvar-local emacs-hmm-view--focus-canonical nil
  "Path whose focus state the collapse hash currently encodes.
Non-nil means only that path and its ancestors are open, so a later
focus can be applied incrementally.  Cleared by manual folding.")

(defvar-local emacs-hmm-view--visible-total 0
  "Number of visible nodes in the last draw.")

(defvar-local emacs-hmm-view--connector-cells nil
  "Grid cells that contain tree connectors during a draw.")

(defvar-local emacs-hmm-view--freeform nil
  "Non-nil when the horizontal view shows only marked subtrees.")

(defvar emacs-hmm-view--build-active nil
  "Active path used while building a layout for current-only details.")
(defconst emacs-hmm-view-max-expanded-nodes 40
  "Hard limit on the number of visible nodes in a view.")

(defvar emacs-hmm-view--node-budget nil
  "Remaining layout node budget during a build, or nil for unlimited.")

(defvar-local emacs-hmm-view--truncated nil
  "Non-nil when the last redraw omitted nodes at the node limit.")

(defvar-local emacs-hmm-view--source-file-state nil
  "On-disk state of the source file when the view was last refreshed.")

(defvar emacs-hmm--edit-occurrences nil
  "Per-level duplicate-label occurrences for the heading being edited.")

(defvar-local emacs-hmm-view--link-view nil
  "Active node path while the link graph is shown, or nil.")

(defvar-local emacs-hmm-view--view-window-size nil
  "Window (width . height) used for the last centred view.")

(defvar-local emacs-hmm-view--view-overflow nil
  "Cons of booleans: whether the view overflows horizontally/vertically.")

(defvar-local emacs-hmm-view--only-marked nil
  "Non-nil while building a freeform view.")

(defvar-local emacs-hmm-view--last-source-point nil
  "Source buffer point last synchronized with this horizontal view.")

(defvar-local emacs-hmm-view--last-source-path nil
  "Source heading path last synchronized with this horizontal view.")

(defvar emacs-hmm-view-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map special-mode-map)
    map)
  "Keymap for `emacs-hmm-view-mode'.")

(defun emacs-hmm-view--node-at-path (path)
  "Return the original emacs-hmm node at PATH."
  (emacs-hmm--node-at path))

(defun emacs-hmm-view--visible-count (collapsed &optional focus expand-prefix)
  "Count visible nodes under COLLAPSED state, stopping past the limit.
FOCUS, when non-nil, prunes branches outside that focus path.  When
EXPAND-PREFIX is non-nil, paths inside that subtree are treated as fully
expanded regardless of COLLAPSED so the limit can be checked early."
  (let* ((scope (emacs-hmm-view--scope-root))
         (limit emacs-hmm-view-max-expanded-nodes)
         (collapsed (or collapsed (make-hash-table :test 'equal)))
         (focus (and focus
                     (emacs-hmm-view--in-scope-p focus)
                     focus))
         (expand-prefix (and expand-prefix
                             (emacs-hmm-view--in-scope-p expand-prefix)
                             expand-prefix)))
    (cl-labels
        ((walk (node path)
           (if (or (and (not (and expand-prefix
                                   (emacs-hmm--path-prefix-p
                                    expand-prefix path)))
                         (gethash path collapsed))
                   (emacs-hmm--code-block-language
                    (emacs-hmm-node-label node))
                   (and focus
                        (not (emacs-hmm--path-prefix-p path focus))))
               1
             (let ((count 1)
                   (index 0))
               (catch 'limit
                 (dolist (child (emacs-hmm-node-children node))
                   (setq count
                         (+ count (walk child (append path (list index)))))
                   (when (> count limit)
                     (throw 'limit (1+ limit)))
                   (setq index (1+ index)))
                 count)))))
      (walk (emacs-hmm--node-at scope) scope))))
(defun emacs-hmm-view--scope-root ()
  "Return the root path of the tree currently displayed by this view."
  (or emacs-hmm-view--narrow-path emacs-hmm--root-path))

(defun emacs-hmm-view--in-scope-p (path)
  "Return non-nil when PATH is inside the current view scope."
  (or (null emacs-hmm-view--narrow-path)
      (emacs-hmm--path-prefix-p emacs-hmm-view--narrow-path path)))

(defun emacs-hmm-view--scoped-marked-paths ()
  "Return marked subtree roots inside the current view scope."
  (cl-remove-if-not #'emacs-hmm-view--in-scope-p
                    (emacs-hmm--marked-paths)))

(defun emacs-hmm-view--node-count (node)
  "Return the number of nodes in NODE's subtree.
The parser caches this on every node, so this is normally O(1)."
  (or (emacs-hmm-node-size node)
      (let ((count
             (if (emacs-hmm-node-children node)
                 (1+ (cl-loop for child in (emacs-hmm-node-children node)
                              sum (emacs-hmm-view--node-count child)))
               1)))
        (setf (emacs-hmm-node-size node) count)
        count)))

(defun emacs-hmm-view--path-chain (path)
  "Return the list of paths from the root down to PATH."
  (let (chain)
    (while path
      (push (copy-sequence path) chain)
      (setq path (butlast path)))
    chain))

(defun emacs-hmm-view--refocus (old new)
  "Move collapse state from a focus on OLD to one on NEW.
Return non-nil when visible branches actually changed."
  (let* ((old-chain (emacs-hmm-view--path-chain old))
         (new-chain (emacs-hmm-view--path-chain new))
         (common 0)
         (changed nil))
    (while (and (< common (length old-chain))
                (< common (length new-chain))
                (equal (nth common old-chain) (nth common new-chain)))
      (setq common (1+ common)))
    (dolist (p (nthcdr common old-chain))
      (let ((node (ignore-errors (emacs-hmm--node-at p))))
        (when (and node (emacs-hmm-node-children node))
          (unless (gethash p emacs-hmm--collapsed)
            (setq changed t))
          (puthash p t emacs-hmm--collapsed))))
    (dolist (p (nthcdr common new-chain))
      (when (gethash p emacs-hmm--collapsed)
        (setq changed t))
      (remhash p emacs-hmm--collapsed))
    (when (gethash emacs-hmm--root-path emacs-hmm--collapsed)
      (setq changed t)
      (remhash emacs-hmm--root-path emacs-hmm--collapsed))
    changed))

(defun emacs-hmm-view--emoji-char-p (char)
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

(defun emacs-hmm-view--strip-emoji (text)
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
          (if (emacs-hmm-view--emoji-char-p char)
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

(defun emacs-hmm-view--build-children (children path)
  "Build visible layout children under PATH in source order.
The focused or active path is built first so it survives the node cap."
  (let* ((focus (and emacs-hmm-view--focus-canonical
                     (not emacs-hmm-view--only-marked)
                     (emacs-hmm-view--in-scope-p
                      emacs-hmm-view--focus-canonical)
                     emacs-hmm-view--focus-canonical))
         (priority-path (or focus emacs-hmm-view--build-active))
         (priority-index
          (and priority-path
               (emacs-hmm--path-prefix-p path priority-path)
               (< (length path) (length priority-path))
               (nth (length path) priority-path)))
         (indices (cl-loop for _child in children
                           for i from 0
                           when (or (not emacs-hmm-view--only-marked)
                                    (and emacs-hmm--marked
                                         (gethash (append path (list i))
                                                  emacs-hmm--marked)))
                           collect i))
         (ordered (if (and priority-index
                           (memq priority-index indices))
                      (cons priority-index
                            (delq priority-index (copy-sequence indices)))
                    indices))
         (built nil))
    (dolist (i ordered)
      (let ((layout (emacs-hmm-view--build
                     (nth i children) (append path (list i)))))
        (when layout
          (push (cons i layout) built))))
    (mapcar #'cdr (sort built (lambda (a b) (< (car a) (car b)))))))

(defun emacs-hmm-view--build (node path &optional no-children)
  "Build a view layout node for NODE at PATH.
NO-CHILDREN renders the node as a leaf, used by the link graph.
A non-nil `emacs-hmm-view--node-budget' caps the total built nodes."
  (when (and emacs-hmm-view--node-budget
             (<= emacs-hmm-view--node-budget 0))
    (setq emacs-hmm-view--truncated t))
  (when (or (null emacs-hmm-view--node-budget)
            (> emacs-hmm-view--node-budget 0))
    (when emacs-hmm-view--node-budget
      (setq emacs-hmm-view--node-budget (1- emacs-hmm-view--node-budget)))
    (let* ((label (string-trim
                 (emacs-hmm-view--strip-emoji
                  (emacs-hmm-node-label node))))
         (node-labels (emacs-hmm--path-labels path))
         (ambiguous (emacs-hmm-view--labels-ambiguous-p path))
         (tags (if ambiguous
                   (emacs-hmm-node-tags node)
                 (and emacs-hmm--tags
                      (gethash node-labels emacs-hmm--tags))))
         (todo (if ambiguous
                   (emacs-hmm-node-todo node)
                 (and emacs-hmm--todo
                      (gethash node-labels emacs-hmm--todo))))
         (detail (and emacs-hmm-view-detail-view
                      (or (not emacs-hmm-view-detail-current-only)
                          (equal path (or emacs-hmm-view--build-active
                                          emacs-hmm-view--active)))
                      (if ambiguous
                          (emacs-hmm-node-detail node)
                        (and emacs-hmm--details
                             (gethash node-labels emacs-hmm--details)))))
         (children (emacs-hmm-node-children node))
         (focus (and emacs-hmm-view--focus-canonical
                     (not emacs-hmm-view--only-marked)
                     (emacs-hmm-view--in-scope-p
                      emacs-hmm-view--focus-canonical)
                     emacs-hmm-view--focus-canonical))
         (in-focus (or (null focus)
                       (emacs-hmm--path-prefix-p path focus)))
         (collapsed (or (gethash path emacs-hmm--collapsed)
                        (not in-focus)))
         (language (emacs-hmm--code-block-language label))
         (lines (if language
                    (cons label
                          (mapcar (lambda (child)
                                    (emacs-hmm-view--strip-emoji
                                     (emacs-hmm--code-line-text
                                      (emacs-hmm-node-label child))))
                                  children))
                  (emacs-hmm--wrap-text label emacs-hmm-view-max-label-width)))
         (visible (unless (or collapsed language no-children)
                    (emacs-hmm-view--build-children children path)))
         (layout (emacs-hmm-view-node-create
                  :path path :label label :lines lines :children visible
                  :todo todo)))
    (when todo
      (setcar lines (concat todo " " (car lines)))
      (setf (emacs-hmm-view-node-lines layout) lines))
    (when (and emacs-hmm--marked
               (gethash path emacs-hmm--marked))
      (setq lines (cons (concat "* " (car lines)) (cdr lines)))
      (setf (emacs-hmm-view-node-lines layout) lines))
    (when tags
      (let ((suffix (emacs-hmm-view--strip-emoji
                     (emacs-hmm--tag-suffix tags path))))
        (if language
            (setcar lines (concat (car lines) suffix))
          (setcar (last lines) (concat (car (last lines)) suffix)))
        (setf (emacs-hmm-view-node-lines layout) lines)))
    (when (and collapsed children (not language) (not no-children))
      (let* ((count (if (eq emacs-hmm-view-folded-count-scope 'children)
                        (length children)
                      (1- (emacs-hmm-view--node-count node))))
             (marker (if emacs-hmm-view-folded-count
                         (format emacs-hmm-view-folded-count-format count)
                       "[+]"))
             (copy (copy-sequence lines)))
        (setcar (last copy) (concat (car (last copy)) " " marker))
        (setf (emacs-hmm-view-node-lines layout) copy)))
    (let* ((lines (emacs-hmm-view-node-lines layout))
           (label-h (length lines))
           (link-count (length (emacs-hmm--node-links node-labels)))
           (label-start (if (> link-count 0) 1 0)))
      (when (> link-count 0)
        (setq lines
              (cons (format "%d link%s" link-count
                            (if (= link-count 1) "" "s"))
                    lines)))
      (when (and detail (not language)
                 (not (string-empty-p (string-trim detail))))
        (let ((width (max 10 (- emacs-hmm-view-max-label-width 2)))
              (detail-lines nil))
          (dolist (raw (split-string (string-trim detail) "\n"))
            (let ((clean (emacs-hmm-view--strip-emoji raw)))
              (unless (string-empty-p clean)
                (dolist (line (emacs-hmm--wrap-text clean width))
                  (push (concat "  " line) detail-lines)))))
          (setq detail-lines (nreverse detail-lines))
          (when (and emacs-hmm-view-detail-max-lines
                     (> (length detail-lines)
                        emacs-hmm-view-detail-max-lines))
            (setq detail-lines
                  (if (<= emacs-hmm-view-detail-max-lines 0)
                      nil
                    (append (cl-subseq
                             detail-lines 0
                             (1- emacs-hmm-view-detail-max-lines))
                            (list "  …")))))
          (setq lines (append lines detail-lines))))
      (setf (emacs-hmm-view-node-label-h layout) label-h
            (emacs-hmm-view-node-label-start layout) label-start
            (emacs-hmm-view-node-lines layout) lines))
    (setf (emacs-hmm-view-node-w layout)
          (cl-loop for line in (emacs-hmm-view-node-lines layout)
                   maximize (string-width line)))
    (setf (emacs-hmm-view-node-h layout)
          (length (emacs-hmm-view-node-lines layout)))
    layout)))

(defun emacs-hmm-view--flatten (node)
  "Return NODE and all of its visible descendants."
  (cons node (cl-mapcan #'emacs-hmm-view--flatten
                        (emacs-hmm-view-node-children node))))

(defun emacs-hmm-view--assign-x (node x)
  "Assign X to NODE and its children."
  (setf (emacs-hmm-view-node-x node) x)
  (let ((child-x (+ x (emacs-hmm-view-node-w node) emacs-hmm-view-gap)))
    (dolist (child (emacs-hmm-view-node-children node))
      (emacs-hmm-view--assign-x child child-x))))

(defun emacs-hmm-view--assign-y (node y)
  "Assign Y to NODE and its children, returning the next free row."
  (if (null (emacs-hmm-view-node-children node))
      (progn
        (setf (emacs-hmm-view-node-y node) y)
        (+ y (emacs-hmm-view-node-h node) emacs-hmm-view-line-spacing))
    (let ((next y))
      (let ((offset (or (emacs-hmm-view-node-label-start node) 0))
            (child-start (+ y (or (emacs-hmm-view-node-label-start node) 0))))
      (dolist (child (emacs-hmm-view-node-children node))
        (setq next (emacs-hmm-view--assign-y child child-start))
        (setq child-start next))
      (let* ((first (car (emacs-hmm-view-node-children node)))
             (last (car (last (emacs-hmm-view-node-children node))))
             (top (emacs-hmm-view--connector-row first))
             (bottom (emacs-hmm-view--connector-row last))
             (wanted (/ (+ top bottom) 2))
             )
        (setf (emacs-hmm-view-node-y node)
              (max y (- wanted offset)))
        (max next (+ (emacs-hmm-view-node-y node)
                     (emacs-hmm-view-node-h node)
                     emacs-hmm-view-line-spacing)))))))

(defun emacs-hmm-view--grid-put (grid x y char &optional connector)
  "Put CHAR at X, Y in GRID when in bounds.
CHAR may be a character or a one-character string.  When CONNECTOR is
non-nil, remember the cell for connector fontification."
  (when (and (>= x 0) (>= y 0)
             (< y (length grid))
             (< x (length (aref grid y))))
    (aset (aref grid y) x (if (characterp char) char (aref char 0)))
    (when connector
      (push (cons x y) emacs-hmm-view--connector-cells))))

(defun emacs-hmm-view--grid-hline (grid x1 x2 y char)
  "Draw CHARS from X1 to X2 at Y in GRID."
  (let ((x (min x1 x2))
        (end (max x1 x2)))
    (while (<= x end)
      (emacs-hmm-view--grid-put grid x y char t)
      (setq x (1+ x)))))

(defun emacs-hmm-view--grid-vline (grid x y1 y2 char)
  "Draw CHARS from Y1 to Y2 at X in GRID."
  (let ((y (min y1 y2))
        (end (max y1 y2)))
    (while (<= y end)
      (emacs-hmm-view--grid-put grid x y char t)
      (setq y (1+ y)))))

(defun emacs-hmm-view--connector-row (node)
  "Return the row where NODE's connector attaches.
Every node attaches on its first label line, even when a link-count
metadata line sits above the label or details sit below it."
  (+ (emacs-hmm-view-node-y node)
     (or (emacs-hmm-view-node-label-start node) 0)))

(defun emacs-hmm-view--connector-cell (left right up down)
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

(defun emacs-hmm-view--draw-connectors (grid node)
  "Draw NODE's connectors into GRID."
  (let ((children (emacs-hmm-view-node-children node)))
    (when children
      (let* ((pseudo (null (emacs-hmm-view-node-path node)))
             (parent-x (emacs-hmm-view-node-x node))
             (parent-w (emacs-hmm-view-node-w node))
             (parent-y (emacs-hmm-view--connector-row node))
             (mids (mapcar #'emacs-hmm-view--connector-row children))
             (bottom (apply #'max mids)))
        (if pseudo
            (let* ((rail (+ parent-x parent-w -1))
                   (rail-bottom (max bottom
                                     (+ (emacs-hmm-view-node-y node)
                                        (emacs-hmm-view-node-h node) -1))))
              ;; One rail down the breadcrumb, continuing below D to
              ;; branch each child in source order.
              (emacs-hmm-view--grid-vline
               grid rail (emacs-hmm-view-node-y node) rail-bottom "│")
              (cl-loop for child in children
                       for mid in mids
                       do (emacs-hmm-view--grid-hline
                           grid (1+ rail)
                           (1- (emacs-hmm-view-node-x child))
                           mid "─")
                       do (emacs-hmm-view--grid-put
                           grid rail mid
                           (emacs-hmm-view--connector-cell
                            nil t
                            (> mid (emacs-hmm-view-node-y node))
                            (< mid rail-bottom))
                           t)))
          (let* ((trunk (+ parent-x parent-w 2))
                 (top (apply #'min mids))
                 (bottom (apply #'max mids))
                 (line-index (max 0 (- parent-y
                                       (emacs-hmm-view-node-y node))))
                 (connector-line (nth line-index
                                      (emacs-hmm-view-node-lines node)))
                 (connector-width
                  (min parent-w (string-width (or connector-line "")))))
            (emacs-hmm-view--grid-vline grid trunk top bottom "│")
            (emacs-hmm-view--grid-hline grid (+ parent-x connector-width)
                                        (1- trunk) parent-y "─")
            (cl-loop for child in children
                     for mid in mids
                     do (emacs-hmm-view--grid-hline
                         grid (1+ trunk) (1- (emacs-hmm-view-node-x child))
                         mid "─"))
            (dolist (row (delete-dups (cons parent-y (copy-sequence mids))))
              (emacs-hmm-view--grid-put
               grid trunk row
               (emacs-hmm-view--connector-cell
                (= row parent-y)
                (memq row mids)
                (> row top)
                (< row bottom))
               t))))))))

(defun emacs-hmm-view--draw-node (grid node)
  "Draw NODE's label into GRID."
  (let ((x (emacs-hmm-view-node-x node))
        (y (emacs-hmm-view-node-y node)))
    (cl-loop for line in (emacs-hmm-view-node-lines node)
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

(defun emacs-hmm-view--key-prefix-end (line)
  "Return the end position of the key prefix in LINE, or nil.
The key prefix is the non-empty text before the first separator
matching `emacs-hmm-view-key-separator-regexp', with trailing
whitespace excluded.  Only `A: B' and `A - B' forms with a non-empty
value are accepted, so labels like \"a --\" or \"a || b\" are not colored.
Labels containing brackets or parentheses are not treated as
key/value labels."
  (unless (string-match-p "[][()]" line)
    (let ((start (string-match emacs-hmm-view--key-separator-regexp line)))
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

(defun emacs-hmm-view--tag-offset (line)
  "Return the start index of the tag face property in LINE, or nil."
  (let ((i 0)
        (len (length line))
        found)
    (while (and (< i len) (null found))
      (let ((face (get-text-property i 'face line)))
        (if (or (eq face 'emacs-hmm-tag)
                (and (listp face) (memq 'emacs-hmm-tag face)))
            (setq found i)
          (setq i (next-single-property-change i 'face line len)))))
    found))

(defun emacs-hmm-view--row-offsets (grid)
  "Return start buffer positions for each row in GRID."
  (let ((offset 1)
        (offsets (make-vector (length grid) 1)))
    (dotimes (row (length grid))
      (aset offsets row offset)
      (setq offset (+ offset (length (aref grid row)) 1)))
    offsets))

(defun emacs-hmm-view--draw (nodes height active &optional centered)
  "Draw NODES into the current buffer and activate ACTIVE.
With CENTERED, pad the graph into a centered modal panel."
  (let* ((graph-width (max 1 (cl-loop for node in nodes
                                      maximize (+ (emacs-hmm-view-node-x node)
                                                  (emacs-hmm-view-node-w node)))))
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
    (setq emacs-hmm-view--view-overflow
          (and centered (cons (not fits-width) (not fits-height))))
    (when centered
      (setq emacs-hmm-view--view-window-size
            (and window (cons (window-body-width window)
                              (window-body-height window)))))
    (when (> pad-left 0)
      (dolist (node nodes)
        (setf (emacs-hmm-view-node-x node)
              (+ (emacs-hmm-view-node-x node) pad-left))))
    (when (> pad-top 0)
      (dolist (node nodes)
        (setf (emacs-hmm-view-node-y node)
              (+ (emacs-hmm-view-node-y node) pad-top))))
    (setq emacs-hmm-view--connector-cells nil
          emacs-hmm-view--visible-total
          (length (cl-remove-if-not #'emacs-hmm-view-node-path nodes)))
    (dolist (node nodes)
      (emacs-hmm-view--draw-connectors grid node))
    (dolist (node nodes)
      (emacs-hmm-view--draw-node grid node))
    (setq offsets (emacs-hmm-view--row-offsets grid))
    (dolist (node nodes)
      (let* ((path (emacs-hmm-view-node-path node))
             (x (emacs-hmm-view-node-x node))
             (y (emacs-hmm-view-node-y node))
             (lines (emacs-hmm-view-node-lines node))
             (label-h (emacs-hmm-view-node-label-h node))
             (label-start (emacs-hmm-view-node-label-start node))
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
        (let* ((node-labels (and path (emacs-hmm--path-labels path)))
               (bookmark-entry (and path emacs-hmm--bookmarks
                                    (gethash node-labels emacs-hmm--bookmarks)))
               (bookmarked (and path bookmark-entry
                                (equal (emacs-hmm--bookmark-path
                                        node-labels bookmark-entry)
                                       path)))
               (face (cond
                      (bookmarked 'emacs-hmm-view-bookmark)
                      ((equal path (emacs-hmm-view--scope-root))
                       'emacs-hmm-view-root)
                      (t 'emacs-hmm-view-node))))
          (cl-loop for range in line-list
                   for index from 0
                   do (push (list (car range) (cdr range) path
                                  (cond
                                   ((< index label-start)
                                    face)
                                   ((>= index (+ label-start label-h))
                                    'emacs-hmm-view-detail)
                                   ((and (null path)
                                         (string= "│"
                                                  (string-trim
                                         (nth index lines))))
                                    'emacs-hmm-view-connector)
                                   (t face)))
                            spans))
          (when path
            (cl-loop for line in lines
                     for range in line-list
                     for offset = (emacs-hmm-view--tag-offset line)
                     when offset
                     do (push (list (+ (car range) offset)
                                    (cdr range)
                                    path)
                              tag-spans)))
          (when (and path (emacs-hmm-view-node-todo node))
            (let* ((todo (emacs-hmm-view-node-todo node))
                   (line (nth label-start lines))
                   (offset (or (string-match (regexp-quote todo) line) 0))
                   (start (+ (aref offsets (+ y label-start)) x offset)))
              (push (list start (+ start (length todo)) path
                          (if (equal todo "DONE")
                              'emacs-hmm-view-done
                            'emacs-hmm-view-todo))
                    todo-spans)))
        (when path
          (let* ((label-lines (cl-subseq lines label-start
                                         (+ label-start (max 1 label-h))))
                 (separator-line
                  (and (emacs-hmm-view--key-prefix-end
                        (emacs-hmm-view-node-label node))
                       (cl-position-if #'emacs-hmm-view--key-prefix-end
                                       label-lines))))
          (when separator-line
            (let ((key-end (emacs-hmm-view--key-prefix-end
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
    (mapc #'delete-overlay emacs-hmm-view--overlays)
    (setq emacs-hmm-view--overlays nil
          emacs-hmm-view--overlay nil)
    (let ((inhibit-read-only t))
      (erase-buffer)
      (insert (mapconcat (lambda (row) (concat (aref grid row)))
                         (number-sequence 0 (1- height)) "\n"))
      (insert "\n")
      (dolist (span spans)
        (put-text-property (nth 0 span) (nth 1 span)
                           'face (nth 3 span))
        (put-text-property (nth 0 span) (nth 1 span)
                           'emacs-hmm-view-path (nth 2 span))
        (put-text-property (nth 0 span) (nth 1 span)
                           'emacs-hmm-path (nth 2 span)))
      (dolist (cell emacs-hmm-view--connector-cells)
        (let ((pos (+ (aref offsets (cdr cell)) (car cell))))
          (unless (get-text-property pos 'emacs-hmm-view-path)
            (put-text-property pos (1+ pos)
                               'face 'emacs-hmm-view-connector))))
      (dolist (span key-spans)
        (let ((base (get-text-property (car span) 'face)))
          (put-text-property
           (car span) (cdr span) 'face
           (cons 'emacs-hmm-view-key
                 (if (listp base) base (list base))))))
      (dolist (span tag-spans)
        (let ((base (get-text-property (nth 0 span) 'face)))
          (put-text-property
           (nth 0 span) (nth 1 span) 'face
           (cons 'emacs-hmm-tag
                 (if (listp base) base (list base))))))
      (dolist (span todo-spans)
        (put-text-property (nth 0 span) (nth 1 span)
                           'face (nth 3 span))))
    (setq emacs-hmm-view--ranges ranges
          emacs-hmm-view--line-ranges line-ranges
          emacs-hmm-view--nodes nodes
          emacs-hmm-view--order (sort (cl-remove-if-not
                                       #'emacs-hmm-view-node-path
                                       (copy-sequence nodes))
                                      (lambda (a b)
                                        (if (= (emacs-hmm-view-node-y a)
                                               (emacs-hmm-view-node-y b))
                                            (< (emacs-hmm-view-node-x a)
                                               (emacs-hmm-view-node-x b))
                                          (< (emacs-hmm-view-node-y a)
                                             (emacs-hmm-view-node-y b))))))
    (let* ((scope-root (emacs-hmm-view--scope-root))
           (path (or (and active (gethash active ranges) active)
                     (and (gethash scope-root ranges) scope-root)
                     (emacs-hmm-view-node-path (car nodes)))))
      (setq emacs-hmm-view--active path)
      (emacs-hmm-view--apply-active path)
      (let ((range (gethash path ranges)))
        (goto-char (car range))
        (when emacs-hmm-view-center-selected
          (emacs-hmm-view--center)))))
  (setq header-line-format (emacs-hmm-view--header)))

(defun emacs-hmm-view--path-lessp (a b)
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

(defun emacs-hmm-view--redraw-freeform (&optional keep-path)
  "Redraw only the marked subtrees, keeping KEEP-PATH active if possible."
  (setq emacs-hmm-view--truncated nil)
  (let* ((active (or keep-path emacs-hmm-view--active
                     (emacs-hmm-view--scope-root)))
         (emacs-hmm-view--build-active active)
         (paths (sort (emacs-hmm-view--scoped-marked-paths)
                      #'emacs-hmm-view--path-lessp))
         (emacs-hmm-view--only-marked t)
         (roots (let ((emacs-hmm-view--node-budget
                       emacs-hmm-view-max-expanded-nodes))
                  (delq nil
                        (cl-loop for path in paths
                                 for node = (ignore-errors
                                              (emacs-hmm--node-at path))
                                 when node
                                 collect (emacs-hmm-view--build
                                          node path)))))
         (height 0))
    (dolist (root roots)
      (emacs-hmm-view--assign-x root 0)
      (setq height (emacs-hmm-view--assign-y root height)))
    (emacs-hmm-view--draw (cl-mapcan #'emacs-hmm-view--flatten roots)
                          height active emacs-hmm-view-center-view)))

(defun emacs-hmm-view--redraw-link (&optional keep-path active)
  "Redraw the link graph rooted at the link-view node.
KEEP-PATH is used when there is no explicit link-view root; ACTIVE is
the node to highlight and to show details for."
  (setq emacs-hmm-view--truncated nil)
  (let* ((path (or emacs-hmm-view--link-view keep-path))
         (active (or active path))
         (node (ignore-errors (emacs-hmm--node-at path))))
    (if (null node)
        (progn
          (setq emacs-hmm-view--link-view nil)
          (emacs-hmm-view--redraw nil))
      (let* ((emacs-hmm-view--build-active active)
             (labels (emacs-hmm--path-labels path))
             (emacs-hmm-view--node-budget
              emacs-hmm-view-max-expanded-nodes)
             (root (emacs-hmm-view--build node path t))
             (children nil))
        (dolist (other (emacs-hmm--node-links labels))
          (let ((other-path (ignore-errors
                              (emacs-hmm--path-for-labels other))))
            (when (and other-path
                       (not (equal other-path path))
                       (emacs-hmm-view--in-scope-p other-path))
              (let ((other-node (ignore-errors
                                  (emacs-hmm--node-at other-path))))
                (when other-node
                  (let ((child (emacs-hmm-view--build
                                other-node other-path t)))
                    (when child
                      (push child children))))))))
        (setf (emacs-hmm-view-node-children root) (nreverse children))
        (setq emacs-hmm-view--link-view path)
        (emacs-hmm-view--assign-x root 0)
        (let ((height (emacs-hmm-view--assign-y root 0)))
          (emacs-hmm-view--draw (emacs-hmm-view--flatten root) height active
                                 emacs-hmm-view-center-view))))))
(defun emacs-hmm-view--graph-width (root)
  "Assign x positions under ROOT and return the rendered width."
  (emacs-hmm-view--assign-x root 0)
  (cl-loop for node in (emacs-hmm-view--flatten root)
           maximize (+ (emacs-hmm-view-node-x node)
                       (emacs-hmm-view-node-w node))))

(defun emacs-hmm-view--breadcrumb-tree (path)
  "Return a display root that summarises PATH's ancestors as one node.
The pseudo parent keeps every child of the real parent, so PATH's
siblings remain visible next to the active node."
  (let* ((scope (emacs-hmm-view--scope-root))
         (labels (nthcdr (1- (length scope))
                         (emacs-hmm--path-labels path)))
         (parent-path (butlast path))
         (parent (ignore-errors (emacs-hmm--node-at parent-path)))
         (crumb (mapconcat (lambda (label)
                             (emacs-hmm-view--strip-emoji label))
                           (butlast labels) " > "))
         (lines nil)
         (children
          (if parent
              (emacs-hmm-view--build-children
               (emacs-hmm-node-children parent) parent-path)
            (let ((layout (emacs-hmm-view--build
                           (emacs-hmm--node-at path) path)))
              (when layout (list layout))))))
    (dolist (label (butlast labels))
      (when lines
        (push "" lines))
      (let ((clean (emacs-hmm-view--strip-emoji label)))
        (dolist (line (or (emacs-hmm--wrap-text
                           clean emacs-hmm-view-max-label-width)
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
    (emacs-hmm-view-node-create
     :path nil
     :label crumb
     :lines lines
     :w (+ 2 (cl-loop for line in lines maximize (string-width line)))
     :h (length lines)
     :label-h (length lines)
     :label-start 0
     :children children)))

(defun emacs-hmm-view--assign-y-breadcrumb (root)
  "Assign ROOT and its children with the first child on D's row.
Children keep their source order and stack downward, so the breadcrumb
rail is never crossed by sibling branches."
  (setf (emacs-hmm-view-node-y root) 0)
  (let ((next (1- (max 1 (emacs-hmm-view-node-h root)))))
    (dolist (child (emacs-hmm-view-node-children root))
      (setq next (emacs-hmm-view--assign-y child next)))
    (max next (emacs-hmm-view-node-h root))))

(defun emacs-hmm-view--redraw (&optional keep-path)
  "Redraw the horizontal view, keeping KEEP-PATH active when possible."
  (unless emacs-hmm--tree
    (user-error "No mind map loaded"))
  (setq emacs-hmm-view--truncated nil)
  (cond
   (emacs-hmm-view--link-view
    (emacs-hmm-view--redraw-link nil emacs-hmm-view--active))
   ((and emacs-hmm-view--freeform
         (emacs-hmm-view--scoped-marked-paths))
    (emacs-hmm-view--redraw-freeform keep-path))
   (t
    (when (and emacs-hmm-view--freeform
               (null (emacs-hmm-view--scoped-marked-paths)))
      (setq emacs-hmm-view--freeform nil))
    (let* ((scope (emacs-hmm-view--scope-root))
           (active (or (and keep-path
                            (emacs-hmm-view--in-scope-p keep-path)
                            (ignore-errors
                              (emacs-hmm--node-at keep-path) t)
                            keep-path)
                       (and emacs-hmm-view--active
                            (emacs-hmm-view--in-scope-p emacs-hmm-view--active)
                            (ignore-errors
                              (emacs-hmm--node-at emacs-hmm-view--active) t)
                            emacs-hmm-view--active)
                       scope))
           (emacs-hmm-view--build-active active)
           (root (let ((emacs-hmm-view--node-budget
                        emacs-hmm-view-max-expanded-nodes))
                   (emacs-hmm-view--build (emacs-hmm--node-at scope) scope)))
           (window (get-buffer-window (current-buffer) t))
           (avail-width (if window (window-body-width window) 80)))
      (emacs-hmm-view--assign-x root 0)
      (when (and emacs-hmm-view-breadcrumb-parent
                 (not (equal active scope))
                 (> (emacs-hmm-view--graph-width root) avail-width))
        (let ((emacs-hmm-view--node-budget
               emacs-hmm-view-max-expanded-nodes))
          (setq root (emacs-hmm-view--breadcrumb-tree active))))
      (emacs-hmm-view--assign-x root 0)
      (let* ((nodes (emacs-hmm-view--flatten root))
             (height (if (null (emacs-hmm-view-node-path root))
                         (emacs-hmm-view--assign-y-breadcrumb root)
                       (emacs-hmm-view--assign-y root 0))))
        (emacs-hmm-view--draw nodes height active
                              emacs-hmm-view-center-view))))))

(defun emacs-hmm-view--center ()
  "Centre the active node in its window, horizontally and vertically."
  (interactive)
  (when-let* ((window (get-buffer-window (current-buffer) t)))
    (let* ((overflow emacs-hmm-view--view-overflow)
           (scroll-x (or (not emacs-hmm-view-center-view)
                         (car overflow)))
           (scroll-y (or (not emacs-hmm-view-center-view)
                         (cdr overflow)))
           (column (current-column))
           (width (window-body-width window))
           (scroll (max 0 (- column (/ width 2)))))
      (when scroll-x
        (set-window-hscroll window scroll))
      (when scroll-y
        (with-selected-window window
          (recenter))))))

(defun emacs-hmm-view-toggle-detail-view ()
  "Toggle inline details in the horizontal view."
  (interactive)
  (setq-local emacs-hmm-view-detail-view
              (not emacs-hmm-view-detail-view))
  (emacs-hmm-view--redraw emacs-hmm-view--active)
  (message "Inline details %s"
           (if emacs-hmm-view-detail-view "shown" "hidden")))

(defun emacs-hmm-view-toggle-detail-current ()
  "Toggle whether inline details are shown only for the active node."
  (interactive)
  (setq-local emacs-hmm-view-detail-current-only
              (not emacs-hmm-view-detail-current-only))
  (emacs-hmm-view--redraw emacs-hmm-view--active)
  (message "Details %s"
           (if emacs-hmm-view-detail-current-only
               "shown for the active node only"
             "shown for every node")))

(defun emacs-hmm-view--recenter-view ()
  "Redraw a padded view when its window changes size."
  (when (and emacs-hmm-view-center-view
             (get-buffer-window (current-buffer) t))
    (let* ((window (get-buffer-window (current-buffer) t))
           (size (cons (window-body-width window)
                       (window-body-height window))))
      (unless (equal size emacs-hmm-view--view-window-size)
        (emacs-hmm-view--redraw emacs-hmm-view--active)))))

(defun emacs-hmm-view--header ()
  "Return the header line for the horizontal view."
  (let* ((path emacs-hmm-view--active)
         (scope-node (ignore-errors
                       (emacs-hmm--node-at (emacs-hmm-view--scope-root))))
         (total (if scope-node
                    (emacs-hmm-view--node-count scope-node)
                  (emacs-hmm-view--node-count emacs-hmm--tree))))
    (format " %s    %d/%d nodes · horizontal%s"
            (if path
                (emacs-hmm-view--strip-emoji (emacs-hmm--breadcrumb path))
              "—")
            emacs-hmm-view--visible-total
            total
            (concat
             (if (and path (gethash path emacs-hmm--collapsed))
                 " · folded"
               "")
             (if emacs-hmm-view--freeform
                 " · freeform"
               "")
             (if emacs-hmm-view-detail-view
                 " · details"
               " · details hidden")
             (if emacs-hmm-view--link-view
                 " · link graph"
               "")
             (if emacs-hmm-view--narrow-path
                 " · narrowed"
               "")
             (if emacs-hmm-view--truncated
                 " · limited"
               "")))))

(defun emacs-hmm-view--path-at-point ()
  "Return the node path at point in the horizontal view."
  (or (get-text-property (point) 'emacs-hmm-view-path)
      (and (> (point) (point-min))
           (get-text-property (1- (point)) 'emacs-hmm-view-path))))

(defun emacs-hmm-view--apply-active (path)
  "Highlight only PATH's label text, one overlay per rendered line."
  (mapc #'delete-overlay emacs-hmm-view--overlays)
  (setq emacs-hmm-view--overlays nil
        emacs-hmm-view--overlay nil)
  (dolist (range (gethash path emacs-hmm-view--line-ranges))
    (let ((overlay (make-overlay (car range) (cdr range))))
      (overlay-put overlay 'face 'emacs-hmm-view-active)
      (overlay-put overlay 'priority 2)
      (push overlay emacs-hmm-view--overlays)
      (unless emacs-hmm-view--overlay
        (setq emacs-hmm-view--overlay overlay))))
  (setq emacs-hmm-view--overlays (nreverse emacs-hmm-view--overlays)))

(defun emacs-hmm-view--inline-detail-p (path)
  "Return non-nil when PATH displays inline detail text."
  (and emacs-hmm-view-detail-view
       emacs-hmm-view-detail-current-only
       emacs-hmm--details
       path
       (let* ((node (ignore-errors (emacs-hmm--node-at path)))
              (detail (and node
                           (gethash (emacs-hmm--path-labels path)
                                    emacs-hmm--details))))
         (and node
              detail
              (not (emacs-hmm--code-block-language
                    (emacs-hmm-node-label node)))
              (not (string-empty-p (string-trim detail)))))))

(defun emacs-hmm-view--update-overlay ()
  "Move the active-node overlay to the node at point."
  (emacs-hmm-view--ensure-point-on-node)
  (let ((path (emacs-hmm-view--path-at-point)))
    (when (and path (not (equal path emacs-hmm-view--active)))
      (let ((old emacs-hmm-view--active))
        (setq emacs-hmm-view--active path)
        (emacs-hmm-view--apply-active path)
        (setq header-line-format (emacs-hmm-view--header))
        (when (and emacs-hmm-view-detail-view
                   emacs-hmm-view-detail-current-only
                   (or (emacs-hmm-view--inline-detail-p old)
                       (emacs-hmm-view--inline-detail-p path)))
          (if emacs-hmm-view--link-view
              (emacs-hmm-view--redraw-link emacs-hmm-view--link-view path)
            (emacs-hmm-view--redraw path))))
      (when emacs-hmm-view-center-selected
        (emacs-hmm-view--center)))))

(defun emacs-hmm-view--sync-from-source-point (&rest _ignore)
  "Focus the source Org heading at point when switching to this view."
  (when (and (buffer-live-p emacs-hmm--source)
             (emacs-hmm--structured-source-p emacs-hmm--source)
             (not emacs-hmm-view--link-view)
             (not emacs-hmm-view--freeform))
    (let ((source-point (with-current-buffer emacs-hmm--source
                          (point)))
          (modified (emacs-hmm--source-unsaved-p emacs-hmm--source)))
      (when modified
        (emacs-hmm-view--maybe-save-source emacs-hmm--source))
      ;; The common case: the source buffer has not changed and point
      ;; is exactly where it was.  Skip the full source scan entirely.
      (unless (and (not modified)
                   (equal source-point
                          emacs-hmm-view--last-source-point))
        (let ((path (with-current-buffer emacs-hmm--source
                      (emacs-hmm--org-point-path))))
          (setq emacs-hmm-view--last-source-point source-point)
          ;; Edits before source point shift its integer position even
          ;; though it is still on the same heading.  Compare heading
          ;; paths, not raw buffer positions.
          (unless (equal path emacs-hmm-view--last-source-path)
            (setq emacs-hmm-view--last-source-path path)
            (when (and path
                       (ignore-errors (emacs-hmm--node-at path) t)
                       (emacs-hmm-view--in-scope-p path)
                       (not (equal path emacs-hmm-view--active)))
              (setq emacs-hmm-view--active path
                    emacs-hmm--collapsed (make-hash-table :test 'equal)
                    emacs-hmm-view--focus-canonical path)
              (emacs-hmm--focus-path path)
              (emacs-hmm-view--redraw path)
              (emacs-hmm-view--goto-path path))))))))

(defun emacs-hmm-view--maybe-save-source (source)
  "Save modified Org SOURCE buffer when autosave-on-switch is enabled."
  (when (and emacs-hmm-view-autosave-on-switch
             (buffer-live-p source)
             (buffer-modified-p source)
             (buffer-file-name source)
             (emacs-hmm--structured-source-p source))
    (if (emacs-hmm--pending-save-p source)
        (emacs-hmm--flush-source-buffer source)
      (with-current-buffer source (save-excursion
        (save-buffer))))))

(defun emacs-hmm-view--ensure-point-on-node ()
  "Move point onto a node when it is in padding or other non-node text."
  (unless (emacs-hmm-view--path-at-point)
    (let* ((active (or emacs-hmm-view--active
                       (emacs-hmm-view--scope-root)))
           (range (or (gethash active emacs-hmm-view--ranges)
                      (gethash (emacs-hmm-view--scope-root)
                               emacs-hmm-view--ranges)
                      (let ((first (car emacs-hmm-view--order)))
                        (and first
                             (gethash (emacs-hmm-view-node-path first)
                                      emacs-hmm-view--ranges))))))
      (when range
        (goto-char (car range))))))

(defun emacs-hmm-view--auto-expand-child (path)
  "Focus PATH's branch when auto-expansion is enabled.
Open PATH's immediate children and fold sibling branches, so only the
active path is open.  Return non-nil only when visible branches changed."
  (when (and emacs-hmm-view-auto-expand-child
             (not (equal path emacs-hmm-view--active)))
    (let ((changed
           (if emacs-hmm-view--focus-canonical
               (emacs-hmm-view--refocus
                emacs-hmm-view--focus-canonical path)
             (emacs-hmm--focus-path path)
             t)))
      (setq emacs-hmm-view--focus-canonical path)
      changed)))

(defun emacs-hmm-view--goto-path (path &optional no-center)
  "Move point to PATH and make it active.
When `emacs-hmm-view-auto-expand-child' is non-nil, a folded target is
expanded one level first."
  (unless (emacs-hmm-view--in-scope-p path)
    (user-error "Node is outside the narrowed subtree"))
  (unless emacs-hmm-view--link-view
    (when (emacs-hmm-view--auto-expand-child path)
      (emacs-hmm-view--redraw path)))
  (when (and emacs-hmm-view-detail-view
             emacs-hmm-view-detail-current-only
             (not (equal path emacs-hmm-view--active))
             (or (emacs-hmm-view--inline-detail-p
                  emacs-hmm-view--active)
                 (emacs-hmm-view--inline-detail-p path)))
    (if emacs-hmm-view--link-view
        (emacs-hmm-view--redraw-link emacs-hmm-view--link-view path)
      (emacs-hmm-view--redraw path)))
  (let ((range (gethash path emacs-hmm-view--ranges)))
    (unless range
      (emacs-hmm-view--redraw path)
      (setq range (gethash path emacs-hmm-view--ranges)))
    (unless range
      (user-error "Node is not visible"))
    (goto-char (car range))
    (setq emacs-hmm-view--active path)
    (emacs-hmm-view--apply-active path)
    (setq header-line-format (emacs-hmm-view--header))
    (unless no-center
      (when emacs-hmm-view-center-selected
        (emacs-hmm-view--center)))))

(defun emacs-hmm-view--parent-path (path)
  "Return the parent path of PATH."
  (and (> (length path) 1)
       (not (equal path (emacs-hmm-view--scope-root)))
       (butlast path)))

(defun emacs-hmm-view--child-path (path)
  "Return the first child path of PATH when visible."
  (let ((node (emacs-hmm-view--node-at-path path)))
    (when (and node
               (not (gethash path emacs-hmm--collapsed))
               (not (emacs-hmm--code-block-language
                     (emacs-hmm-node-label node)))
               (emacs-hmm-node-children node))
      (append path (list 0)))))

(defun emacs-hmm-view--sibling-path (path delta)
  "Return PATH's sibling DELTA positions away, when visible."
  (when (> (length path) 1)
    (let* ((parent (butlast path))
           (index (car (last path)))
           (node (emacs-hmm-view--node-at-path parent))
           (count (and node (length (emacs-hmm-node-children node))))
           (new (+ index delta)))
      (when (and count (>= new 0) (< new count))
        (append parent (list new))))))

(defun emacs-hmm-view--order-index (path)
  "Return the position of PATH in the visible order."
  (cl-position path emacs-hmm-view--order
               :test #'equal
               :key #'emacs-hmm-view-node-path))

(defun emacs-hmm-view--next-visible-path (path)
  "Return the visible node after PATH in top-to-bottom order."
  (let* ((index (emacs-hmm-view--order-index path))
         (next (and index (nth (1+ index) emacs-hmm-view--order))))
    (and next (emacs-hmm-view-node-path next))))

(defun emacs-hmm-view--previous-visible-path (path)
  "Return the visible node before PATH in top-to-bottom order."
  (let* ((index (emacs-hmm-view--order-index path))
         (previous (and index (> index 0) (nth (1- index) emacs-hmm-view--order))))
    (and previous (emacs-hmm-view-node-path previous))))

(defun emacs-hmm-view--reading-index (path)
  "Return the preorder position of PATH."
  (cl-position path emacs-hmm-view--nodes
               :test #'equal
               :key #'emacs-hmm-view-node-path))

(defun emacs-hmm-view--next-reading-path (path)
  "Return the node after PATH in depth-first reading order."
  (let* ((index (emacs-hmm-view--reading-index path))
         (next (and index (nth (1+ index) emacs-hmm-view--nodes))))
    (and next (emacs-hmm-view-node-path next))))

(defun emacs-hmm-view--previous-reading-path (path)
  "Return the node before PATH in depth-first reading order."
  (let* ((index (emacs-hmm-view--reading-index path))
         (previous (and index (> index 0) (nth (1- index) emacs-hmm-view--nodes))))
    (and previous (emacs-hmm-view-node-path previous))))

(defun emacs-hmm-view-parent ()
  "Go to the parent node."
  (interactive)
  (let ((path (emacs-hmm-view--parent-path emacs-hmm-view--active)))
    (if path
        (emacs-hmm-view--goto-path path)
      (message "Already at the root"))))

(defun emacs-hmm-view-child ()
  "Go to the first visible child."
  (interactive)
  (let ((path (emacs-hmm-view--child-path emacs-hmm-view--active)))
    (if path
        (emacs-hmm-view--goto-path path)
      (message "No visible child"))))

(defun emacs-hmm-view-next-sibling ()
  "Go to the next sibling or the next visible node."
  (interactive)
  (let ((path (or (emacs-hmm-view--sibling-path emacs-hmm-view--active 1)
                  (emacs-hmm-view--next-visible-path emacs-hmm-view--active))))
    (if path
        (emacs-hmm-view--goto-path path)
      (message "No next node"))))

(defun emacs-hmm-view-previous-sibling ()
  "Go to the previous sibling or the previous visible node."
  (interactive)
  (let ((path (or (emacs-hmm-view--sibling-path emacs-hmm-view--active -1)
                  (emacs-hmm-view--previous-visible-path emacs-hmm-view--active))))
    (if path
        (emacs-hmm-view--goto-path path)
      (message "No previous node"))))

(defun emacs-hmm-view-next-node ()
  "Move to the next visible node in reading order."
  (interactive)
  (let ((path (emacs-hmm-view--next-reading-path emacs-hmm-view--active)))
    (if path
        (emacs-hmm-view--goto-path path)
      (user-error "No next node"))))

(defun emacs-hmm-view-previous-node ()
  "Move to the previous visible node in reading order."
  (interactive)
  (let ((path (emacs-hmm-view--previous-reading-path emacs-hmm-view--active)))
    (if path
        (emacs-hmm-view--goto-path path)
      (user-error "No previous node"))))

(defun emacs-hmm-view-next-sibling-only ()
  "Move to the next sibling, without falling back to another node."
  (interactive)
  (let ((path (emacs-hmm-view--sibling-path emacs-hmm-view--active 1)))
    (if path
        (emacs-hmm-view--goto-path path)
      (user-error "No next sibling"))))

(defun emacs-hmm-view-previous-sibling-only ()
  "Move to the previous sibling, without falling back to another node."
  (interactive)
  (let ((path (emacs-hmm-view--sibling-path emacs-hmm-view--active -1)))
    (if path
        (emacs-hmm-view--goto-path path)
      (user-error "No previous sibling"))))

(defun emacs-hmm-view-root ()
  "Go to the root node."
  (interactive)
  (emacs-hmm-view--goto-path (emacs-hmm-view--scope-root)))

(defun emacs-hmm-view-last ()
  "Go to the last visible node."
  (interactive)
  (when emacs-hmm-view--order
    (emacs-hmm-view--goto-path
     (emacs-hmm-view-node-path (car (last emacs-hmm-view--order))))))

(defun emacs-hmm-view-toggle-node ()
  "Fold or unfold the active node."
  (interactive)
  (let ((path emacs-hmm-view--active)
        (node (emacs-hmm-view--node-at-path emacs-hmm-view--active)))
    (if (and node
             (emacs-hmm-node-children node)
             (not (emacs-hmm--code-block-language
                   (emacs-hmm-node-label node))))
        (if (gethash path emacs-hmm--collapsed)
            (let ((candidate (copy-hash-table emacs-hmm--collapsed)))
              (remhash path candidate)
              (if (>= (emacs-hmm-view--visible-count candidate nil)
                      emacs-hmm-view-max-expanded-nodes)
                  (message "Expansion limit reached (%d visible nodes)"
                           emacs-hmm-view-max-expanded-nodes)
                (setq emacs-hmm--collapsed candidate
                      emacs-hmm-view--focus-canonical nil)
                (emacs-hmm-view--redraw path)))
          (puthash path t emacs-hmm--collapsed)
          (setq emacs-hmm-view--focus-canonical nil)
          (emacs-hmm-view--redraw path))
      (message "Leaf or code-block node: nothing to fold"))))

(defun emacs-hmm-view-expand-all ()
  "Expand every folded branch when the complete result is below the limit.
Refuse and leave the view unchanged when expansion would show the limit
or more visible nodes."
  (interactive)
  (let ((candidate (make-hash-table :test 'equal)))
    (if (>= (emacs-hmm-view--visible-count candidate nil)
            emacs-hmm-view-max-expanded-nodes)
        (message "Expansion limit reached (%d visible nodes)"
                 emacs-hmm-view-max-expanded-nodes)
      (setq emacs-hmm--collapsed candidate
            emacs-hmm-view--focus-canonical nil)
      (emacs-hmm-view--redraw emacs-hmm-view--active))))

(defun emacs-hmm-view-expand-subtree ()
  "Expand the active node and its descendants when the result is below the limit.
Refuse and leave the view unchanged when expansion would show the limit
or more visible nodes."
  (interactive)
  (let* ((path (emacs-hmm-view--active-path))
         (node (ignore-errors (emacs-hmm--node-at path))))
    (unless node
      (user-error "Point is not on a node"))
    (if (>= (emacs-hmm-view--visible-count emacs-hmm--collapsed nil path)
            emacs-hmm-view-max-expanded-nodes)
        (message "Expansion limit reached (%d visible nodes)"
                 emacs-hmm-view-max-expanded-nodes)
      (let* ((before (hash-table-count emacs-hmm--collapsed))
             (candidate (copy-hash-table emacs-hmm--collapsed)))
        (dolist (p (emacs-hmm--subtree-paths node path))
          (remhash p candidate))
        (let ((removed (- before (hash-table-count candidate))))
          (setq emacs-hmm--collapsed candidate
                emacs-hmm-view--focus-canonical nil)
          (emacs-hmm-view--redraw path)
          (emacs-hmm-view--goto-path path)
          (message "Expanded %d branch%s under \"%s\""
                   removed
                   (if (= removed 1) "" "es")
                   (emacs-hmm-node-label node)))))))

(defun emacs-hmm-view-fold-all ()
  "Fold every branch below the root.
Keep the active first-level branch visible when possible."
  (interactive)
  (let* ((scope (emacs-hmm-view--scope-root))
         (node (ignore-errors (emacs-hmm--node-at scope)))
         (active emacs-hmm-view--active))
    (clrhash emacs-hmm--collapsed)
    (when node
      (emacs-hmm--collapse-branches node scope))
    (setq emacs-hmm-view--focus-canonical nil)
    (let ((path (cond
                 ((null active) scope)
                 ((not (emacs-hmm-view--in-scope-p active)) scope)
                 ((<= (length active) (1+ (length scope))) active)
                 (t (append scope (list (nth (length scope) active)))))))
      (emacs-hmm-view--redraw path))))

(defun emacs-hmm-view-toggle-all ()
  "Expand every branch, or fold every branch below the root."
  (interactive)
  (if (> (hash-table-count emacs-hmm--collapsed) 0)
      (emacs-hmm-view-expand-all)
    (emacs-hmm-view-fold-all)))

(defun emacs-hmm-view-focus ()
  "Fold everything outside the active node's path and children."
  (interactive)
  (emacs-hmm--focus-path emacs-hmm-view--active)
  (setq emacs-hmm-view--focus-canonical emacs-hmm-view--active)
  (emacs-hmm-view--redraw emacs-hmm-view--active)
  (message "Focused on %s" (emacs-hmm--breadcrumb emacs-hmm-view--active)))

(defun emacs-hmm-view-narrow-to-subtree (&optional path)
  "Show only the subtree rooted at PATH, or at the active node.
With a prefix argument, pick the subtree root with completion."
  (interactive
   (list (when current-prefix-arg
           (let ((entry (emacs-hmm-view--read-node-jump)))
             (and entry (append (cdr entry) nil))))))
  (let ((path (or path (emacs-hmm-view--active-path))))
    (unless path
      (user-error "Point is not on a node"))
    (unless (ignore-errors (emacs-hmm--node-at path) t)
      (user-error "Node no longer exists"))
    (if (equal path emacs-hmm--root-path)
        (progn
          (setq emacs-hmm-view--narrow-path nil
                emacs-hmm-view--focus-canonical nil)
          (emacs-hmm-view--redraw path)
          (emacs-hmm-view--goto-path path)
          (message "Showing the full map"))
      (setq emacs-hmm-view--narrow-path (copy-sequence path)
            emacs-hmm-view--active path
            emacs-hmm-view--link-view nil
            emacs-hmm-view--freeform nil
            emacs-hmm-view--focus-canonical nil)
      (remhash path emacs-hmm--collapsed)
      (emacs-hmm-view--redraw path)
      (emacs-hmm-view--goto-path path)
      (message "Narrowed to %s"
               (emacs-hmm-node-label (emacs-hmm--node-at path))))))

(defun emacs-hmm-view-widen ()
  "Show the whole mind map again, keeping the active node."
  (interactive)
  (if (null emacs-hmm-view--narrow-path)
      (message "Already showing the full map")
    (let ((path (or emacs-hmm-view--active
                    (emacs-hmm-view--scope-root))))
      (setq emacs-hmm-view--narrow-path nil
            emacs-hmm-view--focus-canonical nil)
      (emacs-hmm--expand-ancestors path)
      (setq emacs-hmm-view--active path)
      (emacs-hmm-view--redraw path)
      (emacs-hmm-view--goto-path path)
      (message "Widened to the full map"))))

(defun emacs-hmm-view-source ()
  "Jump to the active node in the source buffer."
  (interactive)
  (unless (buffer-live-p emacs-hmm--source)
    (user-error "Source buffer is gone"))
  (let ((labels (emacs-hmm--path-labels emacs-hmm-view--active)))
    (switch-to-buffer emacs-hmm--source)
    (emacs-hmm--source-goto-node labels)))

(defun emacs-hmm-view--code-text (node path)
  "Return the code body text for code block NODE at PATH."
  (let* ((entry (emacs-hmm--code-block-at path))
         (stored (and entry (plist-get entry :text))))
    (if (and stored (not (string-empty-p (string-trim stored))))
        (string-trim-right stored "\n")
      (mapconcat (lambda (child)
                   (emacs-hmm--code-line-text
                    (emacs-hmm-node-label child)))
                 (emacs-hmm-node-children node)
                 "\n"))))

(defun emacs-hmm-view-copy-node (&optional include-detail)
  "Copy the active node's text to the kill ring.
For a code block node, copy just its code body instead of its label.
With prefix argument INCLUDE-DETAIL, append the node's stored detail
text on a new line when it has one."
  (interactive "P")
  (let* ((path (emacs-hmm-view--active-path))
         (node (and path (ignore-errors (emacs-hmm--node-at path)))))
    (unless node
      (user-error "Point is not on a node"))
    (let* ((label (emacs-hmm-node-label node))
           (labels (emacs-hmm--path-labels path))
           (code-p (emacs-hmm--code-block-language label))
           (base (if code-p
                     (let ((code (emacs-hmm-view--code-text node path)))
                       (if (string-empty-p code) label code))
                   label))
           (detail (and include-detail
                        emacs-hmm--details
                        (gethash labels emacs-hmm--details)))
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

(defun emacs-hmm-view--tree-delete-path (path)
  "Remove PATH's node from the current layout tree and return its parent path."
  (let* ((parent-path (butlast path))
         (index (car (last path)))
         (parent (emacs-hmm--node-at parent-path))
         (children (emacs-hmm-node-children parent)))
    (setf (emacs-hmm-node-children parent)
          (append (cl-subseq children 0 index)
                  (nthcdr (1+ index) children)))
    parent-path))

(defun emacs-hmm-view--refresh-other-views ()
  "Refresh other horizontal views sharing this view's source.
Large maps skip this: reparsing them for every edit is too costly."
  (unless (emacs-hmm--large-map-p)
    (let ((source emacs-hmm--source)
          (self (current-buffer)))
      (dolist (buffer (buffer-list))
        (with-current-buffer buffer
          (when (and (derived-mode-p 'emacs-hmm-view-mode)
                     (eq emacs-hmm--source source)
                     (not (eq buffer self)))
            (emacs-hmm-view-refresh)))))))

(defun emacs-hmm-view--after-insert (labels &optional path)
  "Refresh other views and focus the newly inserted node at LABELS or PATH."
  (emacs-hmm--jump-cache-note-change)
  (emacs-hmm-view--refresh-other-views)
  (emacs-hmm-view--focus-inserted labels path))

(defun emacs-hmm-view--focus-inserted (labels &optional path)
  "Refresh the view if needed and focus the node at LABELS or PATH."
  (setq path (or path
                 (ignore-errors (emacs-hmm--path-for-labels labels))))
  (unless path
    (emacs-hmm-view-refresh)
    (setq path (ignore-errors (emacs-hmm--path-for-labels labels))))
  (when path
    (emacs-hmm--expand-ancestors path)
    (setq emacs-hmm-view--focus-canonical nil)
    (emacs-hmm-view--redraw path)
    (emacs-hmm-view--goto-path path)))

(defun emacs-hmm-view--active-path ()
  "Return the active path, preferring the node at point."
  (or (emacs-hmm-view--path-at-point)
      emacs-hmm-view--active))

(defun emacs-hmm-view--remap-marks (old-labels new-labels)
  "Move marks under label prefix OLD-LABELS to NEW-LABELS."
  (when emacs-hmm--marked
    (let (entries)
      (maphash (lambda (labels _value)
                 (when (emacs-hmm--path-prefix-p old-labels labels)
                   (push labels entries)))
               emacs-hmm--marked)
      (dolist (labels entries)
        (let ((moved (append new-labels
                             (nthcdr (length old-labels) labels))))
          (remhash labels emacs-hmm--marked)
          (puthash moved t emacs-hmm--marked))))))

(defun emacs-hmm-view-toggle-mark ()
  "Mark or unmark the active node and its subtree.
In both cases, move point to the next sibling if one exists."
  (interactive)
  (let ((path (emacs-hmm-view--active-path)))
    (when (equal path (emacs-hmm-view--scope-root))
      (user-error "Cannot mark the root node"))
    (unless emacs-hmm--marked
      (setq-local emacs-hmm--marked (make-hash-table :test 'equal)))
    (let* ((node (emacs-hmm--node-at path))
           (paths (emacs-hmm--subtree-paths node path))
           (removing (gethash path emacs-hmm--marked)))
      (dolist (p paths)
        (if removing
            (remhash p emacs-hmm--marked)
          (puthash p t emacs-hmm--marked)))
      (message "%s %s (%d node(s))"
               (if removing "Unmarked" "Marked")
               (emacs-hmm-node-label node)
               (length paths))
      (let* ((next (emacs-hmm-view--sibling-path path 1))
             (focus (if (and next
                             (or (not emacs-hmm-view--freeform)
                                 (gethash next emacs-hmm--marked)))
                        next
                      path)))
        (emacs-hmm-view--redraw focus)))))

(defun emacs-hmm-view-toggle-freeform ()
  "Toggle a view containing only the marked subtrees."
  (interactive)
  (if emacs-hmm-view--freeform
      (progn
        (setq emacs-hmm-view--freeform nil)
        (emacs-hmm-view--redraw emacs-hmm-view--active)
        (message "Freeform view off"))
    (let ((marked (emacs-hmm-view--scoped-marked-paths)))
      (unless marked
        (user-error "Mark at least one node in this subtree first"))
      (setq emacs-hmm-view--freeform t)
      (emacs-hmm-view--redraw emacs-hmm-view--active)
      (message "Freeform view: %d marked subtree(s)" (length marked)))))

(defun emacs-hmm-view-rename-node (label)
  "Rename the active node to LABEL."
  (interactive
   (let* ((path (emacs-hmm-view--active-path))
          (node (and path (ignore-errors (emacs-hmm--node-at path)))))
     (unless node
       (user-error "Point is not on a node"))
     (list (read-string "Rename node: " (emacs-hmm-node-label node)))))
  (emacs-hmm-view--ensure-source-current)
  (setq label (emacs-hmm--clean-label label))
  (when (string-empty-p label)
    (user-error "A node needs a label"))
  (let* ((path (emacs-hmm-view--active-path))
         (old-labels (emacs-hmm--path-labels path))
         (new-labels (let ((emacs-hmm--edit-occurrences
                            (emacs-hmm--path-occurrences path)))
                       (emacs-hmm--rename-node label))))
    (emacs-hmm-view--remap-marks old-labels new-labels)
    (emacs-hmm-view-refresh)
    (let ((path (ignore-errors (emacs-hmm--path-for-labels new-labels))))
      (when path
        (emacs-hmm--expand-ancestors path)
        (emacs-hmm-view--redraw path)
        (emacs-hmm-view--goto-path path)))
    (message "Renamed to \"%s\"" (car (last new-labels)))))

(defun emacs-hmm-view--target-paths ()
  "Return paths to delete: all marked roots, or the active node."
  (let ((marked (emacs-hmm--marked-paths)))
    (if marked
        marked
      (let ((path (emacs-hmm-view--active-path)))
        (when (equal path (emacs-hmm-view--scope-root))
          (user-error "Cannot delete the root node"))
        (list path)))))

(defun emacs-hmm-view--undeleted-sibling (path deleted direction)
  "Return PATH's nearest sibling in DIRECTION not present in DELETED."
  (let ((candidate (emacs-hmm-view--sibling-path path direction)))
    (while (and candidate (member candidate deleted))
      (setq candidate (emacs-hmm-view--sibling-path candidate direction)))
    candidate))

(defun emacs-hmm-view--focus-after-delete (paths)
  "Return label path to focus after deleting PATHS.
Prefer the next undeleted sibling of the last deleted node, then the
previous undeleted sibling of the first, then the parent."
  (let* ((sorted (sort (copy-sequence paths) #'emacs-hmm-view--path-lessp))
         (first (car sorted))
         (last (car (last sorted)))
         (next (emacs-hmm-view--undeleted-sibling last paths 1))
         (previous (emacs-hmm-view--undeleted-sibling first paths -1)))
    (emacs-hmm--path-labels
     (cond
      (next next)
      (previous previous)
      (t (or (butlast first) emacs-hmm--root-path))))))

(defun emacs-hmm-view-delete-node ()
  "Delete the active node, or every marked subtree."
  (interactive)
  (emacs-hmm-view--ensure-source-current)
  (let* ((paths (emacs-hmm-view--target-paths))
         (labels-list (mapcar #'emacs-hmm--path-labels paths))
         (path-info (cl-loop for path in paths
                             collect (list path
                                           (emacs-hmm--path-labels path)
                                           (emacs-hmm--path-occurrences path))))
         (count (cl-loop for path in paths
                         sum (emacs-hmm-count-nodes (emacs-hmm--node-at path))))
         (focus-labels (emacs-hmm-view--focus-after-delete paths)))
    (when (or (not emacs-hmm-delete-confirm)
              (y-or-n-p
               (format "Delete %d node(s) in %d subtree(s)? "
                       count (length paths))))
      (let ((source (emacs-hmm--live-source)))
        (unless source
          (user-error "Source buffer is gone"))
        (let ((emacs-hmm--inhibit-refresh t))
          (with-current-buffer source (save-excursion
            (when (emacs-hmm--source-unsaved-p source)
              (user-error "Source buffer has unsaved changes; save it first"))
            (emacs-hmm--sync-source-buffer source)
            (let (records)
            (dolist (info path-info)
              (let* ((labels (nth 1 info))
                     (emacs-hmm--edit-occurrences (nth 2 info)))
                (emacs-hmm--source-goto-node labels)
                (push (list (line-beginning-position)
                            (emacs-hmm--source-subtree-end))
                      records)))
            (dolist (record (sort records (lambda (a b) (> (car a) (car b)))))
              (delete-region (car record) (cadr record))))
            (emacs-hmm--save-source-buffer source)))))
        (dolist (labels labels-list)
          (emacs-hmm--remove-details labels)
          (emacs-hmm--remove-tags labels)
          (emacs-hmm--remove-links labels)
          (emacs-hmm--remove-bookmarks labels)
          (emacs-hmm--remove-todo labels))
        (setq emacs-hmm--marked nil)
        (dolist (path (sort (copy-sequence paths)
                            (lambda (a b)
                              (if (= (length a) (length b))
                                  (emacs-hmm-view--path-lessp b a)
                                (> (length a) (length b))))))
          (emacs-hmm-view--tree-delete-path path))
        (emacs-hmm--jump-cache-note-change)
        (emacs-hmm-view--refresh-other-views)
        (let ((focus (or (ignore-errors
                           (emacs-hmm--path-for-labels focus-labels))
                         emacs-hmm--root-path)))
          (setq emacs-hmm-view--focus-canonical nil)
          (emacs-hmm--expand-ancestors focus)
          (emacs-hmm-view--redraw focus)
          (emacs-hmm-view--goto-path focus))
        (message "Deleted %d node(s)" count))))

(defun emacs-hmm-view-move-marked-nodes ()
  "Move marked subtrees, or the active subtree, under a chosen node."
  (interactive)
  (emacs-hmm-view--ensure-source-current)
  (let* ((marked (emacs-hmm-view--scoped-marked-paths))
         (moving (or marked
                     (let ((path (emacs-hmm-view--active-path)))
                       (when (equal path (emacs-hmm-view--scope-root))
                         (user-error "Cannot move the root node"))
                       (list path))))
         (candidates
          (cl-remove-if
           (lambda (entry)
             (let ((path (append (cdr entry) nil)))
               (or (not (emacs-hmm-view--in-scope-p path))
                   (cl-some (lambda (m)
                              (emacs-hmm--path-prefix-p m path))
                            moving))))
           (emacs-hmm--node-alist))))
    (unless candidates
      (user-error "No destination node available"))
    (let* ((choice (completing-read "Move to node: " candidates nil t))
           (dest (append (cdr (assoc choice candidates)) nil))
           (dest-labels (emacs-hmm--path-labels dest)))
      (unless dest
        (user-error "No destination selected"))
      (when (and emacs-hmm-move-confirm
                 (not (y-or-n-p
                       (format "Move %d subtree(s) under \"%s\"? "
                               (length moving)
                               (emacs-hmm-node-label
                                (emacs-hmm--node-at dest))))))
        (user-error "Move cancelled"))
      (let ((node-labels (mapcar #'emacs-hmm--path-labels moving)))
        (emacs-hmm--move-nodes-to node-labels dest-labels moving dest))
      (setq emacs-hmm--marked nil)
      (emacs-hmm-view-refresh)
      (let ((path (emacs-hmm--path-for-labels dest-labels)))
        (emacs-hmm--expand-ancestors path)
        (emacs-hmm-view--redraw path)
        (emacs-hmm-view--goto-path path))
      (message "Moved %d subtree(s)" (length moving)))))

(defun emacs-hmm-view--check-insert-capacity (count)
  "Signal an error if inserting COUNT nodes would reach the node limit."
  (let ((current (cl-loop for node in emacs-hmm-view--nodes
                          count (emacs-hmm-view-node-path node))))
    (when (>= (+ current count) emacs-hmm-view-max-expanded-nodes)
      (user-error "Expansion limit reached (%d visible nodes)"
                  emacs-hmm-view-max-expanded-nodes))))

(defun emacs-hmm-view-add-child (label)
  "Add a child labelled LABEL under the active node."
  (interactive
   (progn
     (emacs-hmm-view--ensure-source-current)
     (emacs-hmm-view--ensure-point-on-node)
     (list (read-string "New child: "))))
  (emacs-hmm-view--ensure-source-current)
  (setq label (emacs-hmm--clean-label label))
  (when (string-empty-p label)
    (user-error "A node needs a label"))
  (emacs-hmm-view--ensure-point-on-node)
  (let ((path (emacs-hmm-view--path-at-point)))
    (unless path
      (user-error "Point is not on a node"))
    (emacs-hmm-view--check-insert-capacity 1)
    (let* ((old-tree emacs-hmm--tree)
           (index (length (emacs-hmm-node-children
                           (emacs-hmm--node-at path))))
           (labels (let ((emacs-hmm--edit-occurrences
                          (emacs-hmm--path-occurrences path))
                         (emacs-hmm--inhibit-refresh t))
                     (emacs-hmm--insert-child-node label)))
           (new-path (append path (list index))))
      (when (eq old-tree emacs-hmm--tree)
        (emacs-hmm--tree-insert-nodes
         path index
         (list (emacs-hmm-node-create :label label :children nil :size 1))))
      (emacs-hmm-view--after-insert labels new-path)))
  (message "Added child \"%s\"" label))

(defun emacs-hmm-view-add-sibling (label)
  "Add a sibling labelled LABEL after the active node."
  (interactive
   (progn
     (emacs-hmm-view--ensure-source-current)
     (emacs-hmm-view--ensure-point-on-node)
     (let ((path (or (emacs-hmm-view--path-at-point)
                     emacs-hmm-view--active)))
       (unless path
         (user-error "Point is not on a node"))
       (when (= (length path) 1)
         (user-error "Cannot add a sibling to the root node")))
     (list (read-string "New sibling: "))))
  (emacs-hmm-view--ensure-source-current)
  (setq label (emacs-hmm--clean-label label))
  (when (string-empty-p label)
    (user-error "A node needs a label"))
  (emacs-hmm-view--ensure-point-on-node)
  (let ((path (emacs-hmm-view--path-at-point)))
    (unless path
      (user-error "Point is not on a node"))
    (when (= (length path) 1)
      (user-error "Cannot add a sibling to the root node"))
    (emacs-hmm-view--check-insert-capacity 1)
    (let* ((old-tree emacs-hmm--tree)
           (parent-path (butlast path))
           (index (1+ (car (last path))))
           (labels (let ((emacs-hmm--edit-occurrences
                          (emacs-hmm--path-occurrences path))
                         (emacs-hmm--inhibit-refresh t))
                     (emacs-hmm--insert-sibling-node label)))
           (new-path (append parent-path (list index))))
      (when (eq old-tree emacs-hmm--tree)
        (emacs-hmm--tree-insert-nodes
         parent-path index
         (list (emacs-hmm-node-create :label label :children nil :size 1))))
      (emacs-hmm-view--after-insert labels new-path)))
  (message "Added sibling \"%s\"" label))

(defconst emacs-hmm-view--list-item-regexp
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

(defun emacs-hmm-view--parse-pasted-list (text)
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
       ((string-match emacs-hmm-view--list-item-regexp line)
        (let ((indent (length (match-string 1 line)))
              (label (emacs-hmm--clean-label (match-string 2 line))))
          (unless (string-empty-p label)
            (setq saw-item t)
            (push (cons indent label) entries))))
       (saw-item
        ;; Continuation line of the previous item (for wrapped bullets).
        (let ((tail (emacs-hmm--clean-label line)))
          (unless (string-empty-p tail)
            (setcdr (car entries)
                    (concat (cdr (car entries)) " " tail)))))
       (t
        (setq invalid t))))
    (when (and saw-item (not invalid))
      (emacs-hmm--entries-to-tree (nreverse entries)))))

(defun emacs-hmm-view-yank (&optional _arg)
  "Paste clipboard list items as child nodes of the node at point.
Bulleted and numbered lists are normalized: markers and indentation
are removed and nested items become nested subnodes.  Non-list
clipboard text is rejected with a message."
  (interactive "P")
  (emacs-hmm-view--ensure-source-current)
  (let ((text (and kill-ring (current-kill 0))))
    (when (or (null text) (string-empty-p text))
      (user-error "Kill ring is empty"))
    (emacs-hmm-view--ensure-point-on-node)
    (let ((path (or (emacs-hmm-view--path-at-point)
                    emacs-hmm-view--active)))
      (unless path
        (user-error "Point is not on a node"))
      (let ((nodes (emacs-hmm-view--parse-pasted-list
                    (substring-no-properties text))))
        (unless nodes
          (user-error "Clipboard does not contain a bulleted list"))
        (emacs-hmm-view--check-insert-capacity
         (emacs-hmm--count-tree nodes))
        (let* ((old-tree emacs-hmm--tree)
               (parent-labels (emacs-hmm--path-labels path))
               (parent-node (emacs-hmm--node-at path))
               (first-index (length (emacs-hmm-node-children parent-node)))
               (prepared (emacs-hmm--prepare-insert-nodes nodes t))
               (clean (nth 0 prepared))
               (parent-detail (nth 1 prepared))
               (entries (mapcar (lambda (entry)
                                  (cons (append parent-labels (car entry))
                                        (cdr entry)))
                                (nth 2 prepared)))
               (count (let ((emacs-hmm--edit-occurrences
                            (emacs-hmm--path-occurrences path))
                           (emacs-hmm--inhibit-refresh t))
                        (emacs-hmm--insert-node-tree
                         parent-labels nodes nil nil t))))
          (when (eq old-tree emacs-hmm--tree)
            (emacs-hmm--tree-insert-nodes
             path first-index
             (mapcar #'emacs-hmm--tree-node-from-alist clean))
            (unless (hash-table-p emacs-hmm--details)
              (setq-local emacs-hmm--details (make-hash-table :test 'equal)))
            (when parent-detail
              (puthash parent-labels parent-detail emacs-hmm--details)
              (setf (emacs-hmm-node-detail parent-node) parent-detail))
            (dolist (entry entries)
              (puthash (car entry) (cdr entry) emacs-hmm--details)
              (let ((entry-path (ignore-errors
                                  (emacs-hmm--path-for-labels (car entry)))))
                (when entry-path
                  (setf (emacs-hmm-node-detail
                         (emacs-hmm--node-at entry-path))
                        (cdr entry))))))
          (let ((focus (append path (list first-index))))
            (emacs-hmm-view--after-insert parent-labels focus))
          (message "Pasted %d node(s) under \"%s\""
                   count (emacs-hmm-node-label parent-node)))))))

(defalias 'emacs-hmm-view-paste-list #'emacs-hmm-view-yank
  "Paste clipboard list items as child nodes.")

(defun emacs-hmm-view-link-node (arg)
  "Link the active node to another node.
With a prefix argument keep prompting; RET with an empty input finishes.
Links are undirected and stored as node ID links in the map metadata."
  (interactive "P")
  (emacs-hmm-view--ensure-source-current)
  (let* ((source (emacs-hmm-view--active-path))
         (source-labels (emacs-hmm--path-labels source))
         (source-occ (emacs-hmm--path-occurrences source))
         (targets nil)
         (done nil))
    (while (not done)
      (let ((entry (emacs-hmm-view--read-node-jump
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
        (let ((labels (emacs-hmm--path-labels path)))
          (setq emacs-hmm--links
                (emacs-hmm--add-link
                 emacs-hmm--file source-labels labels
                 source-occ (emacs-hmm--path-occurrences path)))))
      (emacs-hmm-view--redraw source)
      (message "Linked %d node(s)" (length targets)))))

(defun emacs-hmm-view-quit ()
  "Leave the link graph if one is shown, otherwise quit the window."
  (interactive)
  (if emacs-hmm-view--link-view
      (emacs-hmm-view-toggle-links)
    (quit-window)))

(defun emacs-hmm-view--link-jump (path)
  "Leave the link graph and focus PATH in the full map."
  (setq emacs-hmm-view--link-view nil)
  (emacs-hmm--focus-path path)
  (setq emacs-hmm-view--focus-canonical path)
  (emacs-hmm-view--redraw path)
  (emacs-hmm-view--goto-path path)
  (emacs-hmm--nav-record path))

(defun emacs-hmm-view-ret ()
  "Jump to the selected link node, or to the source buffer.
In the link graph RET selects the active node and returns to the full
map focused on it; elsewhere RET keeps its source-buffer meaning."
  (interactive)
  (if emacs-hmm-view--link-view
      (emacs-hmm-view--link-jump (emacs-hmm-view--active-path))
    (emacs-hmm-view-source)))

(defun emacs-hmm-view-toggle-links ()
  "Show only the active node and its linked nodes, or return to the full map.
Moving to a linked node leaves the link graph and focuses that node in
the full map."
  (interactive)
  (let ((path (emacs-hmm-view--active-path)))
    (if emacs-hmm-view--link-view
        (progn
          (setq emacs-hmm-view--link-view nil)
          (emacs-hmm-view--redraw path)
          (emacs-hmm-view--goto-path path)
          (message "Link graph off"))
      (let* ((labels (emacs-hmm--path-labels path))
             (links (emacs-hmm--node-links labels)))
        (cond
         ((null links)
          (message "This node has no links; press / to add one"))
         ((= 1 (length links))
          (let ((other (ignore-errors
                         (emacs-hmm--path-for-labels (car links)))))
            (if other
                (progn
                  (emacs-hmm-view--link-jump other)
                  (message "Jumped to the linked node"))
              (message "The linked node no longer exists"))))
         (t
          (setq emacs-hmm-view--link-view path)
          (emacs-hmm-view--redraw path)
          (emacs-hmm-view--goto-path path)
          (message "Link graph: %d node(s)" (1+ (length links)))))))))

(defun emacs-hmm-view-tag-node ()
  "Tag the active view node without leaving the horizontal view.
Prefix arguments are handled exactly like `emacs-hmm-tag-node':
`C-u' removes selected tags and `C-u C-u' removes every tag."
  (interactive)
  (emacs-hmm-view--ensure-source-current)
  (let ((buffer (current-buffer))
        (window (selected-window))
        (path (emacs-hmm-view--active-path))
        (inhibit-read-only t))
    (unwind-protect
        (let ((emacs-hmm--edit-occurrences
               (emacs-hmm--path-occurrences path)))
          (call-interactively #'emacs-hmm-tag-node))
      (when (buffer-live-p buffer)
        (unless (eq buffer (current-buffer))
          (set-buffer buffer))
        (when (and (window-live-p window)
                   (not (eq window (selected-window))))
          (select-window window))))))

(defun emacs-hmm-view-bookmark-node ()
  "Toggle a bookmark on the active view node."
  (interactive)
  (emacs-hmm-view--ensure-source-current)
  (let* ((path (or (emacs-hmm-view--path-at-point)
                   emacs-hmm-view--active))
         (labels (emacs-hmm--path-labels path))
         (entry (gethash labels emacs-hmm--bookmarks))
         (bookmarked (and entry
                          (equal (emacs-hmm--bookmark-path labels entry)
                                 path))))
    (unless emacs-hmm--bookmarks
      (setq-local emacs-hmm--bookmarks (make-hash-table :test 'equal)))
    (let ((emacs-hmm--edit-occurrences
           (emacs-hmm--path-occurrences path)))
      (if bookmarked
          (progn
            (remhash labels emacs-hmm--bookmarks)
            (emacs-hmm--remove-bookmark emacs-hmm--file labels)
            (setf (emacs-hmm-node-bookmark (emacs-hmm--node-at path)) nil)
            (message "Removed bookmark from \"%s\"" (car (last labels))))
        (let ((key-labels (emacs-hmm--bookmark-labels-with-path labels path)))
          (remhash labels emacs-hmm--bookmarks)
          (puthash key-labels path emacs-hmm--bookmarks)
          (emacs-hmm--add-bookmark emacs-hmm--file key-labels)
          (setf (emacs-hmm-node-bookmark (emacs-hmm--node-at path)) t))
        (message "Bookmarked \"%s\"" (car (last labels)))))
    (emacs-hmm-view--redraw path)))

(defun emacs-hmm-view-todo-toggle ()
  "Cycle the active node's state: none -> TODO -> DONE -> none."
  (interactive)
  (emacs-hmm-view--ensure-source-current)
  (let* ((path (or (emacs-hmm-view--path-at-point) emacs-hmm-view--active))
         (labels (emacs-hmm--path-labels path))
         (current (and emacs-hmm--todo
                       (gethash labels emacs-hmm--todo)))
         (next (cond ((null current) "TODO")
                     ((equal current "TODO") "DONE")
                     (t nil)))
         (old-node (cl-find path emacs-hmm-view--nodes
                            :key #'emacs-hmm-view-node-path
                            :test #'equal))
         (old-lines (gethash path emacs-hmm-view--line-ranges))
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
                  (emacs-hmm-view-node-label-start old-node))))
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
    (unless emacs-hmm--todo
      (setq-local emacs-hmm--todo (make-hash-table :test 'equal)))
    (if next
        (puthash labels next emacs-hmm--todo)
      (remhash labels emacs-hmm--todo))
    (let ((emacs-hmm--edit-occurrences
           (emacs-hmm--path-occurrences path)))
      (emacs-hmm--set-todo emacs-hmm--file labels next))
    (setf (emacs-hmm-node-todo (emacs-hmm--node-at path)) next)
    (if old-node
        (progn
          (emacs-hmm-view--redraw path)
          (let* ((new-lines (gethash path emacs-hmm-view--line-ranges))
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
              (setq emacs-hmm-view--active path)
              (emacs-hmm-view--apply-active path)
              (setq header-line-format (emacs-hmm-view--header))))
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
      (emacs-hmm--refresh-view path))
    (message "%s"
             (if next
                 (format "%s \"%s\"" next (car (last labels)))
               (format "Cleared TODO on \"%s\"" (car (last labels)))))))

(defun emacs-hmm-view-bookmark-jump (&optional arg)
  "Jump to a bookmarked node.
With prefix ARG, restrict candidates to the active node's subtree."
  (interactive "P")
  (emacs-hmm--nav-note-current)
  (let* ((scope (if arg emacs-hmm-view--active
                  emacs-hmm-view--narrow-path))
         (entries (emacs-hmm--bookmarked-candidates scope t)))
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
      (emacs-hmm--expand-ancestors path)
      (setq emacs-hmm-view--focus-canonical nil
            emacs-hmm-view--active path)
      (emacs-hmm-view--redraw path)
      (emacs-hmm-view--goto-path path)
      (emacs-hmm--nav-record path)
      (message "Jumped to %s" (car entry)))))

(defun emacs-hmm-view-refresh ()
  "Refresh the horizontal view from its source buffer."
  (interactive)
  (unless (buffer-live-p emacs-hmm--source)
    (user-error "Source buffer is gone"))
  (let* ((annotations (emacs-hmm--read-view-annotations emacs-hmm--file))
         (tree (or (and (or (not (with-current-buffer emacs-hmm--source
                                  (buffer-modified-p)))
                         (emacs-hmm--pending-save-p emacs-hmm--source))
                        (plist-get annotations :tree))
                   (with-current-buffer emacs-hmm--source
                     (save-restriction
                       (widen)
                       (emacs-hmm-parse-string (buffer-string)))))))
    (setq emacs-hmm--tree tree
          emacs-hmm--details (plist-get annotations :details)
          emacs-hmm--links (plist-get annotations :links)
          emacs-hmm--tags (plist-get annotations :tags)
          emacs-hmm--bookmarks (plist-get annotations :bookmarks)
          emacs-hmm--todo (plist-get annotations :todo)
          emacs-hmm-view--focus-canonical nil)
    (emacs-hmm-view--remember-source-state))
  (when (and emacs-hmm-view--narrow-path
             (not (ignore-errors
                    (emacs-hmm--node-at emacs-hmm-view--narrow-path)
                    t)))
    (setq emacs-hmm-view--narrow-path nil))
  (when (and emacs-hmm-view--narrow-path
             (not (emacs-hmm-view--in-scope-p emacs-hmm-view--active)))
    (setq emacs-hmm-view--active emacs-hmm-view--narrow-path))
  (unless (ignore-errors
            (emacs-hmm--node-at emacs-hmm-view--active)
            t)
    (setq emacs-hmm-view--active (emacs-hmm-view--scope-root)))
  (emacs-hmm-view--redraw emacs-hmm-view--active)
  (emacs-hmm--jump-cache-invalidate))

(defun emacs-hmm-view--refresh-source-views ()
  "Refresh horizontal views built from the current source buffer."
  (unless emacs-hmm--inhibit-refresh
    (let ((source (current-buffer)))
    (dolist (buffer (buffer-list))
      (with-current-buffer buffer
        (when (and (derived-mode-p 'emacs-hmm-view-mode)
                   (eq emacs-hmm--source source))
          (emacs-hmm-view-refresh)))))))

;;; Desktop save and restore

(defun emacs-hmm-view--desktop-save (desktop-dirname)
  "Return the desktop state of the current horizontal view.
DESKTOP-DIRNAME is the directory holding the desktop file."
  (when (and emacs-hmm--file
             (buffer-live-p emacs-hmm--source))
    (let ((collapsed nil)
          (marked nil))
      (when (hash-table-p emacs-hmm--collapsed)
        (maphash (lambda (key _value)
                   (let ((labels (ignore-errors
                                   (emacs-hmm--path-labels key))))
                     (when labels (push labels collapsed))))
                 emacs-hmm--collapsed))
      (when (hash-table-p emacs-hmm--marked)
        (maphash (lambda (key _value)
                   (let ((labels (ignore-errors
                                   (emacs-hmm--path-labels key))))
                     (when labels (push labels marked))))
                 emacs-hmm--marked))
      (list :file (desktop-file-name (expand-file-name emacs-hmm--file)
                                     desktop-dirname)
            :active (ignore-errors
                      (emacs-hmm--path-labels emacs-hmm-view--active))
            :active-path (copy-sequence emacs-hmm-view--active)
            :collapsed (nreverse collapsed)
            :marked (nreverse marked)
            :freeform emacs-hmm-view--freeform
            :link-view (and emacs-hmm-view--link-view
                            (ignore-errors
                              (emacs-hmm--path-labels
                               emacs-hmm-view--link-view)))
            :narrow (and emacs-hmm-view--narrow-path
                         (ignore-errors
                           (emacs-hmm--path-labels
                            emacs-hmm-view--narrow-path)))
            :detail-view emacs-hmm-view-detail-view
            :detail-current-only emacs-hmm-view-detail-current-only
            :nav-history (copy-sequence emacs-hmm--nav-history)
            :nav-index emacs-hmm--nav-index))))

(defun emacs-hmm-view--desktop-restore (_file-name _buffer-name misc)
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
           (view (emacs-hmm-view source t)))
      (with-current-buffer view
        (when (plist-member misc :detail-view)
          (setq-local emacs-hmm-view-detail-view
                      (plist-get misc :detail-view)))
        (when (plist-member misc :detail-current-only)
          (setq-local emacs-hmm-view-detail-current-only
                      (plist-get misc :detail-current-only)))
        (when (plist-member misc :collapsed)
          (setq emacs-hmm--collapsed (make-hash-table :test 'equal))
          (dolist (labels (plist-get misc :collapsed))
            (let ((saved (ignore-errors
                           (emacs-hmm--path-for-labels labels))))
              (when (and saved
                         (ignore-errors
                           (emacs-hmm-node-children
                            (emacs-hmm--node-at saved))))
                (puthash saved t emacs-hmm--collapsed)))))
        (setq emacs-hmm--marked nil)
        (dolist (labels (plist-get misc :marked))
          (let ((saved (ignore-errors
                         (emacs-hmm--path-for-labels labels))))
            (when saved
              (unless emacs-hmm--marked
                (setq-local emacs-hmm--marked
                            (make-hash-table :test 'equal)))
              (puthash saved t emacs-hmm--marked))))
        (setq emacs-hmm-view--freeform (and (plist-get misc :freeform) t)
              emacs-hmm-view--link-view
              (let ((labels (plist-get misc :link-view)))
                (and labels
                     (ignore-errors
                       (emacs-hmm--path-for-labels labels))))
              emacs-hmm-view--narrow-path
              (let ((labels (plist-get misc :narrow)))
                (and labels
                     (ignore-errors
                       (emacs-hmm--path-for-labels labels)))))
        (setq emacs-hmm--nav-history
              (or (plist-get misc :nav-history) nil)
              emacs-hmm--nav-index
              (or (plist-get misc :nav-index) -1))
        (let* ((labels (plist-get misc :active))
               (active (or (and labels
                                (ignore-errors
                                  (emacs-hmm--path-for-labels labels)))
                           (and (plist-get misc :active-path)
                                (ignore-errors
                                  (emacs-hmm--node-at
                                   (plist-get misc :active-path))
                                  (plist-get misc :active-path)))
                           emacs-hmm-view--narrow-path
                           emacs-hmm--root-path)))
          (setq emacs-hmm-view--active active
                emacs-hmm-view--focus-canonical nil)
          (emacs-hmm-view--redraw active)
          (ignore-errors (emacs-hmm-view--goto-path active))))
      view)))

(add-to-list 'desktop-buffer-mode-handlers
             '(emacs-hmm-view-mode . emacs-hmm-view--desktop-restore))

(define-derived-mode emacs-hmm-view-mode special-mode "Emacs-HMM-View"
  "Major mode for the horizontal tree mind map view.

\\{emacs-hmm-view-mode-map}"
  (setq-local truncate-lines t)
  ;; The view has its own header line and imenu index; don't let
  ;; which-function-mode take over the mode line or build imenu eagerly.
  (setq-local which-func-mode nil)
  ;; The horizontal index can have tens of thousands of entries.  Keep imenu
  ;; from splitting it into one-letter submenus or truncating paths.
  (setq-local imenu-max-items 1000000)
  (setq-local imenu-max-item-length nil)
  (setq-local desktop-save-buffer #'emacs-hmm-view--desktop-save)
  (setq-local imenu-create-index-function #'emacs-hmm-view--imenu-index)
  (when (fboundp 'hl-line-mode)
    (hl-line-mode -1))
  (add-hook 'post-command-hook #'emacs-hmm-view--sync-from-source-point nil t)
  (add-hook 'post-command-hook #'emacs-hmm-view--update-overlay nil t)
  (add-hook 'post-command-hook #'emacs-hmm-view--recenter-view nil t)
  (add-hook 'window-selection-change-functions
            #'emacs-hmm-view--sync-from-source-point nil t)
  (add-hook 'window-buffer-change-functions
            #'emacs-hmm-view--sync-from-source-point nil t)
  (add-hook 'kill-buffer-hook #'emacs-hmm--jump-cache-cancel nil t))

(keymap-set emacs-hmm-view-mode-map "h" #'emacs-hmm-view-parent)
(keymap-set emacs-hmm-view-mode-map "l" #'emacs-hmm-view-child)
(keymap-set emacs-hmm-view-mode-map "u" #'emacs-hmm-view-parent)
(keymap-set emacs-hmm-view-mode-map "n" #'emacs-hmm-view-next-node)
(keymap-set emacs-hmm-view-mode-map "p" #'emacs-hmm-view-previous-node)
(keymap-set emacs-hmm-view-mode-map "C-n" #'emacs-hmm-view-next-sibling-only)
(keymap-set emacs-hmm-view-mode-map "C-p" #'emacs-hmm-view-previous-sibling-only)
(keymap-set emacs-hmm-view-mode-map "C-f" #'emacs-hmm-view-next-sibling-only)
(keymap-set emacs-hmm-view-mode-map "C-b" #'emacs-hmm-view-previous-sibling-only)
(keymap-set emacs-hmm-view-mode-map "M-n" #'emacs-hmm-view-nav-forward)
(keymap-set emacs-hmm-view-mode-map "M-p" #'emacs-hmm-view-nav-back)
(keymap-set emacs-hmm-view-mode-map "M-g i" #'emacs-hmm-view-imenu)
(keymap-set emacs-hmm-view-mode-map "M-g o" #'ignore)
(keymap-set emacs-hmm-view-mode-map "j" #'emacs-hmm-view-next-sibling)
(keymap-set emacs-hmm-view-mode-map "k" #'emacs-hmm-view-previous-sibling)
(keymap-set emacs-hmm-view-mode-map "<left>" #'emacs-hmm-view-parent)
(keymap-set emacs-hmm-view-mode-map "<right>" #'emacs-hmm-view-child)
(keymap-set emacs-hmm-view-mode-map "<down>" #'emacs-hmm-view-next-sibling)
(keymap-set emacs-hmm-view-mode-map "<up>" #'emacs-hmm-view-previous-sibling)
(keymap-set emacs-hmm-view-mode-map "g" #'emacs-hmm-view-root)
(keymap-set emacs-hmm-view-mode-map "G" #'emacs-hmm-view-last)
(keymap-set emacs-hmm-view-mode-map "R" #'emacs-hmm-view-root)
(keymap-set emacs-hmm-view-mode-map "TAB" #'emacs-hmm-view-toggle-node)
(keymap-set emacs-hmm-view-mode-map "SPC" #'emacs-hmm-view-toggle-node)
(keymap-set emacs-hmm-view-mode-map "S-TAB" #'emacs-hmm-view-toggle-all)
(keymap-set emacs-hmm-view-mode-map "C-c C-a" #'emacs-hmm-view-expand-all)
(keymap-set emacs-hmm-view-mode-map "E" #'emacs-hmm-view-expand-subtree)
(keymap-set emacs-hmm-view-mode-map "C-c C-f" #'emacs-hmm-view-fold-all)
(keymap-set emacs-hmm-view-mode-map "f" #'emacs-hmm-view-focus)
(keymap-set emacs-hmm-view-mode-map "s" #'emacs-hmm-view-narrow-to-subtree)
(keymap-set emacs-hmm-view-mode-map "S" #'emacs-hmm-view-widen)
(keymap-set emacs-hmm-view-mode-map "C-c C-n" #'emacs-hmm-view-narrow-to-subtree)
(keymap-set emacs-hmm-view-mode-map "C-c C-w" #'emacs-hmm-view-widen)
(keymap-set emacs-hmm-view-mode-map "C" #'emacs-hmm-view--center)
(keymap-set emacs-hmm-view-mode-map "e" #'emacs-hmm-view-rename-node)
(keymap-set emacs-hmm-view-mode-map "x" #'emacs-hmm-view-delete-node)
(keymap-set emacs-hmm-view-mode-map "m" #'emacs-hmm-view-toggle-mark)
(keymap-set emacs-hmm-view-mode-map "r" #'emacs-hmm-view-move-marked-nodes)
(keymap-set emacs-hmm-view-mode-map "V" #'emacs-hmm-view-toggle-freeform)
(keymap-set emacs-hmm-view-mode-map "C-c V" #'emacs-hmm-view-toggle-detail-current)
(keymap-set emacs-hmm-view-mode-map "v" #'emacs-hmm-view-toggle-detail-view)
(keymap-set emacs-hmm-view-mode-map "d" #'emacs-hmm-edit-detail)
(keymap-set emacs-hmm-view-mode-map "y" #'emacs-hmm-view-copy-node)
(keymap-set emacs-hmm-view-mode-map "C-y" #'emacs-hmm-view-yank)
(keymap-set emacs-hmm-view-mode-map "b" #'emacs-hmm-view-bookmark-node)
(keymap-set emacs-hmm-view-mode-map "C-c C-t" #'emacs-hmm-view-todo-toggle)
(keymap-set emacs-hmm-view-mode-map "t" #'emacs-hmm-view-tag-node)
(keymap-set emacs-hmm-view-mode-map "/" #'emacs-hmm-view-link-node)
(keymap-set emacs-hmm-view-mode-map "L" #'emacs-hmm-view-toggle-links)
(keymap-set emacs-hmm-view-mode-map "M-g b" #'emacs-hmm-view-bookmark-jump)
(keymap-set emacs-hmm-view-mode-map "a" #'emacs-hmm-view-add-sibling)
(keymap-set emacs-hmm-view-mode-map "c" #'emacs-hmm-view-add-child)
(keymap-set emacs-hmm-view-mode-map "M-RET" #'emacs-hmm-view-add-sibling)
(keymap-set emacs-hmm-view-mode-map "RET" #'emacs-hmm-view-ret)
(keymap-set emacs-hmm-view-mode-map "o" #'emacs-hmm-show-detail)
(keymap-set emacs-hmm-view-mode-map "q" #'emacs-hmm-view-quit)

(defun emacs-hmm-view--nav-goto ()
  "Jump to the current navigation-history entry."
  (let ((labels (nth emacs-hmm--nav-index emacs-hmm--nav-history)))
    (unless labels
      (user-error "No navigation entry"))
    (let ((path (ignore-errors (emacs-hmm--path-for-labels labels))))
      (unless path
        (user-error "Navigation target no longer exists"))
      (emacs-hmm--expand-ancestors path)
      (setq emacs-hmm-view--focus-canonical nil
            emacs-hmm-view--active path)
      (let ((emacs-hmm--nav-suppress t))
        (emacs-hmm-view--redraw path)
        (emacs-hmm-view--goto-path path)))))

(defun emacs-hmm-view-nav-forward ()
  "Go forward in horizontal navigation history."
  (interactive)
  (unless (< emacs-hmm--nav-index (1- (length emacs-hmm--nav-history)))
    (user-error "No next jump"))
  (setq emacs-hmm--nav-index (1+ emacs-hmm--nav-index))
  (emacs-hmm-view--nav-goto))

(defun emacs-hmm-view-nav-back ()
  "Go back in horizontal navigation history."
  (interactive)
  (unless (> emacs-hmm--nav-index 0)
    (user-error "No previous jump"))
  (setq emacs-hmm--nav-index (1- emacs-hmm--nav-index))
  (emacs-hmm-view--nav-goto))

(defun emacs-hmm-view--imenu-index ()
  "Return imenu entries for the visible view nodes."
  (when (hash-table-p emacs-hmm-view--ranges)
    (let (entries)
      (maphash (lambda (path range)
                 (push (cons (emacs-hmm--breadcrumb-reverse path) (car range))
                       entries))
               emacs-hmm-view--ranges)
      (nreverse entries))))

(defun emacs-hmm-view--jump-candidates ()
  "Return jump candidates within the narrowed subtree, or nil for all nodes."
  (when emacs-hmm-view--narrow-path
    (let ((scope emacs-hmm-view--narrow-path))
      (cl-remove-if-not
       (lambda (entry)
         (emacs-hmm--path-prefix-p scope (append (cdr entry) nil)))
       (emacs-hmm--jump-index)))))

(defun emacs-hmm-view--read-node-jump (&optional allow-empty prompt)
  "Prompt for a node, restricted to the current narrow scope when set.
PROMPT overrides the default completion prompt."
  (emacs-hmm--read-node-jump (emacs-hmm-view--jump-candidates)
                              allow-empty prompt))

(defun emacs-hmm-view-imenu ()
  "Jump to a node chosen by its path, with standard tag filtering.
Completion shows nodes from the node up to the root.  Type `t:' to pick
tags and narrow the node list."
  (interactive)
  (emacs-hmm--nav-note-current)
  (let* ((entry (emacs-hmm-view--read-node-jump))
         (path (append (cdr entry) nil)))
    (emacs-hmm--expand-ancestors path)
    (setq emacs-hmm-view--focus-canonical nil
          emacs-hmm-view--active path)
    (emacs-hmm-view--redraw path)
    (emacs-hmm-view--goto-path path)
    (emacs-hmm--nav-record path)
    (message "Jumped to %s" (car entry))))

;;;###autoload
(defun emacs-hmm-view (&optional source no-display)
  "Open a horizontal view for SOURCE or the current map.
When NO-DISPLAY is non-nil, create and return the view buffer without
selecting a window for it."
  (interactive)
  (let* ((source (or source
                     (and (buffer-file-name) (current-buffer))
                     (find-file-noselect
                      (read-file-name "Mind map: " nil nil t))))
         (file (buffer-file-name source))
         (_save (emacs-hmm-view--maybe-save-source source))
         (annotations (emacs-hmm--read-view-annotations file))
         (org-path (with-current-buffer source (save-excursion
                     (emacs-hmm--org-point-path))))
         (source-point (with-current-buffer source (save-excursion (point)))))
    (unless file
      (user-error "The mind map is not visiting a file"))
    (let ((buffer (get-buffer-create
                   (format "*Emacs-HMM View: %s*" (buffer-name source)))))
      (with-current-buffer buffer
        (unless (derived-mode-p 'emacs-hmm-view-mode)
          (emacs-hmm-view-mode)
          (setq emacs-hmm--nav-history nil
                emacs-hmm--nav-index -1
                emacs-hmm--nav-suppress nil))
        (setq emacs-hmm--source source
              emacs-hmm--file file
              emacs-hmm--tree
              (or (and (not (with-current-buffer source (save-excursion
                              (buffer-modified-p))))
                       (plist-get annotations :tree))
                  (with-current-buffer source (save-excursion
                    (save-restriction
                      (widen)
                      (emacs-hmm-parse-string (buffer-string))))))
              emacs-hmm--details (plist-get annotations :details)
              emacs-hmm--links (plist-get annotations :links)
              emacs-hmm--tags (plist-get annotations :tags)
              emacs-hmm--bookmarks (plist-get annotations :bookmarks)
              emacs-hmm--todo (plist-get annotations :todo)
              emacs-hmm-view--focus-canonical nil
              emacs-hmm-view--last-source-point source-point
              emacs-hmm-view--last-source-path org-path
              emacs-hmm-view--active (or org-path
                                         emacs-hmm-view--active
                                         '(root)))
        (emacs-hmm-view--remember-source-state)
        (let ((focus (if (and org-path
                              (ignore-errors (emacs-hmm--node-at org-path) t))
                         org-path
                       emacs-hmm--root-path)))
          (setq emacs-hmm--collapsed (make-hash-table :test 'equal))
          (emacs-hmm--focus-path focus)
          (setq emacs-hmm-view--focus-canonical focus))
        (emacs-hmm-view--redraw emacs-hmm-view--active)
        (emacs-hmm--jump-cache-schedule)
        (when (< emacs-hmm--nav-index 0)
          (emacs-hmm--nav-record emacs-hmm-view--active)))
      (with-current-buffer source (save-excursion
        (add-hook 'after-save-hook #'emacs-hmm-view--refresh-source-views nil t)
        (add-hook 'after-revert-hook #'emacs-hmm-view--refresh-source-views nil t)))
      (unless no-display
        (switch-to-buffer buffer)
        ;; The first draw happens before the buffer is displayed; recenter
        ;; it now that its window size is known.
        (with-current-buffer buffer
          (emacs-hmm-view--recenter-view)))
      buffer)))

(provide 'emacs-hmm)
;;; emacs-hmm.el ends here
