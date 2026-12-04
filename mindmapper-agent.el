;;; mindmapper-agent.el --- Expand mind map nodes with agent-shell  -*- lexical-binding: t; -*-

;; Author: Serban Dobrau
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1") (mindmapper "0.1.0"))
;; Keywords: outlines, tools, ai
;; URL: https://example.invalid/mindmapper

;;; Commentary:

;; Optional integration between `mindmapper' and `agent-shell'.
;;
;; From a mind map, `mindmapper-agent-super-explain' asks an agent to
;; recursively add concept nodes under the node at point.  The prompt
;; includes the node's whole ancestor path so the agent has the
;; surrounding context.  Concept nodes get a short explanation stored as
;; their detail; value and directive leaves get an inline
;; `NODE: explanation` label.
;;
;; Each mind map file gets its own agent shell buffer, so expanding
;; nodes in one map never dirties the conversation for another.  The
;; agent defaults to DeepSeek; customize `mindmapper-agent' to use any
;; other agent-shell agent, or a function returning a config alist.
;;
;; Load this file to enable the feature:
;;
;;     (require 'mindmapper-agent)

;;; Code:

(require 'cl-lib)
(require 'map)
(require 'seq)
(require 'mindmapper)

(declare-function agent-shell-insert "agent-shell")
(declare-function agent-shell-interrupt "agent-shell")
(declare-function agent-shell--new-shell "agent-shell")
(declare-function agent-shell--resolved-agent-configs "agent-shell")
(declare-function agent-shell-subscribe-to "agent-shell")
(declare-function agent-shell-unsubscribe "agent-shell")
(declare-function shell-maker-busy "shell-maker")
(defvar agent-shell-buffer-name-format)

(defgroup mindmapper-agent nil
  "Expand mind map nodes with an agent shell."
  :group 'mindmapper
  :prefix "mindmapper-agent-")

(defconst mindmapper-agent-expert-prompt
  "You are an expert in {context}. Explain a detailed and deep and thorough mindmap of {node}, as complete as possible."
  "Canonical expert prompt used by detail and follow-up requests.
It is a constant so the expert framing and node context cannot drift
between those modes.")

(defcustom mindmapper-agent 'deepseek
  "Agent used to expand mind map nodes.

Either a symbol matching an `agent-shell' agent identifier (for
example `deepseek', `claude-code', `codex', `gemini-cli') or a
function of no arguments returning an `agent-shell' agent config
alist."
  :type '(choice (symbol :tag "Agent identifier")
                 (function :tag "Function returning a config"))
  :group 'mindmapper-agent)

(defcustom mindmapper-agent-count 4
  "Number of new child nodes to request from the agent."
  :type 'integer
  :safe #'integerp
  :group 'mindmapper-agent)

(defcustom mindmapper-agent-buffer-name-function
  #'mindmapper-agent--default-buffer-name
  "Function returning the agent shell buffer name for a mind map FILE.
It is called with one argument, the absolute file name."
  :type 'function
  :group 'mindmapper-agent)

(defcustom mindmapper-agent-detail-question
  "Explain this node in detail, using its parent nodes as context."
  "Default question used by `mindmapper-agent-explain-node'."
  :type 'string
  :group 'mindmapper-agent)

(defcustom mindmapper-agent-answer-instructions
  '((brief . "Answer briefly: at most three short sentences.  No lists, headings, or code blocks.")
    (detailed . "Answer in detail, using short lists or headings and concrete examples where useful."))
  "Extra instructions appended for each answer style.
Keys are `brief' and `detailed'; values are strings."
  :type '(alist :key-type symbol :value-type string)
  :group 'mindmapper-agent)

(defcustom mindmapper-agent-detail-child-prompt
  "You are a principal engineer with deep knowledge of the technologies in the context path. Write a detailed explanation of the target node in the context of its parents.

Context path: {context}
Node to detail: {node}

First decide whether the node is syntax-bearing: a directive, configuration line, command, policy rule, regex, file-format line, code fragment, or any text containing tokens, fields, operators, flags, assignments or placeholders.
- If it is syntax-bearing, explain EVERY syntactic element in order, using compact \"token = meaning\" phrases: selectors, fields, operators, flags, assignments, actions, quoting and defaults. Do not omit any token. Then give one concrete example. Length may exceed 70 words when needed.
- If it is a normal concept, write 2–4 sentences, at most 70 words, explaining what it is or does, why it matters, and end with one concrete example.

Output only the explanation text:
- one plain-text line; no child nodes, bullets, headings, numbering, quotes, markdown, fences or commentary;
- do not repeat the node label.

Syntax example:
\"%wheel = members of the wheel group; ALL = any host; (ALL) = run as any user; NOPASSWD: = no password prompt; ALL = any command. Example: %wheel ALL=(ALL) NOPASSWD: ALL.\"

Normal example:
\"DNF module streams let a repository expose multiple versions of the same package. They select a stream such as nodejs:20 and switch with dnf module reset/enable. Example: dnf module list nodejs.\""
  "Legacy detail prompt template; retained for compatibility.
`mindmapper-agent-detail-child' now uses the canonical
`mindmapper-agent-expert-prompt' instead."
  :type 'string
  :group 'mindmapper-agent)

(defcustom mindmapper-agent-super-explain-prompt
  "Build a clean, navigable mindmap of {NODE}.

Return only an indented outline. The first line must be exactly {NODE}. Do not use bullets, numbering, headings, code fences, or commentary.

Organize the map in learning order:
1. Overview: the problem {NODE} solves and the end-to-end idea.
2. How it works: the packet/request flow and the key decisions in sequence.
3. Components and state: the parts involved, what each one does, and what state is kept.
4. Concepts and variants: the important types and terms, grouped by how they relate.
5. Operations and failure modes: what normally happens, what breaks, and how to reason about it.

Rules:
- Put the overview first; do not start with taxonomy, history, or vendor details.
- One concept per node. Use short labels, optionally `Key: one-line explanation`.
- Each child must belong to its parent; do not repeat the same concept in different branches.
- Connect related ideas by grouping them under the mechanism they belong to. Use a single `Related:` child only when the connection is genuinely non-obvious.
- Keep the top level to roughly 6–8 branches, ordered from high-level flow to detail.
- Go as deep as the topic requires, but do not add empty levels, single-child chains, or filler.
- Omit history, RFC lists, command cheat sheets, and tangential comparisons unless they are essential to understanding.
- Prefer completeness of the mental model over completeness of trivia."
  "Prompt template used by `mindmapper-agent-super-explain'.
`{NODE}' and `{context}' are expanded from the node at point."
  :type 'string
  :group 'mindmapper-agent)

(defcustom mindmapper-agent-follow-up-prompt
  "Write me a very detailed mindmap of {node}. It should cover everything.

Context path: {context}
Existing children:
{children}

Add only new branches below {node}. Do not repeat existing children.
{extra}"
  "Legacy follow-up prompt template; retained for compatibility.
`mindmapper-agent-follow-up-node' now uses the canonical
`mindmapper-agent-expert-prompt' instead."
  :type 'string
  :group 'mindmapper-agent)

(defcustom mindmapper-agent-child-prompt
  "Build a compact, navigable mindmap of {NODE}.

Return only an indented outline. The first line must be exactly {NODE}. Do not use bullets, numbering, headings, code fences, or commentary.

Below that line:
- Add a `Definition:` child with one short sentence saying what {NODE} is.
- Add the key subconcepts as siblings of that definition.
- Add a second level beneath a subconcept only when it is needed to make the idea clear.

Rules:
- Keep it small: one concept per node, short labels, optionally `Key: one-line explanation`.
- Each child must belong to its parent; do not repeat concepts in different branches.
- Add at most {levels} levels below the first line, and only where they clarify the concept.
- Omit history, RFC lists, command cheat sheets, and tangential comparisons.
- Stop when the concept is clear; no empty levels, single-child chains, or filler.
- Prefer a complete small picture over exhaustive detail."
  "Prompt template used by `C-u ?' to explain the node by expanding it.
`{NODE}' is replaced with the label of the node at point; `{context}'
is replaced with its path from the root.  `{levels}' is replaced with
`mindmapper-agent-child-levels'."
  :type 'string
  :group 'mindmapper-agent)

(defcustom mindmapper-agent-child-levels 2
  "Maximum number of node levels `C-u ?' may insert.
The prompt asks for a compact mindmap; this value enforces the upper
bound after the answer is parsed."
  :type 'integer
  :safe #'integerp
  :group 'mindmapper-agent)

(defcustom mindmapper-agent-question-prompt-function
  #'mindmapper-agent--default-question-prompt
  "Function building a question prompt.
It is called with the same context plist as the node context plus the
user's QUESTION string."
  :type 'function
  :group 'mindmapper-agent)

(defvar mindmapper-agent--buffers (make-hash-table :test 'equal)
  "Map from mind map file name to its agent shell buffer.")

(defun mindmapper-agent--default-buffer-name (file)
  "Return the default agent buffer name for FILE."
  (format "*Mindmap Agent: %s*" (file-name-nondirectory file)))

;;; Context

(defun mindmapper-agent--current-label ()
  "Return the label of the source line at point."
  (string-trim (buffer-substring-no-properties
                (line-beginning-position) (line-end-position))))

(defun mindmapper-agent--labels-for-path (path)
  "Return the labels from the root down to PATH."
  (let ((node mindmapper--tree)
        (labels (list (mindmapper-node-label mindmapper--tree))))
    (dolist (index (cdr path))
      (setq node (nth index (mindmapper-node-children node)))
      (push (mindmapper-node-label node) labels))
    (nreverse labels)))

(defun mindmapper-agent--map-context ()
  "Return the expansion context for the node at point in a rendered map."
  (let ((path (mindmapper--path-at-point)))
    (unless path
      (user-error "Point is not on a node"))
    (let* ((node (mindmapper--node-at path))
           (parent-path (butlast path))
           (siblings
            (when parent-path
              (let ((parent (mindmapper--node-at parent-path)))
                (delq nil (mapcar (lambda (child)
                                    (unless (eq child node)
                                      (mindmapper-node-label child)))
                                  (mindmapper-node-children parent))))))
           (file (or mindmapper--file
                     (and (buffer-live-p mindmapper--source)
                          (buffer-file-name mindmapper--source)))))
      (list :file file
            :label (mindmapper-node-label node)
            :path (mindmapper-agent--labels-for-path path)
            :indent (* mindmapper-indent (1- (length path)))
            :children (mapcar #'mindmapper-node-label
                              (mindmapper-node-children node))
            :siblings siblings
            :count mindmapper-agent-count))))

(defun mindmapper-agent--source-ancestors (indent)
  "Return the labels of the source ancestors of a node indented INDENT."
  (let ((ancestors nil)
        (target indent))
    (save-excursion
      (while (and (> target 0)
                  (zerop (forward-line -1)))
        (unless (looking-at-p "[ \t]*$")
          (let ((line-indent (current-indentation)))
            (when (< line-indent target)
              (push (mindmapper-agent--current-label) ancestors)
              (setq target line-indent))))))
    ancestors))

(defun mindmapper-agent--source-children (indent)
  "Return the labels of the direct children of a node indented INDENT."
  (let ((entries nil))
    (save-excursion
      (while (and (zerop (forward-line 1))
                  (or (looking-at-p "[ \t]*$")
                      (> (current-indentation) indent)))
        (unless (looking-at-p "[ \t]*$")
          (push (cons (current-indentation)
                      (mindmapper-agent--current-label))
                entries))))
    (when entries
      (let ((level (cl-loop for (level . _) in entries minimize level)))
        (cl-loop for (line-indent . label) in (nreverse entries)
                 when (= line-indent level)
                 collect label)))))

(defun mindmapper-agent--source-context ()
  "Return the expansion context for the node at point in a source buffer."
  (let ((indent (current-indentation))
        (label (mindmapper-agent--current-label)))
    (when (string-empty-p label)
      (user-error "Point is not on a node"))
    (list :file (buffer-file-name)
          :label label
          :path (append (mindmapper-agent--source-ancestors indent)
                        (list label))
          :indent indent
          :children (mindmapper-agent--source-children indent)
          :siblings nil
          :count mindmapper-agent-count)))

(defun mindmapper-agent--context ()
  "Return the expansion context for the node at point."
  (cond
   ((derived-mode-p 'mindmapper-map-mode)
    (mindmapper-agent--map-context))
   ((derived-mode-p 'mindmapper-mode)
    (mindmapper-agent--source-context))
   (t (user-error "Not in a mind map buffer"))))

;;; The prompt

(defun mindmapper-agent--default-question-prompt (context question)
  "Build the default question prompt from CONTEXT and QUESTION."
  (let* ((file (plist-get context :file))
         (label (plist-get context :label))
         (path (plist-get context :path))
         (children (plist-get context :children))
         (siblings (plist-get context :siblings)))
    (unless file
      (user-error "The mind map is not visiting a file"))
    (format
     "A question about a node in a text mind map.

File: %s

Node: %s
Path from the root: %s%s

Parent nodes (context):
%s

Existing children:
%s

Question: %s

You may read the file for the full context.  Answer the question in the
chat.  Do not modify any file unless the question explicitly asks for a
change."
     file
     label
     (mapconcat #'identity path " › ")
     (if siblings
         (format "\nSiblings under the parent:\n%s"
                 (mapconcat (lambda (sibling) (concat "  - " sibling))
                            siblings "\n"))
       "")
     (let ((parents (butlast path)))
       (if parents
           (mapconcat (lambda (parent) (concat "  - " parent))
                      parents "\n")
         "  (none)"))
     (if children
         (mapconcat (lambda (child) (concat "  - " child)) children "\n")
       "  (none)")
     question)))

(defun mindmapper-agent--expert-prefix (context node)
  "Return the canonical expert prompt filled with CONTEXT and NODE."
  (let ((text (string-replace "{context}" context
                              mindmapper-agent-expert-prompt)))
    (string-replace "{node}" node text)))

(defun mindmapper-agent--fill-node-prompt (template context node detail)
  "Fill TEMPLATE with CONTEXT, NODE and optional DETAIL.
The canonical expert prompt is always prepended."
  (let ((text (string-replace "{context}" context template)))
    (setq text (string-replace "{node}" node text))
    (setq text
          (if (or (null detail) (string-empty-p detail))
              (string-replace "{detail}" "" text)
            (if (string-match-p "{detail}" text)
                (string-replace "{detail}" detail text)
              (concat text "\n\nUse this existing description of \"" node
                      "\" as extra context:\n" detail))))
    text))

(defun mindmapper-agent--fill-template (template context node)
  "Fill TEMPLATE for NODE in CONTEXT.
`{NODE}', `{node}', `{context}' and `{levels}' are expanded."
  (let* ((path (mapconcat #'identity (plist-get context :path) " › "))
         (text (string-replace "{context}" path template)))
    (setq text (string-replace "{levels}"
                               (number-to-string
                                mindmapper-agent-child-levels)
                               text))
    (setq text (string-replace "{NODE}" node text))
    (string-replace "{node}" node text)))

(defun mindmapper-agent--child-prompt (context node)
  "Fill the child prompt for NODE in CONTEXT.
Both `{NODE}' and the older lowercase `{node}' are accepted, and
`{context}' expands to the node's path from the root."
  (mindmapper-agent--fill-template
   mindmapper-agent-child-prompt context node))

;;; Talking to agent-shell

(defun mindmapper-agent--ensure ()
  "Make sure `agent-shell' is available."
  (require 'agent-shell nil t)
  (unless (fboundp 'agent-shell-insert)
    (user-error "agent-shell is not available; install it first")))

(defun mindmapper-agent--config ()
  "Return the `agent-shell' config for `mindmapper-agent'."
  (mindmapper-agent--ensure)
  (cond
   ((functionp mindmapper-agent) (funcall mindmapper-agent))
   ((fboundp 'agent-shell--resolved-agent-configs)
    (or (seq-find (lambda (config)
                    (eq (map-elt config :identifier) mindmapper-agent))
                  (agent-shell--resolved-agent-configs))
        (user-error "No agent-shell agent with identifier %S"
                    mindmapper-agent)))
   (t (user-error "agent-shell is not available"))))

(defun mindmapper-agent--buffer (file config)
  "Return the agent shell buffer for FILE, creating it with CONFIG.
Each mind map gets its own buffer, tracked in
`mindmapper-agent--buffers'."
  (let ((existing (gethash file mindmapper-agent--buffers)))
    (if (buffer-live-p existing)
        existing
      (let* ((name (generate-new-buffer-name
                    (funcall mindmapper-agent-buffer-name-function file)))
             ;; `agent-shell--start' derives the buffer name through this
             ;; variable; pin it so the buffer is named per mind map.
             (agent-shell-buffer-name-format
              (lambda (_agent-name _project-name) name))
             (buffer (agent-shell--new-shell
                      :location (file-name-directory file)
                      :config config
                      :no-display t)))
        (with-current-buffer buffer
          (setq-local mindmapper-agent-file file)
          (add-hook 'kill-buffer-hook
                    (lambda ()
                      (when (equal (gethash file mindmapper-agent--buffers)
                                   buffer)
                        (remhash file mindmapper-agent--buffers)))
                    nil t))
        (puthash file buffer mindmapper-agent--buffers)
        buffer))))

(defun mindmapper-agent--repair-when-done (buffer context)
  "Repair an echoed node in BUFFER once its current turn completes.
CONTEXT identifies the node that was expanded."
  (let ((subscription nil))
    (setq subscription
          (agent-shell-subscribe-to
           :shell-buffer buffer
           :event 'turn-complete
           :on-event
           (lambda (_event)
             (ignore-errors
               (agent-shell-unsubscribe :subscription subscription))
             (mindmapper-agent--repair-echoed-node context)
             (mindmapper-agent--extract-subtree-explanations context)
             (mindmapper-agent--focus-expanded context))))))

;;; Answers: capturing, popups, and node insertion

(defcustom mindmapper-agent-popup-max-pixel-width 800
  "Maximum width of an answer popup, in pixels."
  :type 'integer
  :group 'mindmapper-agent)

(defcustom mindmapper-agent-popup-max-pixel-height 600
  "Maximum height of an answer popup, in pixels."
  :type 'integer
  :group 'mindmapper-agent)

(defcustom mindmapper-agent-popup-border-width 1
  "Width of an answer popup's border, in pixels."
  :type 'integer
  :group 'mindmapper-agent)

(defcustom mindmapper-agent-popup-offset 2
  "Gap between the node and its answer popup, in pixels."
  :type 'integer
  :group 'mindmapper-agent)

(defvar-local mindmapper-answer--detail-context nil
  "Node context when this popup shows node detail data.")

(defvar mindmapper-answer--frame nil
  "Child frame currently showing an answer, or nil.")

(defvar mindmapper-answer-frame-parameters
  '((left . -1)
    (top . -1)
    (width . 0)
    (height . 0)
    (fullscreen . nil)
    ;; Clicking the popup may focus it, but mapping it must not steal
    ;; focus from the mind map.
    (no-accept-focus . nil)
    (no-focus-on-map . t)
    (min-width . 0)
    (min-height . 0)
    (vertical-scroll-bars . nil)
    (horizontal-scroll-bars . nil)
    (left-fringe . 0)
    (right-fringe . 0)
    (menu-bar-lines . 0)
    (tool-bar-lines . 0)
    (line-spacing . 0)
    (unsplittable . t)
    (undecorated . t)
    (visibility . nil)
    (mouse-wheel-frame . nil)
    (no-other-frame . t)
    (cursor-type . nil)
    (inhibit-double-buffering . t)
    (drag-internal-border . t)
    (no-special-glyphs . t)
    (desktop-dont-save . t)
    (tab-bar-lines . 0)
    (tab-bar-lines-keep-state . 1))
  "Frame parameters for the answer popup.
Adapted from the child frame parameters used by
`eldoc-box-hover-at-point-mode', with the per-popup values computed by
`mindmapper-answer--frame-parameters'.")

(defun mindmapper-answer--frame-parameters (parent)
  "Return child frame parameters for a popup parented to PARENT."
  (append
   `((parent-frame . ,parent)
     (minibuffer . ,(minibuffer-window parent))
     (internal-border-width . ,mindmapper-agent-popup-border-width))
   mindmapper-answer-frame-parameters))

(defun mindmapper-answer--frame-visible-p ()
  "Return non-nil when the answer popup is on screen."
  (and (frame-live-p mindmapper-answer--frame)
       (frame-visible-p mindmapper-answer--frame)))

(defun mindmapper-answer--hide ()
  "Delete the answer popup, if one is showing."
  (when (frame-live-p mindmapper-answer--frame)
    (let ((frame mindmapper-answer--frame)
          (parent (frame-parameter mindmapper-answer--frame 'parent-frame)))
      (when (eq (selected-frame) frame)
        (when (frame-live-p parent)
          (select-frame-set-input-focus parent)))
      (delete-frame frame)))
  (setq mindmapper-answer--frame nil))

(defun mindmapper-answer--border-color ()
  "Return a color to draw around the answer popup."
  (let ((color (face-attribute 'border :background nil t)))
    (if (memq color '(nil unspecified))
        (let ((foreground (face-attribute 'default :foreground nil t)))
          (if (memq foreground '(nil unspecified)) "gray50" foreground))
      color)))

(defvar mindmapper-answer-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map special-mode-map)
    map)
  "Keymap for `mindmapper-answer-mode'.")

(define-derived-mode mindmapper-answer-mode special-mode "Mindmap-Answer"
  "Major mode for an answer shown in a popup child frame.
Press \\[mindmapper-answer-quit] or \\[keyboard-quit] to close it."
  (setq-local truncate-lines nil)
  (setq-local word-wrap t)
  (setq-local mode-line-format nil)
  (setq-local header-line-format nil)
  (visual-line-mode 1))

(keymap-set mindmapper-answer-mode-map "q" #'mindmapper-answer-quit)
(keymap-set mindmapper-answer-mode-map "C-g" #'mindmapper-answer-quit)
(keymap-set mindmapper-answer-mode-map "M-n" #'mindmapper-popup-scroll-down)
(keymap-set mindmapper-answer-mode-map "M-p" #'mindmapper-popup-scroll-up)

(defun mindmapper-answer-quit ()
  "Close the answer popup."
  (interactive)
  (if (mindmapper-answer--frame-visible-p)
      (mindmapper-answer--hide)
    (quit-window)))

;;; TODO: M-n/M-p scrolling of the real child-frame popup is a known
;;; issue; only the normal-window fallback is tested.  See TODO.md.

(defun mindmapper-answer--scroll-window ()
  "Return the window of the answer popup, if it is visible."
  (cond
   ((mindmapper-answer--frame-visible-p)
    (frame-selected-window mindmapper-answer--frame))
   ((get-buffer-window "*Mindmap Answer*" t))
   (t nil)))

(defun mindmapper-answer--scroll (lines)
  "Scroll the answer popup by LINES, or the current window if none."
  (let ((window (mindmapper-answer--scroll-window)))
    (if (window-live-p window)
        (with-selected-window window
          (let ((start (window-start)))
            (goto-char start)
            (vertical-motion lines)
            (let ((new (point)))
              (when (/= new start)
                (set-window-start window new)
                (set-window-point window new)))))
      (let ((start (window-start)))
        (save-excursion
          (goto-char start)
          (vertical-motion lines)
          (let ((new (point)))
            (when (/= new start)
              (set-window-start nil new))))))))

(defun mindmapper-popup-scroll-down ()
  "Scroll the answer popup down one line.
With no popup visible, scroll the current window instead."
  (interactive)
  (mindmapper-answer--scroll 1))

(defun mindmapper-popup-scroll-up ()
  "Scroll the answer popup up one line.
With no popup visible, scroll the current window instead."
  (interactive)
  (mindmapper-answer--scroll -1))

(defun mindmapper-answer-focus ()
  "Focus the answer popup so that it can be scrolled."
  (interactive)
  (unless (mindmapper-answer--frame-visible-p)
    (user-error "No answer popup is showing"))
  (set-frame-parameter mindmapper-answer--frame 'no-accept-focus nil)
  (set-frame-parameter mindmapper-answer--frame 'no-focus-on-map nil)
  (set-frame-parameter mindmapper-answer--frame 'cursor-type 'bar)
  (select-frame-set-input-focus mindmapper-answer--frame))

(defun mindmapper-answer--quit-on-C-g ()
  "Hide the answer popup when `keyboard-quit' is pressed outside it."
  (when (and (mindmapper-answer--frame-visible-p)
             (not (eq (selected-frame) mindmapper-answer--frame)))
    (mindmapper-answer--hide)))

(advice-add 'keyboard-quit :before #'mindmapper-answer--quit-on-C-g)

(defun mindmapper-answer--fill-buffer (text title)
  "Fill the answer buffer with TITLE and TEXT, and return it."
  (let ((buffer (get-buffer-create "*Mindmap Answer*")))
    (with-current-buffer buffer
      (let ((inhibit-read-only t))
        (erase-buffer)
        (when (and title (not (string-empty-p (string-trim title))))
          (insert (propertize title 'face 'bold) "\n\n"))
        (insert (if (string-empty-p (string-trim text))
                    "(The agent returned no text.)"
                  text))
        (goto-char (point-min)))
      (mindmapper-answer-mode)
      (setq-local mindmapper-answer--detail-context nil))
    buffer))

(defun mindmapper-answer--pixel-position (window position)
  "Return pixel coordinates of POSITION in WINDOW, relative to its frame.
POSITION is a buffer position or marker in WINDOW's buffer."
  (let* ((visible (pos-visible-in-window-p position window t))
         (edges (window-edges window nil nil t))
         (char-width (frame-char-width (window-frame window)))
         (char-height (frame-char-height (window-frame window))))
    (if visible
        (cons (+ (car visible) (car edges))
              (+ (cadr visible) (cadr edges)))
      ;; The anchor scrolled out of view: put the popup at the top of
      ;; the window's text area.
      (cons (+ (car edges) char-width)
            (+ (cadr edges) char-height)))))

(defun mindmapper-answer--popup-position (width height window position)
  "Return pixel coordinates for a popup of WIDTH by HEIGHT near POSITION.
WINDOW is the window displaying the node.  Prefer below the node, and
flip above it when there is not enough room underneath."
  (let* ((frame (window-frame window))
         (point-pos (mindmapper-answer--pixel-position window position))
         (x (car point-pos))
         (y (cdr point-pos))
         (char-width (frame-char-width frame))
         (char-height (frame-char-height frame))
         (offset mindmapper-agent-popup-offset)
         (inner-width (frame-inner-width frame))
         (inner-height (frame-inner-height frame))
         (max-x (max 0 (- inner-width width char-width)))
         (x (max 0 (min x max-x)))
         (below (+ y char-height offset)))
    (cons x
          (if (<= (+ below height) inner-height)
              below
            (max 0 (- y height offset))))))

(defun mindmapper-agent--show-answer (text title &optional window anchor)
  "Show TEXT in a popup child frame near ANCHOR in WINDOW.
TITLE is shown as a heading.  WINDOW and ANCHOR identify the node the
answer belongs to; when they are nil or stale, use the selected window
and its point.  On a terminal, fall back to a normal window.

The frame is positioned like `eldoc-box-hover-at-point-mode': just
below the node, sized to the text, and it does not take input focus
when it appears.  Click it to focus and scroll; `q' or `C-g' closes it."
  (let ((buffer (mindmapper-answer--fill-buffer text title)))
    (let* ((anchor-buffer (and (markerp anchor)
                               (marker-buffer anchor)))
           (map-window
            (or (and (window-live-p window)
                     (eq (window-buffer window) anchor-buffer)
                     window)
                (and (buffer-live-p anchor-buffer)
                     (get-buffer-window anchor-buffer t))
                (selected-window)))
           (anchor (if (and (markerp anchor)
                            (buffer-live-p anchor-buffer)
                            (eq (window-buffer map-window) anchor-buffer))
                       anchor
                     (window-point map-window)))
           (parent (window-frame map-window)))
      (if (not (display-graphic-p parent))
          (display-buffer buffer)
        (let* ((old-window (and (mindmapper-answer--frame-visible-p)
                                (frame-selected-window
                                 mindmapper-answer--frame)))
               (answer-window
                (if (window-live-p old-window)
                    old-window
                  (display-buffer-in-child-frame
                   buffer
                   `((child-frame-parameters
                      . ,(mindmapper-answer--frame-parameters parent))
                     (no-other-window . t)
                     (no-delete-other-windows . t))))))
          (unless (window-live-p answer-window)
            (user-error "Could not create the answer popup"))
          (let ((frame (window-frame answer-window)))
            (setq mindmapper-answer--frame frame)
            (set-window-dedicated-p answer-window nil)
            (set-window-buffer answer-window buffer)
            (set-window-dedicated-p answer-window t)
            (set-frame-parameter frame 'parent-frame parent)
            (set-face-attribute 'internal-border frame
                                :background
                                (mindmapper-answer--border-color))
            (when (facep 'child-frame-border)
              (set-face-background 'child-frame-border
                                   (mindmapper-answer--border-color)
                                   frame))
            (let* ((parent-width (frame-inner-width parent))
                   (parent-height (frame-inner-height parent))
                   (max-width (max 80 (min mindmapper-agent-popup-max-pixel-width
                                           (- parent-width 32))))
                   (max-height (max 40 (min mindmapper-agent-popup-max-pixel-height
                                            (- parent-height 32))))
                   (border (* 2 mindmapper-agent-popup-border-width))
                   (char-width (frame-char-width frame))
                   (size (window-text-pixel-size
                          answer-window nil nil max-width max-height t))
                   (width (min max-width
                               (max 80 (+ (car size) border char-width))))
                   (height (min max-height
                                (max 40 (+ (cdr size) border)))))
              (let ((frame-resize-pixelwise t))
                (set-frame-size frame width height t))
              (let ((position (mindmapper-answer--popup-position
                               width height map-window anchor)))
                (set-frame-position frame (car position) (cdr position)))
              (make-frame-visible frame)
              (set-frame-parameter frame 'cursor-type nil))))))))

(defvar-local mindmapper-agent--awaiting nil
  "Non-nil while this agent shell buffer is waiting for an answer.")

(defvar-local mindmapper-agent--capture-cleanup nil
  "Function that cancels the active capture in this agent buffer.")

(defvar-local mindmapper-agent--queue nil
  "Pending captures for this agent buffer.
Each entry is (PROMPT CALLBACK LABEL ORIGIN).")

(defconst mindmapper-agent--progress-width 10
  "Number of cells in the mode-line progress bar.")

(defvar mindmapper-agent--progress-token 0
  "Token identifying the current mode-line progress display.")

(defvar mindmapper-agent--progress-timer nil
  "Timer animating the mode-line progress bar.")

(defvar mindmapper-agent--progress-buffer nil
  "Buffer whose mode line shows the progress bar.")

(defvar mindmapper-agent--progress-label nil
  "Node label shown in the progress bar.")

(defvar mindmapper-agent--progress-shell nil
  "Agent buffer whose queue is shown in the progress help.")

(defvar mindmapper-agent--progress-pending nil
  "Labels still waiting in a command-level batch, shown in the hover help.")

(defvar mindmapper-agent--progress-step 0
  "Animation step for the progress bar.")

(defvar mindmapper-agent--progress-old nil
  "Previous value of `mode-line-process' in the progress buffer.")

(defun mindmapper-agent--progress-help ()
  "Return help text listing the current and queued expansions."
  (let ((pending
         (append
          mindmapper-agent--progress-pending
          (when (buffer-live-p mindmapper-agent--progress-shell)
            (with-current-buffer mindmapper-agent--progress-shell
              (delq nil
                    (mapcar (lambda (item) (nth 2 item))
                            mindmapper-agent--queue)))))))
    (if pending
        (format "Expanding: %s | Queued: %s"
                mindmapper-agent--progress-label
                (mapconcat #'identity pending ", "))
      (format "Expanding: %s" mindmapper-agent--progress-label))))

(defun mindmapper-agent--progress-string (label step)
  "Return a progress bar string for LABEL at STEP."
  (let* ((width mindmapper-agent--progress-width)
         (cycle (* 2 width))
         (position (mod step cycle))
         (filled (if (<= position width)
                     position
                   (- cycle position)))
         (empty (- width filled))
         (bar (concat "[" (make-string filled ?█)
                      (make-string empty ?░) "]")))
    (propertize
     (concat " " (propertize bar 'face 'mode-line-emphasis)
             " expanding " label "...")
     'help-echo (mindmapper-agent--progress-help)
     'mouse-face 'mode-line-highlight)))

(defun mindmapper-agent--progress-tick ()
  "Advance the mode-line progress bar."
  (when (and mindmapper-agent--progress-timer
             (buffer-live-p mindmapper-agent--progress-buffer))
    (setq mindmapper-agent--progress-step
          (1+ mindmapper-agent--progress-step))
    (with-current-buffer mindmapper-agent--progress-buffer
      (setq-local mode-line-process
                  (list (mindmapper-agent--progress-string
                         mindmapper-agent--progress-label
                         mindmapper-agent--progress-step)))
      (force-mode-line-update t))))

(defun mindmapper-agent--progress-refresh ()
  "Refresh the current progress string without advancing it."
  (when (and mindmapper-agent--progress-timer
             (buffer-live-p mindmapper-agent--progress-buffer))
    (with-current-buffer mindmapper-agent--progress-buffer
      (setq-local mode-line-process
                  (list (mindmapper-agent--progress-string
                         mindmapper-agent--progress-label
                         mindmapper-agent--progress-step)))
      (force-mode-line-update t))))

(defun mindmapper-agent--progress-start (label buffer &optional shell)
  "Start the progress bar for LABEL in BUFFER.
SHELL is the agent buffer whose queue is reflected in the hover help.
Return a token for `mindmapper-agent--progress-stop', or nil when
LABEL is empty or BUFFER is not a mind map buffer."
  (when (and label buffer
             (not (string-empty-p (string-trim label)))
             (buffer-live-p buffer)
             (with-current-buffer buffer
               (derived-mode-p 'mindmapper-map-mode 'mindmapper-mode)))
    (let ((pending mindmapper-agent--progress-pending))
      (mindmapper-agent--progress-stop nil)
      (setq mindmapper-agent--progress-pending pending))
    (setq mindmapper-agent--progress-token
          (1+ mindmapper-agent--progress-token)
          mindmapper-agent--progress-buffer buffer
          mindmapper-agent--progress-label (string-trim label)
          mindmapper-agent--progress-shell shell
          mindmapper-agent--progress-step 0
          mindmapper-agent--progress-old
          (buffer-local-value 'mode-line-process buffer))
    (with-current-buffer buffer
      (setq-local mode-line-process
                  (list (mindmapper-agent--progress-string
                         mindmapper-agent--progress-label 0)))
      (when (derived-mode-p 'mindmapper-map-mode)
        (setq-local mindmapper--processing-label
                    (string-trim label))
        (mindmapper--redraw (mindmapper--path-at-point)))
      (force-mode-line-update t))
    (setq mindmapper-agent--progress-timer
          (run-at-time 0.2 0.2 #'mindmapper-agent--progress-tick))
    mindmapper-agent--progress-token))

(defun mindmapper-agent--progress-stop (&optional token)
  "Stop the progress bar when TOKEN matches the active token."
  (when (or (null token) (eql token mindmapper-agent--progress-token))
    (when mindmapper-agent--progress-timer
      (cancel-timer mindmapper-agent--progress-timer)
      (setq mindmapper-agent--progress-timer nil))
    (when (buffer-live-p mindmapper-agent--progress-buffer)
      (with-current-buffer mindmapper-agent--progress-buffer
        (setq-local mode-line-process mindmapper-agent--progress-old)
        (when (derived-mode-p 'mindmapper-map-mode)
          (setq-local mindmapper--processing-label nil)
          (mindmapper--redraw (mindmapper--path-at-point)))
        (force-mode-line-update t)))
    (setq mindmapper-agent--progress-buffer nil
          mindmapper-agent--progress-label nil
          mindmapper-agent--progress-shell nil
          mindmapper-agent--progress-pending nil
          mindmapper-agent--progress-step 0
          mindmapper-agent--progress-old nil)))

(defun mindmapper-agent--start-next (buffer)
  "Start the next queued capture for BUFFER, if it is idle."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (unless (or mindmapper-agent--awaiting (shell-maker-busy))
        (let ((next (pop mindmapper-agent--queue)))
          (when next
            (apply #'mindmapper-agent--send-and-capture buffer next)))))))

(defun mindmapper-agent--enqueue (buffer prompt callback label origin)
  "Queue one capture for BUFFER and refresh the progress help."
  (with-current-buffer buffer
    (setq mindmapper-agent--queue
          (append mindmapper-agent--queue
                  (list (list prompt callback label origin))))
    (when (eq buffer mindmapper-agent--progress-shell)
      (mindmapper-agent--progress-refresh))
    (message "Queued %s"
             (if label (format "expansion of \"%s\"" label)
               "agent request"))))

(defun mindmapper-agent--send-and-capture
    (buffer prompt callback &optional label origin)
  "Send PROMPT to agent shell BUFFER and call CALLBACK with the answer.
When a capture is already active for BUFFER, queue this request and run
it after the current one finishes.  LABEL names the node for the
mode-line progress bar; ORIGIN is the buffer that displays the bar."
  (with-current-buffer buffer
    (if (or mindmapper-agent--awaiting (shell-maker-busy))
        (progn
          (mindmapper-agent--enqueue buffer prompt callback label origin)
          nil)
      (setq mindmapper-agent--awaiting t)
      (let ((progress-token (mindmapper-agent--progress-start
                             label origin buffer))
            (chunks nil)
            (chunk-sub nil)
            (done-sub nil)
            (error-sub nil)
            (cleanup nil))
        (setq cleanup
              (lambda ()
                (dolist (subscription (list chunk-sub done-sub error-sub))
                  (when subscription
                    (ignore-errors
                      (agent-shell-unsubscribe :subscription subscription))))
                (when (buffer-live-p buffer)
                  (with-current-buffer buffer
                    (setq mindmapper-agent--awaiting nil
                          mindmapper-agent--capture-cleanup nil)))
                (when progress-token
                  (mindmapper-agent--progress-stop progress-token))))
        (with-current-buffer buffer
          (setq mindmapper-agent--capture-cleanup cleanup))
        (setq chunk-sub
              (agent-shell-subscribe-to
               :shell-buffer buffer
               :event 'agent-message-chunk
               :on-event (lambda (event)
                           (when-let* ((text (map-elt (map-elt event :data)
                                                      :text-chunk)))
                             (push text chunks)))))
        (setq done-sub
              (agent-shell-subscribe-to
               :shell-buffer buffer
               :event 'turn-complete
               :on-event (lambda (_event)
                           (funcall cleanup)
                           (unwind-protect
                               (condition-case err
                                   (funcall callback
                                            (apply #'concat (nreverse chunks)))
                                 (error (message "mindmapper: %S" err)))
                             (mindmapper-agent--start-next buffer)))))
        (setq error-sub
              (agent-shell-subscribe-to
               :shell-buffer buffer
               :event 'error
               :on-event (lambda (event)
                           (funcall cleanup)
                           (message "mindmapper: agent error: %s"
                                    (map-elt (map-elt event :data) :message))
                           (mindmapper-agent--start-next buffer))))
        (condition-case err
            (agent-shell-insert :text prompt :submit t :no-focus t
                                :shell-buffer buffer)
          (error
           (funcall cleanup)
           (mindmapper-agent--start-next buffer)
           (signal (car err) (cdr err))))))))

(defun mindmapper-agent--active-buffer ()
  "Return the agent buffer with an active capture, or nil."
  (or (and (derived-mode-p 'agent-shell-mode)
           (bound-and-true-p mindmapper-agent--capture-cleanup)
           (current-buffer))
      (let* ((file (or (and (boundp 'mindmapper--file) mindmapper--file)
                       (buffer-file-name)))
             (buffer (and file (gethash file mindmapper-agent--buffers))))
        (and (buffer-live-p buffer)
             (with-current-buffer buffer
               (bound-and-true-p mindmapper-agent--capture-cleanup))
             buffer))
      (let (found)
        (maphash (lambda (_buffer buffer)
                   (when (and (not found)
                              (buffer-live-p buffer)
                              (with-current-buffer buffer
                                (bound-and-true-p mindmapper-agent--capture-cleanup)))
                     (setq found buffer)))
                 mindmapper-agent--buffers)
        found)
      (cl-find-if (lambda (buffer)
                    (and (buffer-live-p buffer)
                         (with-current-buffer buffer
                           (bound-and-true-p mindmapper-agent--capture-cleanup))))
                  (buffer-list))))

;;;###autoload
(defun mindmapper-agent-cancel ()
  "Cancel the current agent request.
Unsubscribes the capture so no partial answer is inserted, clears the
pending state, and interrupts the agent turn.
Bound to \[mindmapper-agent-cancel] in maps and source buffers."
  (interactive)
  (require 'agent-shell nil t)
  (let ((buffer (mindmapper-agent--active-buffer)))
    (unless buffer
      (user-error "No agent request is active"))
    (with-current-buffer buffer
      (setq mindmapper-agent--queue nil))
    (setq mindmapper-agent--progress-pending nil)
    (let ((cleanup (buffer-local-value 'mindmapper-agent--capture-cleanup buffer)))
      (when cleanup
        (funcall cleanup)))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (when (fboundp 'agent-shell-interrupt)
          (condition-case err
              (agent-shell-interrupt t)
            (error (message "mindmapper: could not interrupt: %S" err))))))
    (message "Cancelled the agent request")))

(defun mindmapper-agent--detail-child-prompt (context node)
  "Build the detail prompt for CONTEXT and NODE."
  (mindmapper-agent--expert-prefix
   (mapconcat #'identity (plist-get context :path) " › ")
   node))

;;;###autoload
(defun mindmapper-agent-detail-child ()
  "Explain the node at point and store the answer as its detail.
The explanation is not inserted as a child node.  The prompt is the
canonical `mindmapper-agent-expert-prompt' for the node context."
  (interactive)
  (mindmapper-agent--ensure)
  (let* ((context (mindmapper-agent--context))
         (view (current-buffer))
         (file (plist-get context :file))
         (labels (plist-get context :path))
         (node (plist-get context :label))
         (prompt (mindmapper-agent--detail-child-prompt context node))
         (buffer (mindmapper-agent--buffer
                  file (mindmapper-agent--config))))
    (mindmapper-agent--ensure-source-saved context)
    (mindmapper-agent--send-and-capture
     buffer prompt
     (lambda (answer)
       (let ((answer (string-trim answer)))
         (if (string-empty-p answer)
             (message "mindmapper: the agent returned no detail")
           (condition-case err
               (mindmapper--set-detail file labels answer)
             (error
              (message "mindmapper: could not save detail: %S" err)))
           (when (buffer-live-p view)
             (with-current-buffer view
               (unless mindmapper--details
                 (setq-local mindmapper--details
                             (make-hash-table :test 'equal)))
               (puthash labels answer mindmapper--details)
               (mindmapper--redraw (mindmapper--path-at-point))
               (message "Detail saved for \"%s\"; press o to view" node))))))
     node view)
    (message "Asked %s for detail about \"%s\"..."
             mindmapper-agent node)))

(defun mindmapper-agent--super-explain-prompt (context node &optional _levels)
  "Build the recursive prompt for CONTEXT and NODE.
_LEVELS is accepted for compatibility; depth is enforced after parsing."
  (mindmapper-agent--fill-template
   mindmapper-agent-super-explain-prompt context node))

(defun mindmapper-agent--follow-up-prompt (context node extra)
  "Build a follow-up prompt for CONTEXT and NODE.
The canonical prompt replaces the former template; EXTRA, when non-nil,
is appended as additional instructions."
  (concat
   (mindmapper-agent--expert-prefix
    (mapconcat #'identity (plist-get context :path) " › ")
    node)
   (if (and extra (not (string-empty-p extra)))
       (concat "\n\nAdditional instructions:\n" extra)
     "")))

(defun mindmapper-agent--truncate-tree (nodes levels)
  "Return NODES truncated to LEVELS below the parent.
LEVELS 1 keeps NODES but drops their structural children.  Leading
`Detail:' or `Explanation:' leaves are preserved at every level."
  (if (<= levels 0)
      nil
    (mapcar (lambda (node)
              (let ((children (cdr node)))
                (if (and (car children)
                         (null (cdar children))
                         (mindmapper--explanation-label-p
                          (caar children)))
                    (cons (car node)
                          (cons (car children)
                                (mindmapper-agent--truncate-tree
                                 (cdr children) (1- levels))))
                  (cons (car node)
                        (mindmapper-agent--truncate-tree
                         children (1- levels))))))
            nodes)))

(defun mindmapper-agent--example-prompt (context node)
  "Build a prompt asking for example children of NODE in CONTEXT."
  (concat
   (mindmapper-agent--expert-prefix
    (mapconcat #'identity (plist-get context :path) " › ")
    node)
   (format "\n\nGive one concrete example of %s. Return an indented outline whose first line is exactly %s. Under that line, add one to three example child nodes. Each example node is a short label, optionally written as `Label: 10–15 word summary`. If an example needs a longer explanation, add a first child `Detail: 30–80 word explanation`; it will be stored as the example node's D detail. Do not add a Detail line to every example. No bullets, headings, commentary, or code fences."
           node node)))

(defun mindmapper-agent--simple-what-is-prompt (context node)
  "Return a very short prompt asking what NODE is in CONTEXT."
  (let ((path (mapconcat #'identity (plist-get context :path) " › ")))
    (format "What is %s? Answer in 10–20 words."
            (if (string-empty-p path) node path))))

(defun mindmapper-agent--short-explanation (text)
  "Return TEXT trimmed to one line of at most 20 words."
  (let* ((text (replace-regexp-in-string
                "[ \t\n]+" " " (string-trim text)))
         (text (replace-regexp-in-string
                "\\`[\"'`]+\\|[\"'`]+\\'" "" text))
         (words (split-string text " " t))
         (short (mapconcat #'identity (seq-take words 20) " ")))
    (if (string-empty-p short)
        ""
      (if (string-match-p "[.!?]\\'" short)
          short
        (concat short ".")))))

(defun mindmapper-agent--read-super-explain-items (&optional depth-label)
  "Read node labels until an empty input; return them deduplicated.
DEPTH-LABEL is shown in the minibuffer prompt."
  (let ((items nil)
        (depth-label (or depth-label "unbounded")))
    (catch 'done
      (while t
        (let ((item (string-trim
                     (read-string
                      (format "Node to super-explain (depth: %s, RET to finish): "
                              depth-label)))))
          (if (string-empty-p item)
              (throw 'done nil)
            (push item items)))))
    (delete-dups (nreverse items))))

(defun mindmapper-agent--label-base (label)
  "Return LABEL without any trailing `: summary` part."
  (let ((pos (string-match ":[[:space:]]" label)))
    (if pos
        (substring label 0 pos)
      label)))

(defun mindmapper-agent--set-source-label (file labels label)
  "Replace the source node at LABELS with LABEL in FILE.
Return the node's new label path."
  (let ((source (or (and (buffer-live-p mindmapper--source)
                         (equal (buffer-file-name mindmapper--source) file)
                         mindmapper--source)
                    (find-file-noselect file))))
    (with-current-buffer source
      (when (buffer-modified-p)
        (user-error "Source buffer has unsaved changes; save it first"))
      (when (buffer-file-name source)
        (revert-buffer t t t))
      (mindmapper-agent--goto-node labels)
      (delete-region (+ (line-beginning-position) (current-indentation))
                     (line-end-position))
      (insert label)
      (when (buffer-file-name source)
        (save-buffer))
      (mindmapper--refresh-views))
    (let ((new (append (butlast labels) (list label))))
      (mindmapper--remap-details labels new)
      (mindmapper--remap-code-blocks labels new)
      (mindmapper--remap-tags labels new)
      (mindmapper--remap-bookmarks labels new)
      new)))

(defun mindmapper-agent--ensure-source-saved (context)
  "Prompt to save CONTEXT's source buffer when it has unsaved changes.
Abort the operation when the user declines or when saving fails."
  (let* ((file (plist-get context :file))
         (buffer (and file (get-file-buffer file))))
    (when (and buffer (buffer-modified-p buffer))
      (unless (y-or-n-p
               (format "Source buffer %s has unsaved changes. Save before continuing? "
                       (buffer-name buffer)))
        (user-error "Operation cancelled; source buffer has unsaved changes"))
      (let (saved)
        (condition-case err
            (with-current-buffer buffer
              (save-buffer)
              (setq saved (not (buffer-modified-p buffer))))
          (error
           (user-error "Operation cancelled; could not save source buffer: %s"
                       (error-message-string err))))
        (unless saved
          (user-error "Operation cancelled; source buffer is still modified"))))))

(defun mindmapper-agent--super-explain-send
    (context node insert-parent focus-labels strip-root view callback
             &optional prompt-override max-levels)
  "Send one recursive expansion request.
CONTEXT is the parent context; NODE is the target label.  Insert the
result under INSERT-PARENT, then focus FOCUS-LABELS.  STRIP-ROOT means
drop an echoed NODE root.  A root label of the form `NODE: summary`
updates the existing node label.  `Detail:` and `Explanation:` children
are stored as D details and removed from the visible tree.
PROMPT-OVERRIDE, when non-nil, replaces the default super-explain prompt.
Call CALLBACK after a successful insert."
  (let* ((prompt (or prompt-override
                     (mindmapper-agent--super-explain-prompt context node)))
         (file (plist-get context :file))
         (buffer (mindmapper-agent--buffer
                  file (mindmapper-agent--config))))
    (mindmapper-agent--send-and-capture
     buffer prompt
     (lambda (answer)
       (condition-case err
           (let* ((nodes (mindmapper--mindmap-to-tree answer))
                  (root (car nodes))
                  (root-label (and root (car root)))
                  (root-base (and root-label
                                  (mindmapper-agent--label-base root-label)))
                  (root-match (and root-base
                                   strip-root
                                   (= 1 (length nodes))
                                   (mindmapper-agent--same-label-p
                                    root-base node)))
                  (children (let ((raw (if root-match (cdr root) nodes)))
                              (if strip-root
                                  (mindmapper-agent--strip-echoed-root
                                   raw node)
                                raw)))
                  (children
                   (if max-levels
                       (if (and (car children)
                                (null (cdar children))
                                (mindmapper--explanation-label-p
                                 (caar children)))
                           (cons (car children)
                                 (mindmapper-agent--truncate-tree
                                  (cdr children) max-levels))
                         (mindmapper-agent--truncate-tree
                          children max-levels))
                     children))
                  (parent-labels insert-parent))
             (unless root
               (user-error "The agent returned no parseable mind map"))
             (unless children
               (user-error "Could not parse a recursive concept tree"))
             (when (and root-match
                        (stringp node)
                        (not (string= root-label node)))
               (setq parent-labels
                     (mindmapper-agent--set-source-label
                      file insert-parent root-label)
                     focus-labels parent-labels))
             (let ((count (mindmapper--insert-node-tree
                           parent-labels children file nil nil)))
               (when (buffer-live-p view)
                 (with-current-buffer view
                   (condition-case nil
                       (progn
                         (mindmapper-refresh)
                         (mindmapper--redraw
                          (mindmapper--path-for-labels focus-labels)))
                     (error (mindmapper--redraw parent-labels)))))
               (message "Added %d recursive concept node(s) under \"%s\""
                        count node)
               (when callback
                 (funcall callback))))
         (error (message "mindmapper: %S" err))))
     node view)
    (message "Asked %s to recursively expand \"%s\"..."
             mindmapper-agent node)))

(defun mindmapper-agent--root-context (context)
  "Return CONTEXT restricted to the map's root node."
  (let ((root (car (plist-get context :path))))
    (plist-put
     (plist-put (copy-sequence context) :path (list root))
     :label root)))

(defun mindmapper-agent--super-explain-queue (items context view)
  "Super-explain ITEMS one at a time under the parent in CONTEXT."
  (if (null items)
      (progn
        (setq mindmapper-agent--progress-pending nil)
        (message "Super-explain complete"))
    (setq mindmapper-agent--progress-pending (cdr items))
    (let* ((item (car items))
           (parent (plist-get context :path))
           (existing (and (buffer-live-p view)
                          (with-current-buffer view
                            (condition-case nil
                                (progn (mindmapper--path-for-labels
                                        (append parent (list item)))
                                       t)
                              (error nil)))))
           (focus-labels (append parent (list item)))
           (insert-parent (if existing focus-labels parent)))
      (mindmapper-agent--super-explain-send
       context item insert-parent focus-labels existing view
       (lambda ()
         (mindmapper-agent--super-explain-queue
          (cdr items) context view))))))

(defun mindmapper-agent--read-node-list-file (file)
  "Read node labels from FILE, one per line.
Skip empty lines and lines whose first non-space character is #.
Return deduplicated labels in file order."
  (with-temp-buffer
    (insert-file-contents file)
    (let (items)
      (dolist (line (split-string (buffer-string) "\n"))
        (let ((line (string-trim line)))
          (unless (or (string-empty-p line)
                      (string-prefix-p "#" line))
            (push line items))))
      (delete-dups (nreverse items)))))

;;;###autoload
(defun mindmapper-agent-super-explain-from-file (file)
  "Super-explain every node label listed in FILE.
FILE is plain text with one label per line.  Blank lines and lines
starting with # are ignored, and duplicate labels are processed once.
Each label is expanded into its own tree under the map's topmost node.
Value and directive leaves get an inline `NODE: explanation` label.
Uses `mindmapper-agent-super-explain-prompt'."
  (interactive (list (read-file-name "Node list file: ")))
  (mindmapper-agent--ensure)
  (let* ((items (mindmapper-agent--read-node-list-file
                 (expand-file-name file)))
         (context (mindmapper-agent--root-context
                   (mindmapper-agent--context)))
         (view (current-buffer)))
    (mindmapper-agent--ensure-source-saved context)
    (unless items
      (user-error "No nodes found in %s" file))
    (message "Super-explaining %d node(s) from %s under the root..."
             (length items) (file-name-nondirectory file))
    (mindmapper-agent--super-explain-queue items context view)))

;;;###autoload
(defun mindmapper-agent-super-explain (&optional arg)
  "Recursively expand the node at point into a complete concept tree.
With a numeric prefix N, limit the answer to at most N levels below the
node.  With \[universal-argument], prompt repeatedly for node labels
until an empty line is entered, then super-explain each one separately
under the current node.  With \[universal-argument] \[universal-argument],
do the same under the root.  Every concept node's explanation line
becomes its stored detail; value and directive leaves keep an inline
`NODE: explanation` label.  Uses
`mindmapper-agent-super-explain-prompt'."
  (interactive "P")
  (mindmapper-agent--ensure)
  (let* ((context (mindmapper-agent--context))
         (view (current-buffer))
         (labels (plist-get context :path))
         (node (plist-get context :label)))
    (mindmapper-agent--ensure-source-saved context)
    (cond
     ((equal arg '(16))
      (let ((items (mindmapper-agent--read-super-explain-items)))
        (unless items
          (user-error "No nodes to super-explain"))
        (message "Super-explaining %d node(s) under the root..."
                 (length items))
        (mindmapper-agent--super-explain-queue
         items (mindmapper-agent--root-context context) view)))
     ((integerp arg)
      (when (< arg 1)
        (user-error "Depth must be at least 1"))
      (setq mindmapper-agent--progress-pending nil)
      (mindmapper-agent--super-explain-send
       context node labels labels t view nil nil arg))
     (arg
      (let ((items (mindmapper-agent--read-super-explain-items)))
        (unless items
          (user-error "No nodes to super-explain"))
        (message "Super-explaining %d node(s)..." (length items))
        (mindmapper-agent--super-explain-queue items context view)))
     (t
      (setq mindmapper-agent--progress-pending nil)
      (mindmapper-agent--super-explain-send
       context node labels labels t view nil)))))

(defun mindmapper-agent--context-for-child (context child)
  "Return the CONTEXT plist for child CHILD of the node in CONTEXT."
  (let ((labels (append (plist-get context :path) (list child))))
    (cond
     ((derived-mode-p 'mindmapper-map-mode)
      (let* ((path (mindmapper--path-for-labels labels))
             (node (mindmapper--node-at path))
             (parent (mindmapper--node-at (butlast path))))
        (list :file (plist-get context :file)
              :label (mindmapper-node-label node)
              :path labels
              :indent (* mindmapper-indent (1- (length path)))
              :children (mapcar #'mindmapper-node-label
                                (mindmapper-node-children node))
              :siblings (delq nil
                              (mapcar
                               (lambda (other)
                                 (unless (eq other node)
                                   (mindmapper-node-label other)))
                               (mindmapper-node-children parent)))
              :count mindmapper-agent-count)))
     ((derived-mode-p 'mindmapper-mode)
      (save-excursion
        (mindmapper-agent--goto-node labels)
        (mindmapper-agent--source-context)))
     (t (user-error "Not in a mind map buffer")))))

;;;###autoload
(defun mindmapper-agent-add-example ()
  "Ask for a concrete example of the node at point and add it as a child.
The command is intentionally unbound; see TODO.md for a future key."
  (interactive)
  (mindmapper-agent--ensure)
  (let* ((context (mindmapper-agent--context))
         (view (current-buffer))
         (labels (plist-get context :path))
         (node (plist-get context :label)))
    (mindmapper-agent--ensure-source-saved context)
    (let ((prompt (mindmapper-agent--example-prompt context node)))
      (mindmapper-agent--super-explain-send
       context node labels labels t view nil prompt 1)
      (message "Asked %s for an example of \"%s\"..."
               mindmapper-agent node))))

;;;###autoload
(defun mindmapper-agent-add-child-nodes ()
  "Explain the node at point by expanding it into child nodes.
The request uses `mindmapper-agent-child-prompt' and is limited to
`mindmapper-agent-child-levels' levels below the node.  This is the
command behind `C-u ?' in a mind map buffer."
  (interactive)
  (mindmapper-agent--ensure)
  (let* ((context (mindmapper-agent--context))
         (view (current-buffer))
         (labels (plist-get context :path))
         (node (plist-get context :label)))
    (mindmapper-agent--ensure-source-saved context)
    (let ((prompt (mindmapper-agent--child-prompt context node)))
      (mindmapper-agent--super-explain-send
       context node labels labels t view nil prompt
       mindmapper-agent-child-levels)
      (message "Asked %s to expand \"%s\"..." mindmapper-agent node))))

;;;###autoload
(defun mindmapper-agent-append-explanation (&optional arg)
  "Ask what the node at point is and append a short explanation.
The explanation is 10–20 words and is written into the node label as
`NODE: explanation'.

With prefix ARG, explain the node by expanding it into child nodes
instead: ask the agent `mindmapper-agent-child-prompt' and insert the
answer below the node, limited to `mindmapper-agent-child-levels'
levels."
  (interactive "P")
  (if arg
      (mindmapper-agent-add-child-nodes)
    (mindmapper-agent--ensure)
    (let* ((context (mindmapper-agent--context))
           (view (current-buffer))
           (file (plist-get context :file))
           (labels (plist-get context :path))
           (node (plist-get context :label)))
      (mindmapper-agent--ensure-source-saved context)
      (let ((prompt (mindmapper-agent--simple-what-is-prompt context node))
            (buffer (mindmapper-agent--buffer
                     file (mindmapper-agent--config))))
        (mindmapper-agent--send-and-capture
         buffer prompt
         (lambda (answer)
           (let ((text (mindmapper-agent--short-explanation answer)))
             (if (string-empty-p text)
                 (message "mindmapper: the agent returned no explanation")
               (condition-case err
                   (let* ((label (concat (mindmapper-agent--label-base node)
                                         ": " text))
                          (new-labels
                           (mindmapper-agent--set-source-label
                            file labels label)))
                     (when (buffer-live-p view)
                       (with-current-buffer view
                         (mindmapper-refresh)
                         (mindmapper--redraw
                          (mindmapper--path-for-labels new-labels))))
                     (message "Added explanation to \"%s\"" node))
                 (error
                  (message "mindmapper: could not add explanation: %S" err))))))
         node view)
        (message "Asked %s what \"%s\" is..." mindmapper-agent node)))))

;;;###autoload
(defun mindmapper-agent-follow-up-node (arg)
  "Deepen the node at point by up to two more levels.
Prompt for a child node to deepen; an empty answer deepens the node at
point.  With prefix ARG, read additional instructions and include them
in the prompt."
  (interactive "P")
  (mindmapper-agent--ensure)
  (let* ((context (mindmapper-agent--context))
         (view (current-buffer)))
    (mindmapper-agent--ensure-source-saved context)
    (let* ((input (string-trim
                 (read-string "Child node (RET to expand here): ")))
         (child (and (not (string-empty-p input))
                     (seq-find (lambda (candidate)
                                 (mindmapper-agent--same-label-p
                                  candidate input))
                               (plist-get context :children))))
         (target-context
          (cond
           ((string-empty-p input) context)
           (child (mindmapper-agent--context-for-child context child))
           (t (user-error "No child named %S under this node" input))))
         (node (plist-get target-context :label))
         (labels (plist-get target-context :path))
         (extra (when arg
                  (string-trim (read-string "Follow-up instructions: "))))
         (prompt (mindmapper-agent--follow-up-prompt
                  target-context node extra)))
    (mindmapper-agent--super-explain-send
     target-context node labels labels t view nil prompt)
    (message "Asked %s to deepen \"%s\"..." mindmapper-agent node))))

(defun mindmapper-agent--question-prompt (context question style)
  "Build the question prompt for CONTEXT and QUESTION in STYLE.
STYLE is one of `brief', `detailed' or `nodes'."
  (let ((base (funcall mindmapper-agent-question-prompt-function
                       context question))
        (instruction (alist-get style mindmapper-agent-answer-instructions)))
    (if instruction
        (concat base "\n\n" instruction)
      base)))

;;; Turning an answer into nodes

(defun mindmapper-agent--parse-node-list (text)
  "Parse TEXT into a list of (LABEL . CHILDREN) nodes.
Markdown bullets, numbering, code fences and block quotes are
tolerated; nesting is taken from indentation."
  (let ((stack nil)
        (roots nil)
        (entries nil))
    (dolist (line (split-string text "\n"))
      (let ((trimmed (string-trim-right line)))
        (unless (or (string-empty-p trimmed)
                    (string-match-p "\\`\\s-*```" trimmed))
          (let* ((line (replace-regexp-in-string "\\`\\s-*>+\\s-*" "" trimmed))
                 (indent (- (length line) (length (string-trim-left line))))
                 (body (string-trim-left line)))
            (setq body (replace-regexp-in-string
                        "\\`\\(?:[-*+•]\\|[0-9]+[.)]\\)\\s-+" "" body))
            (unless (string-empty-p body)
              (push (cons indent body) entries))))))
    (dolist (entry (nreverse entries))
      (let ((node (cons (cdr entry) nil)))
        (while (and stack (>= (caar stack) (car entry)))
          (pop stack))
        (if stack
            (setcdr (cdar stack)
                    (append (cdr (cdar stack)) (list node)))
          (setq roots (append roots (list node))))
        (push (cons (car entry) node) stack)))
    roots))

(defun mindmapper-agent--count-tree (nodes)
  "Return the number of nodes in NODES."
  (cl-loop for (_label . children) in nodes
           sum (1+ (mindmapper-agent--count-tree children))))

(defun mindmapper-agent--subtree-end (indent)
  "Return the position where the subtree at INDENT ends."
  (save-excursion
    (forward-line 1)
    (while (and (not (eobp))
                (or (looking-at-p "[ \t]*$")
                    (> (current-indentation) indent)))
      (forward-line 1))
    (point)))

(defun mindmapper-agent--goto-node (labels)
  "Move point to the node whose labels from the root are LABELS."
  (goto-char (point-min))
  (let ((indent 0)
        (limit (point-max)))
    (dolist (label labels)
      (let ((regexp (concat "^" (make-string indent ?\s)
                            (regexp-quote label) "[ \t]*$")))
        (unless (re-search-forward regexp limit t)
          (user-error "Cannot find node %S in the file" label))
        (setq limit (mindmapper-agent--subtree-end (current-indentation))
              indent (+ indent mindmapper-indent))))))

(defun mindmapper-agent--same-label-p (a b)
  "Return non-nil when labels A and B match, ignoring case and spaces."
  (string= (downcase (string-trim (or a "")))
           (downcase (string-trim (or b "")))))

(defun mindmapper-agent--strip-echoed-root (nodes label)
  "Splice away top-level NODES that merely echo LABEL.
An answer that starts by repeating the node being expanded would
otherwise nest that node under itself (B above B)."
  (let ((changed t))
    (while changed
      (setq changed nil)
      (let ((result nil))
        (dolist (node nodes)
          (if (mindmapper-agent--same-label-p
               (mindmapper-agent--label-base (car node))
               (mindmapper-agent--label-base label))
              (progn
                (setq changed t)
                (setq result (append result (cdr node))))
            (setq result (append result (list node)))))
        (setq nodes result)))
    nodes))

(defun mindmapper-agent--collapse-self-repeats (nodes)
  "Splice any node in NODES whose label equals its parent's label."
  (mapcar
   (lambda (node)
     (let ((children (mindmapper-agent--collapse-self-repeats (cdr node)))
           (changed t))
       (while changed
         (setq changed nil)
         (let ((out nil))
           (dolist (child children)
             (if (mindmapper-agent--same-label-p (car child) (car node))
                 (progn
                   (setq changed t)
                   (setq out (append out (cdr child))))
               (setq out (append out (list child)))))
           (setq children out)))
       (cons (car node) children)))
   nodes))

(defun mindmapper-agent--child-exists-p (path label indent)
  "Return non-nil when the node at PATH already has a child named LABEL.
INDENT is the indentation of the node at PATH."
  (mindmapper-agent--goto-node path)
  (seq-some (lambda (child)
              (mindmapper-agent--same-label-p child label))
            (mindmapper-agent--source-children indent)))

(defun mindmapper-agent--merge-answer-node (path node indent)
  "Merge NODE under the node at PATH, whose indentation is INDENT.
A child that already exists is merged into instead of duplicated, and a
node that repeats its parent's label has its children spliced in.
Return the number of new nodes added."
  (let ((label (car node))
        (children (cdr node)))
    (cond
     ;; The answer re-opens the parent itself: splice its children.
     ((mindmapper-agent--same-label-p label (car (last path)))
      (mindmapper-agent--merge-answer-nodes path indent children))
     ;; An existing child: descend and merge only its new descendants.
     ((mindmapper-agent--child-exists-p path label indent)
      (mindmapper-agent--merge-answer-nodes
       (append path (list label)) children
       (+ indent mindmapper-indent)))
     (t
      (mindmapper-agent--goto-node path)
      (goto-char (mindmapper-agent--subtree-end indent))
      (unless (bolp)
        (insert "\n"))
      (mindmapper-agent--insert-tree (list node)
                                     (+ indent mindmapper-indent))
      (1+ (mindmapper-agent--count-tree children))))))

(defun mindmapper-agent--merge-answer-nodes (path nodes indent)
  "Merge NODES as children of PATH, at INDENT.  Return the number added."
  (let ((added 0))
    (dolist (node nodes)
      (setq added (+ added
                      (mindmapper-agent--merge-answer-node
                       path node indent))))
    added))

(defun mindmapper-agent--insert-tree (nodes indent)
  "Insert NODES at INDENT, recursively."
  (dolist (node nodes)
    (insert (make-string indent ?\s) (car node) "\n")
    (mindmapper-agent--insert-tree (cdr node) (+ indent mindmapper-indent))))

(defun mindmapper-agent--insert-answer-nodes (context answer)
  "Parse ANSWER into nodes and merge them under the node in CONTEXT.
A leading copy of the node's own label is dropped, and children that
already exist are merged into rather than added twice.  Explanation
leaves become stored details instead of visible nodes.  Return the
number of new nodes."
  (let* ((label (plist-get context :label))
         (path (plist-get context :path))
         (raw (mindmapper-agent--collapse-self-repeats
               (mindmapper-agent--strip-echoed-root
                (mindmapper-agent--parse-node-list answer)
                label)))
         (leading (mindmapper--split-first-explanation raw))
         (parent-detail (car leading))
         (raw (cdr leading))
         (extracted (mindmapper--extract-explanation-details raw))
         (nodes (car extracted))
         (details (cdr extracted))
         (file (plist-get context :file)))
    (unless (or nodes parent-detail)
      (user-error "Could not parse any nodes from the answer"))
    (unless file
      (user-error "The mind map is not visiting a file"))
    (let ((buffer (or (and (buffer-live-p mindmapper--source)
                           (equal (buffer-file-name mindmapper--source)
                                  file)
                           mindmapper--source)
                      (find-file-noselect file))))
      (with-current-buffer buffer
        (let ((added (save-excursion
                       (mindmapper-agent--merge-answer-nodes
                        path nodes
                        (plist-get context :indent)))))
          (when (buffer-file-name buffer)
            (save-buffer))
          (mindmapper--store-details
           file
           (append (when parent-detail
                     (list (cons path parent-detail)))
                   (mapcar (lambda (entry)
                             (cons (append path (car entry))
                                   (cdr entry)))
                           details)))
          (mindmapper--refresh-views)
          added)))))

(defun mindmapper-agent--dedupe-tree (nodes)
  "Merge siblings in NODES that share a label, recursively."
  (let ((result nil))
    (dolist (node nodes)
      (let* ((label (car node))
             (children (mindmapper-agent--dedupe-tree (cdr node)))
             (existing (seq-find
                        (lambda (other)
                          (mindmapper-agent--same-label-p (car other) label))
                        result)))
        (if existing
            (setcdr existing
                    (mindmapper-agent--dedupe-tree
                     (append (cdr existing) children)))
          (setq result (append result (list (cons label children)))))))
    result))

(defun mindmapper-agent--rewrite-subtree (path)
  "Rewrite the subtree at PATH without echoed or duplicate children."
  (mindmapper-agent--goto-node path)
  (let* ((beg (line-beginning-position))
         (indent (current-indentation))
         (end (mindmapper-agent--subtree-end indent))
         (text (buffer-substring-no-properties beg end))
         (nodes (mindmapper-agent--parse-node-list text))
         (tree (mindmapper-agent--dedupe-tree
                (mindmapper-agent--collapse-self-repeats nodes))))
    (when tree
      (delete-region beg end)
      (goto-char beg)
      (mindmapper-agent--insert-tree tree indent))))

(defun mindmapper-agent--repair-echoed-node (context)
  "Splice away a child of CONTEXT's node that repeats the node's label.
A direct-edit agent sometimes writes the node line again with its whole
subtree, producing B above B.  Only rewrite when that shape is present."
  (let* ((file (plist-get context :file))
         (path (plist-get context :path))
         (label (car (last path))))
    (when (and file (file-exists-p file))
      (let ((buffer (or (and (buffer-live-p mindmapper--source)
                             (equal (buffer-file-name mindmapper--source)
                                    file)
                             mindmapper--source)
                        (find-file-noselect file))))
        (with-current-buffer buffer
          (when (and (buffer-file-name buffer)
                     (not (buffer-modified-p)))
            (revert-buffer t t t))
          (condition-case err
              (when (mindmapper-agent--child-exists-p
                     path label (plist-get context :indent))
                (save-excursion
                  (mindmapper-agent--rewrite-subtree path))
                (when (buffer-file-name buffer)
                  (save-buffer))
                (mindmapper--refresh-views)
                (message "mindmapper: merged repeated \"%s\" nodes" label))
            (error
             (message "mindmapper: could not repair expansion: %S" err))))))))

(defun mindmapper-agent--extract-subtree-explanations (context)
  "Store `Explanation:` leaves in CONTEXT's subtree as node details.
Remove those leaves from the source file so they do not show as nodes.
Return non-nil when the file changed."
  (let* ((file (plist-get context :file))
         (path (plist-get context :path))
         (prefix (butlast path)))
    (when (and file (file-exists-p file))
      (let ((buffer (or (and (buffer-live-p mindmapper--source)
                             (equal (buffer-file-name mindmapper--source)
                                    file)
                             mindmapper--source)
                        (find-file-noselect file))))
        (with-current-buffer buffer
          (when (and (buffer-file-name buffer)
                     (not (buffer-modified-p)))
            (revert-buffer t t t))
          (condition-case err
              (let ((changed nil))
                (when (and (buffer-file-name buffer)
                           (not (buffer-modified-p)))
                  (save-excursion
                    (mindmapper-agent--goto-node path)
                    (let* ((beg (line-beginning-position))
                           (indent (current-indentation))
                           (end (mindmapper-agent--subtree-end indent))
                           (nodes (mindmapper-agent--parse-node-list
                                   (buffer-substring-no-properties beg end)))
                           (extracted
                            (mindmapper--extract-explanation-details nodes))
                           (clean (car extracted))
                           (details (cdr extracted)))
                      (when details
                        (delete-region beg end)
                        (goto-char beg)
                        (mindmapper-agent--insert-tree clean indent)
                        (setq changed t)
                        (when (buffer-file-name buffer)
                          (save-buffer))
                        (mindmapper--store-details
                         file
                         (mapcar (lambda (entry)
                                   (cons (append prefix (car entry))
                                         (cdr entry)))
                                 details))
                        (mindmapper--refresh-views)))))
                changed)
            (error
             (message "mindmapper: could not store explanations: %S" err))))))))

(defun mindmapper-agent--focus-expanded (context)
  "Show only CONTEXT's node and its immediate children in open views.
Every other branch is folded, so a completed expansion does not unfold
the whole map."
  (let ((file (plist-get context :file))
        (labels (plist-get context :path)))
    (when file
      (let ((source (get-file-buffer file)))
        (when (and source (not (buffer-modified-p source)))
          (with-current-buffer source
            (revert-buffer t t t))))
      (dolist (buffer (buffer-list))
        (with-current-buffer buffer
          (when (and (derived-mode-p 'mindmapper-map-mode)
                     (equal mindmapper--file file))
            (condition-case err
                (progn
                  (mindmapper-refresh)
                  (mindmapper-focus-node
                   (mindmapper--path-for-labels labels)))
              (error
               (message "mindmapper: could not focus the map: %S" err)))))))))

(defun mindmapper-agent--new-map-prompt (prompt root)
  "Build a prompt for creating a new mind map from PROMPT under ROOT."
  (format "Write me a very detailed mindmap of %s. It should cover everything.

Use \"%s\" as the root node."
          prompt root))

;;;###autoload
(defun mindmapper-create-map (prompt root file)
  "Create a new mind map FILE from freeform PROMPT.
ROOT is the root node label.  The agent is asked to turn PROMPT into an
indented outline, which is written to FILE and shown in a new view."
  (interactive
   (list (read-string "Create mind map: ")
         (let ((root (string-trim
                      (read-string "Root node (blank = Mindmap): "))))
           (if (string-empty-p root) "Mindmap" root))
         (read-file-name "New mind map file: " nil nil nil "new.mindmap")))
  (setq prompt (string-trim prompt)
        root (string-trim root)
        file (expand-file-name file))
  (when (string-empty-p prompt)
    (user-error "A prompt is required"))
  (when (string-empty-p root)
    (setq root "Mindmap"))
  (when (and (file-exists-p file)
             (not (y-or-n-p (format "Overwrite %s? " file))))
    (user-error "Cancelled"))
  (mindmapper-agent--ensure)
  (let* ((prompt (mindmapper-agent--new-map-prompt prompt root))
         (buffer (mindmapper-agent--buffer
                  file (mindmapper-agent--config))))
    (mindmapper-agent--send-and-capture
     buffer prompt
     (lambda (answer)
       (condition-case err
           (let ((nodes (mindmapper--mindmap-to-tree answer)))
             (unless nodes
               (user-error "Could not parse a mind map"))
             (let* ((root-node
                     (cond
                      ((and (= 1 (length nodes))
                            (mindmapper-agent--same-label-p
                             (car (car nodes)) root))
                       (cons root (cdr (car nodes))))
                      (t (cons root nodes))))
                    (extracted
                     (mindmapper--extract-explanation-details
                      (list root-node)))
                    (clean-root (car (car extracted)))
                    (details (cdr extracted))
                    (text (mindmapper--tree-to-string clean-root))
                    (dir (file-name-directory file)))
               (when (and dir (not (file-exists-p dir)))
                 (make-directory dir t))
               (write-region text nil file nil 'silent)
               (mindmapper--store-details file details)
               (let ((source (find-file-noselect file)))
                 (with-current-buffer source
                   (mindmapper-mode))
                 (pop-to-buffer (mindmapper--make-view-buffer source)))
               (message "Created %s" file)))
         (error (message "mindmapper: %S" err)))) root (current-buffer))
    (message "Asked %s to create %s..." mindmapper-agent file)))

(defun mindmapper-agent-explain-node (arg)
  "Explain the node at point in detail and store the answer as its detail.
With a prefix argument ARG, prompt for a custom question.  Parent nodes
are included in the prompt as extra context.  The stored detail is shown
with `mindmapper-show-detail' (\[mindmapper-show-detail])."
  (interactive "P")
  (mindmapper-agent--ensure)
  (let* ((context (mindmapper-agent--context))
         (labels (plist-get context :path))
         (file (plist-get context :file))
         (question (if arg
                       (string-trim (read-string "Question: "))
                     mindmapper-agent-detail-question))
         (question (if (string-empty-p question)
                       mindmapper-agent-detail-question
                     question))
         (prompt (mindmapper-agent--question-prompt
                  context question 'detailed))
         (view (current-buffer))
         (buffer (mindmapper-agent--buffer
                  file (mindmapper-agent--config))))
    (mindmapper-agent--send-and-capture
     buffer prompt
     (lambda (answer)
       (let ((answer (string-trim answer)))
         (if (string-empty-p answer)
             (message "mindmapper: the agent returned no detail")
           (condition-case err
               (mindmapper--set-detail file labels answer)
             (error
              (message "mindmapper: could not save detail: %S" err)))
           (when (buffer-live-p view)
             (with-current-buffer view
               (unless mindmapper--details
                 (setq-local mindmapper--details
                             (make-hash-table :test 'equal)))
               (puthash labels answer mindmapper--details)
               (mindmapper--redraw (mindmapper--path-at-point))
               (message "Detail saved for \"%s\"; press o to view"
                        (car (last labels)))))))) (car (last labels)) view)))

(provide 'mindmapper-agent)
;;; mindmapper-agent.el ends here
