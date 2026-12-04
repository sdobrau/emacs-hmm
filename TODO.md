# TODO

## Clarify `X` prefix-argument semantics

Status: **design deferred**.  The separate depth-limited `E` command was
removed so `X` can be designed coherently before adding another key.

Current `X` behavior:

- `X` — expand the node at point.
- `M-1 X`, `M-2 X`, `M-3 X`, … — truncate the inserted answer to that
  many levels below the node.
- `C-u X` — read node labels and expand each under the current node.
- `C-u C-u X` — read node labels and expand each under the root.
- `C-c C-x` — read node labels from a file and expand each under the root.

Open questions:

- Emacs collapses `M-1` plus `C-u` into the single numeric argument `1`.
  There is no way to express “depth 1 **and** C-u mode” with one prefix.
- Should numeric depth be enforced by truncating the answer (current), by
  the prompt, or both?
- Should depth selection be a minibuffer prompt instead of a prefix?
- `C-u 1 X` is numeric depth, not multi-label mode.  Is that surprising?
- The depth is shown in the minibuffer only for the `C-u X` label prompt;
  plain `M-N X` has no visible confirmation.
- Should `C-u X` accept a depth as well, or should multi-label expansion
  remain unbounded?
- Decide whether a separate command is still warranted, and if so, which
  key and which prefix convention.

Do not add another expansion command until this is settled.

## Bind `mindmapper-agent-add-example` to a key

Status: **command implemented, intentionally unbound**.

`mindmapper-agent-add-example` asks for one concrete example of the node at
point and inserts it as a child.  It uses the canonical expert prompt plus
example-specific output instructions, and stores optional `Detail:` text as
the example node's D detail.

Next step:

- Choose a key that does not conflict with `X`, `i`, `D`, `!`, `c`, `a` or
  `C-c C-x`.
- Add the binding and a keymap test.
- Document the key in README.

## Make `M-n` / `M-p` actually scroll the child-frame popup

Status: **known issue**.  The commands, keybindings and a normal-window test
exist, but scrolling a real `display-buffer-in-child-frame` answer/detail
popup has not been shown to work.  Treat the feature as unimplemented until
this is verified and fixed.

Current implementation:

- `mindmapper-popup-scroll-down` / `-up` in `mindmapper-agent.el`
- bound in `mindmapper-map-mode-map`, `mindmapper-mode-map` and
  `mindmapper-answer-mode-map`
- finds the popup via `mindmapper-answer--frame-visible-p` /
  `get-buffer-window "*Mindmap Answer*"`
- moves `window-start` with `vertical-motion` instead of `scroll-up` /
  `scroll-down` (those misbehaved on the read-only popup)

Repro to confirm and fix:

1. `emacs -Q -L .` and open a map.
2. `C-c C-v`, put point on a node, and press `?` (or `!`, then `o`) for a
   long answer/detail so the popup is taller than a few lines.
3. Press `M-n` / `M-p` with focus still in the rendered map.
4. Click the popup and press `M-n` / `M-p` again.

Expected: one visual line scrolls per press, with or without popup focus.
Actual: to be filled in — reportedly no scrolling.

Suspects / things to check:

- `mindmapper-answer--frame-visible-p` and
  `frame-selected-window mindmapper-answer--frame` may not resolve the answer
  window while the map frame has focus.
- Setting `window-start` on a non-selected child-frame window may not
  redisplay until the frame is selected; may need `redisplay t` on the frame.
- `M-n` / `M-p` may not reach the map command in every terminal/window-system
  setup; a transient keymap or a minor mode active only while the popup is
  visible may be more reliable.
- The current ERT test only exercises the normal-window fallback.  The
  child-frame path needs a GUI/terminal integration test.

Candidate approaches:

- Activate a transient/minor-mode map while the popup is visible, instead of
  binding `M-n` / `M-p` permanently in the map/source modes.
- Scroll the popup window and force redisplay of its frame.
- Consider focusing the popup on show, or using `set-frame-selected-window`.
- Add a batch-testable abstraction around "scroll this window" and test both
  the normal window and a simulated child-frame window.

See `mindmapper-agent.el` (`mindmapper-answer--scroll`), `mindmapper.el`
(`mindmapper-map-mode-map` bindings), and the test
`mindmapper-popup-scrolls-normal-window` in
`test/mindmapper-agent-test.el`.

## C-u X with an active region

Status: **design deferred / reverted**.  The previous implementation used
the active region text as a single node label and super-explained it under
the current node without prompting.  That behavior was removed because the
insertion target and scope are still undecided.

Open questions:

- Should the region become a child of the current node, a root-level node,
  or reuse an existing node with that label?
- Should this work from the source buffer as well as the rendered map?
- What if the region spans several nodes or includes tree-drawing characters?
- Should selection replace the normal `C-u X` prompt, or require a separate
  prefix/key?

- [ ] Highlight all processing or due to process
