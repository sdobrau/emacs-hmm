# emacs-hmm

Browse and edit plain-text mind maps in Emacs with folding in the source
buffer and a compact horizontal tree view.

Based on [h-m-m](https://github.com/nadrad/h-m-m).

## Features

- Foldable horizontal tree view for Org and Markdown heading outlines.
- Vim-like navigation, path/tag search, bookmarks, and navigation history.
- Focus, narrow, freeform, and link-graph views.
- Edit nodes, details, tags, bookmarks, links, and TODO/DONE states from the view.
- Paste bulleted or numbered lists as nested nodes.
- Inline details and code blocks.

Works with **Org** (`.org`) and **Markdown** (`.md`) files. Files with a
matching `emacs-hmm-org` or `emacs-hmm-markdown` mode cookie open in
their source mode and show the horizontal view; `q` returns to the
source. Use `M-x emacs-hmm-view` to open the view manually.

The mode cookies at the top of the file are:

```org
# -*- mode: emacs-hmm-org; -*-
```

```markdown
<!-- -*- mode: emacs-hmm-markdown; -*- -->
```

## Node metadata

Each node is a heading; heading level gives its depth and heading body text
is its detail.

**Org** stores metadata in a standard property drawer, tags as native Org
tags, and TODO/DONE on the heading:

```org
* Root
:PROPERTIES:
:ID: root-id
:LINKS: [[id:other-id]]
:BOOKMARK: t
:END:
Root detail text.
** TODO Child :tag1:tag2:
:PROPERTIES:
:ID: child-id
:END:
```

**Markdown** stores metadata in a hidden HTML comment after the heading;
body text after the comment is the detail:

```markdown
# Root

<!-- emacs-hmm
:ID: root-id
:TAGS: tag1 tag2
:LINKS: [[id:other-id]]
:BOOKMARK: t
:TODO: TODO
:END: -->

Root detail text.
```

IDs are generated automatically; links point to node IDs.

## Install

Emacs 29.1 or newer:

```elisp
(add-to-list 'load-path "/path/to/emacs-hmm")
(require 'emacs-hmm)
```

## Navigation keys

| Key | Action |
| --- | --- |
| `h` / `u` / `←` | parent |
| `l` / `→` | first visible child |
| `j` / `↓` | next sibling, or next visible node |
| `k` / `↑` | previous sibling, or previous visible node |
| `n` / `p` | next / previous visible node in reading order |
| `C-n` / `C-f` | next sibling only |
| `C-p` / `C-b` | previous sibling only |
| `M-n` / `M-p` | navigation history forward / back |
| `M-g i` | jump to a node by path (`t:` filters by tags) |
| `M-g b` | jump to a bookmark (prefix restricts to subtree) |
| `M-g o` | no-op |
| `g` / `G` | root / last visible node |
| `R` | go to the root node |
| `C` | center view |
| `f` | focus active node, folding everything outside its path and children |
| `s` / `C-c C-n` | narrow to subtree (prefix chooses the subtree root) |
| `S` / `C-c C-w` | widen to the full map |
| `RET` | jump to the node in the source buffer; in the link graph, select the linked node |
| `q` | close the view, or leave the link graph |

### Folding

| Key | Action |
| --- | --- |
| `TAB` / `SPC` | fold or unfold the active node |
| `S-TAB` | expand every branch, or fold every branch below the root |
| `C-c C-a` | expand all branches (refused at the visible-node limit) |
| `E` | expand the active subtree (refused at the visible-node limit) |
| `C-c C-f` | fold all branches |

### Editing

| Key | Action |
| --- | --- |
| `a` / `M-RET` | add a sibling node |
| `c` | add a child node |
| `e` | rename the active node |
| `x` | delete the active node, or every marked subtree |
| `m` | mark or unmark the active subtree |
| `r` | move marked subtrees, or the active subtree, under a chosen node |
| `V` | toggle freeform view containing only marked subtrees |
| `y` | copy the active node's text (prefix includes its detail) |
| `C-y` | paste clipboard list items as child nodes |
| `C-c C-t` | cycle the active node's state: none → TODO → DONE → none |
| `d` | edit the active node's detail |
| `v` | toggle inline details |
| `C-c V` | toggle inline details for active node only versus all nodes |

### Tags, links, bookmarks, and details

| Key | Action |
| --- | --- |
| `t` | tag the active node (prefix arguments remove tags) |
| `/` | link the active node to another node (prefix allows multiple links) |
| `L` | toggle the link graph for the active node |
| `b` | toggle a bookmark on the active node |
| `o` | show the active node's detail or code block |

## Testing

```sh
make test
make compile
```
