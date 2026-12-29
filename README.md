# mindmapper

Browse and edit plain-text mind maps in Emacs with folding in the source
buffer and a compact horizontal tree view.

Based on [h-m-m](https://github.com/nadrad/h-m-m).

Works with **Org** (`.org`) and **Markdown** (`.md`) maps. Files with a
matching `mindmapper-org` or `mindmapper-markdown` mode cookie open in
their source mode; `C-c C-h` opens the horizontal view and `q` returns.

## Format switching

- `M-x mindmapper-migrate-to-markdown` — convert a map to Markdown.
- `M-x mindmapper-migrate-to-org` — convert a map to Org.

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

<!-- mindmapper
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
(add-to-list 'load-path "/path/to/mindmapper")
(require 'mindmapper)
```

## Navigation keys

| Key | Action |
| --- | --- |
| `h` / `u` / `←` | parent |
| `l` / `→` | first child |
| `n` / `p` | next / previous visible node |
| `j` / `k` / `↓` / `↑` | next / previous sibling or visible node |
| `TAB` / `SPC` | fold or unfold the active node |
| `M-g i` | jump to a node by path (`t:` filters by tags) |
| `g` / `G` | root / last visible node |
| `RET` | jump to the node in the source buffer |
| `q` | close the view |

## Testing

```sh
make test
make compile
```
