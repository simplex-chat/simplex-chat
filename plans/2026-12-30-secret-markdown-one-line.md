# Secret text within one line

## Problem

A `#` in one line of a message and a `#` in a later line of the same paragraph hide the text between them as secret text.
A person who writes `#` as a number sign or a tag in two lines gets a message with a part hidden, in their app and in the recipient's.

```
Order #4521 is shipped
Tracking: AB#77120
```

`4521 is shipped` and `Tracking: AB` are hidden.

## Change

Secret text is `#text#` with both `#` in one line.
A `#` without a closing `#` in its line is parsed as before the block markdown: a SimpleX name, or text.

Replaces, for Secret only, the rule "Inline formats across line breaks" of `2026-10-13-block-markdown.md`.
Bold, Italic, StrikeThrough, Snippet, Small and Colored are unchanged.

| Text | Before | After |
|---|---|---|
| `#a#` | `a` hidden | unchanged |
| `#a b#` | `a b` hidden | unchanged |
| `#a#`, line break, `#b#` | `a` and `b` hidden | unchanged |
| `#unformatted`, line break, `text#` | `unformatted` and `text` hidden | `#unformatted` a SimpleX name, `text#` text |
| `#1`, line break, `b#` | `1` and `b` hidden | text |
| `Order #4521 is shipped`, line break, `Tracking: AB#77120` | `4521 is shipped` and `Tracking: AB` hidden | text |

```mermaid
flowchart LR
  H["#"] --> C{"closing # in the same line"}
  C -- yes --> W{"white space at a content end, or empty content"}
  W -- no --> S["secret text"]
  W -- yes --> N
  C -- no --> N{"SimpleX name"}
  N -- yes --> A["name"]
  N -- no --> T["text"]
```

### Core

`secretP` (src/Simplex/Chat/Markdown.hs): the content ends at `#` or at a line break; before, at `#` only.

## Stored messages and other apps

- The text of a message is parsed when the message is read, so messages received before the update follow the new rule.
- Each app parses with its own core: an app without this change hides the text between the two `#` as before.

## Tests

`/SimpleX chat markdown/`: the texts of the table.
