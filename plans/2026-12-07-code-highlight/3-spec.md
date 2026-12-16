# Code highlighting and diffs of Claude's edits: specification

Part 3, for the agents who implement the work.
R7 is merged (simplex-chat#8534). Highlighting waits for Q6, and the diffs for long messages (D12).

Paths: plugin `packages/simplex-chat-mcp/`. Lines are of master 676efa9bc.

## 6. Changes by module

### R7. Claude names the language of its code blocks

Merged in simplex-chat#8534:
- `src/session.ts:53`: the third line of the paragraph on the posts of a turn and of `reply`, in `channelInstructions`.
- `REFERENCE.md:738`, "Prompts and answers".
- `spec/api.md:1536`, the list of the channel instructions.
- `spec/architecture.md:825`, the row of `channelInstructions`.

The line, the sentence of the measurement in 1-people.md, section 1 (with it, Claude tagged 31 of 31 blocks):

```
In your answers, write the language name after the opening backticks of every fenced code block,
for example ```haskell or ```sh; use ```text for program output, logs, file trees and anything that is not code.
```

The code has it on one line. The channel instructions reach Claude only through the session server of the Claude Code
plugin, after the instructions of the tools (`startSession`). The instructions of `serve` are unchanged.

## 7. Tests

| Rule | Test |
|---|---|
| R7 | `test/unit/session.test.ts:301`, in "is a channel: …" |

The test checks that the instructions contain the paragraph on the posts of a turn and of `reply`, with its third line.

## 8. Order of work

1. R7: merged, simplex-chat#8534 (`mcp: Claude names the language of its code blocks`).
